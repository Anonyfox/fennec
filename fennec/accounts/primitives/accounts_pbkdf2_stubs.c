/* PBKDF2-HMAC-SHA256 (one 32-byte block) as ONE C call — the key stretch of every sign-in and sign-up.

   In OCaml the 600k rounds cost 3–6 s in BYTECODE (the dev server, test instances) — each round two
   hash calls wrapped in allocation the interpreter pays for — and ~1.7 s native on a loaded machine.
   Here a round is two SHA-256 compressions on stack buffers, the same in either backend: on the ARMv8
   SHA-256 instructions where the build targets them (~0.2 s for 600k rounds), else portable C. The HMAC pads are absorbed once
   (a round feeds a copy of each state), and the work runs with the runtime released, on copies of the
   inputs, so the domain's other threads keep running. The known-answer tests in accounts_password.ml
   pin the bytes (RFC 7914 §11 and the published "password"/"salt" vectors). */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>

static const uint32_t K[64] = {
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2 };

static const uint32_t IV[8] = {
  0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19 };

#define ROR(x, n) (((x) >> (n)) | ((x) << (32 - (n))))

#if defined(__aarch64__) && (defined(__ARM_FEATURE_SHA2) || defined(__ARM_FEATURE_CRYPTO))
/* the ARMv8 SHA-256 instructions (every Apple Silicon Mac; arm64 Linux built with +crypto): a
   compression in a few dozen instructions. 16 groups of 4 rounds; the schedule extends in place. */
#include <arm_neon.h>

static void compress(uint32_t s[8], const uint8_t blk[64]) {
  uint32x4_t abcd = vld1q_u32(&s[0]), efgh = vld1q_u32(&s[4]);
  const uint32x4_t abcd0 = abcd, efgh0 = efgh;
  uint32x4_t m[4];
  for (int i = 0; i < 4; i++) m[i] = vreinterpretq_u32_u8(vrev32q_u8(vld1q_u8(blk + 16 * i)));
  for (int i = 0; i < 16; i++) {
    uint32x4_t wk = vaddq_u32(m[i & 3], vld1q_u32(&K[4 * i]));
    uint32x4_t prev = abcd;
    abcd = vsha256hq_u32(abcd, efgh, wk);
    efgh = vsha256h2q_u32(efgh, prev, wk);
    if (i < 12) m[i & 3] = vsha256su1q_u32(vsha256su0q_u32(m[i & 3], m[(i + 1) & 3]), m[(i + 2) & 3], m[(i + 3) & 3]);
  }
  vst1q_u32(&s[0], vaddq_u32(abcd, abcd0));
  vst1q_u32(&s[4], vaddq_u32(efgh, efgh0));
}
#else

static void compress(uint32_t s[8], const uint8_t blk[64]) {
  uint32_t w[64];
  for (int i = 0; i < 16; i++)
    w[i] = (uint32_t)blk[4 * i] << 24 | (uint32_t)blk[4 * i + 1] << 16 | (uint32_t)blk[4 * i + 2] << 8 | blk[4 * i + 3];
  for (int i = 16; i < 64; i++) {
    uint32_t s0 = ROR(w[i - 15], 7) ^ ROR(w[i - 15], 18) ^ (w[i - 15] >> 3);
    uint32_t s1 = ROR(w[i - 2], 17) ^ ROR(w[i - 2], 19) ^ (w[i - 2] >> 10);
    w[i] = w[i - 16] + s0 + w[i - 7] + s1;
  }
  uint32_t a = s[0], b = s[1], c = s[2], d = s[3], e = s[4], f = s[5], g = s[6], h = s[7];
  for (int i = 0; i < 64; i++) {
    uint32_t t1 = h + (ROR(e, 6) ^ ROR(e, 11) ^ ROR(e, 25)) + ((e & f) ^ (~e & g)) + K[i] + w[i];
    uint32_t t2 = (ROR(a, 2) ^ ROR(a, 13) ^ ROR(a, 22)) + ((a & b) ^ (a & c) ^ (b & c));
    h = g; g = f; f = e; e = d + t1; d = c; c = b; b = a; a = t1 + t2;
  }
  s[0] += a; s[1] += b; s[2] += c; s[3] += d; s[4] += e; s[5] += f; s[6] += g; s[7] += h;
}
#endif

static void store_be(uint8_t out[32], const uint32_t s[8]) {
  for (int i = 0; i < 8; i++) {
    out[4 * i] = (uint8_t)(s[i] >> 24); out[4 * i + 1] = (uint8_t)(s[i] >> 16);
    out[4 * i + 2] = (uint8_t)(s[i] >> 8); out[4 * i + 3] = (uint8_t)s[i];
  }
}

/* a streaming SHA-256 for the arbitrary-length inputs: the over-long password, the salt round */
typedef struct { uint32_t s[8]; uint8_t buf[64]; size_t n; uint64_t len; } ctx;

static void update(ctx *c, const uint8_t *p, size_t n) {
  c->len += n;
  while (n) {
    size_t k = 64 - c->n;
    if (k > n) k = n;
    memcpy(c->buf + c->n, p, k);
    c->n += k; p += k; n -= k;
    if (c->n == 64) { compress(c->s, c->buf); c->n = 0; }
  }
}

static void final(ctx *c, uint8_t out[32]) {
  uint64_t bits = c->len * 8;
  c->buf[c->n++] = 0x80;
  if (c->n > 56) { memset(c->buf + c->n, 0, 64 - c->n); compress(c->s, c->buf); c->n = 0; }
  memset(c->buf + c->n, 0, 56 - c->n);
  for (int i = 0; i < 8; i++) c->buf[56 + i] = (uint8_t)(bits >> (56 - 8 * i));
  compress(c->s, c->buf);
  store_be(out, c->s);
}

static void derive(const uint8_t *pw, size_t pwlen, const uint8_t *salt, size_t saltlen, long iterations, uint8_t out[32]) {
  uint8_t key[64] = { 0 }, blk[64];
  if (pwlen > 64) { ctx k; memcpy(k.s, IV, 32); k.n = 0; k.len = 0; update(&k, pw, pwlen); final(&k, key); }
  else memcpy(key, pw, pwlen);
  /* the HMAC states after absorbing key^ipad / key^opad — once, for every round */
  uint32_t si[8], so[8];
  memcpy(si, IV, 32); memcpy(so, IV, 32);
  for (int i = 0; i < 64; i++) blk[i] = key[i] ^ 0x36;
  compress(si, blk);
  for (int i = 0; i < 64; i++) blk[i] = key[i] ^ 0x5c;
  compress(so, blk);
  /* U1 = HMAC(salt || INT(1)) */
  uint8_t u[32], inner[32];
  static const uint8_t one[4] = { 0, 0, 0, 1 };
  ctx c; memcpy(c.s, si, 32); c.n = 0; c.len = 64;
  update(&c, salt, saltlen); update(&c, one, 4); final(&c, inner);
  memcpy(c.s, so, 32); c.n = 0; c.len = 64;
  update(&c, inner, 32); final(&c, u);
  memcpy(out, u, 32);
  /* Ui = HMAC(Ui-1): a 32-byte message after a 64-byte key block is ONE padded block either side
     (0x80, zeros, length 768 bits); the padding stays put while the digest is rewritten in front */
  memset(blk, 0, 64);
  blk[32] = 0x80; blk[62] = 0x03; blk[63] = 0x00;
  for (long r = 2; r <= iterations; r++) {
    uint32_t s[8];
    memcpy(blk, u, 32);
    memcpy(s, si, 32); compress(s, blk); store_be(blk, s);
    memcpy(s, so, 32); compress(s, blk); store_be(u, s);
    for (int i = 0; i < 32; i++) out[i] ^= u[i];
  }
}

CAMLprim value fennec_pbkdf2_sha256(value password, value salt, value iterations) {
  CAMLparam3(password, salt, iterations);
  CAMLlocal1(res);
  long iters = Long_val(iterations);
  size_t pwlen = caml_string_length(password), saltlen = caml_string_length(salt);
  /* copies: the strings may move once the runtime is released */
  uint8_t *pw = malloc(pwlen + 1), *sa = malloc(saltlen + 1);
  if (pw == NULL || sa == NULL) { free(pw); free(sa); caml_raise_out_of_memory(); }
  memcpy(pw, String_val(password), pwlen);
  memcpy(sa, String_val(salt), saltlen);
  uint8_t out[32];
  caml_enter_blocking_section();
  derive(pw, pwlen, sa, saltlen, iters, out);
  caml_leave_blocking_section();
  memset(pw, 0, pwlen); /* the password copy does not outlive the call */
  free(pw); free(sa);
  res = caml_alloc_initialized_string(32, (const char *)out);
  CAMLreturn(res);
}
