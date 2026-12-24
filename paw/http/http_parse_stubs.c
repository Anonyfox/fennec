/* Zero-allocation HTTP/1.1 request-HEAD parser for fennec-paw — the one hand-crafted C hot path.
 *
 * Scans the request line + headers IN PLACE over an Eio buffer (a Bigarray) and writes byte OFFSETS
 * into a caller-preallocated OCaml int array. It allocates nothing (OCaml or C), holds no global
 * state, and is fully reentrant — every domain/connection calls it on its own buffer + output array,
 * so it is safe under parallelism with zero synchronization.
 *
 * Crash-safety is the first principle: every single byte read is bounds-checked against the readable
 * window [off, off+len); the parser never reads one byte past what the caller proved is buffered, and
 * the header count is capped by the output-array capacity. Malformed input returns an error code, it
 * never faults. Inspired by picohttpparser/H2O, but scalar + fully bounds-checked (no SIMD over-read).
 *
 * Output layout (OCaml int array `out`, capacity = 7 + 4*max_headers):
 *   out[0]=method_off  out[1]=method_len
 *   out[2]=target_off  out[3]=target_len      (raw request target: path[?query], not yet split)
 *   out[4]=version_off out[5]=version_len
 *   out[6]=n_headers
 *   header i (0-based): out[7+4i+0]=name_off  +1=name_len  +2=value_off  +3=value_len  (value OWS-trimmed)
 * All offsets are ABSOLUTE into the Bigarray base.
 *
 * Return: >= 0  number of bytes the head occupies (advance the reader by exactly this);
 *         -1    incomplete — the head is not fully buffered yet (read more, then call again);
 *         -2    malformed — answer 400 and close;  (what is in it has to be as RFC 9112 wants it, to the letter: a proxy before this
 *               server that reads something in another way would see other requests than we do)
 *         -3    too many headers for the output array — answer 431/413 and close.
 */

#include <stdint.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>

#define PAW_INCOMPLETE (-1)
#define PAW_MALFORMED (-2)
#define PAW_TOO_MANY (-3)

/* a single tab/space (optional whitespace, RFC 9110 OWS) */
static inline int paw_is_ows(unsigned char c) { return c == ' ' || c == '\t'; }

/* what a method and a header's name are made of (RFC 9110 §5.6.2, "token"); nearly all of it are letters and hyphens */
static inline int paw_is_token(unsigned char c) {
  return (c >= 'a' && c <= 'z') || c == '-' || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || (c != 0 && strchr("!#$%&'*+.^_`|~", c) != NULL);
}

/* no control character, so neither NUL nor the end of a line */
static inline int paw_is_text(unsigned char c) { return c >= ' ' && c != 0x7f; }

/* Where the text ends that begins at p. Eight letters at a time, since cookies are long. */
static inline intnat paw_text_end(const unsigned char *b, intnat p, intnat end) {
  const uint64_t ones = 0x0101010101010101ULL;
  for (; p + 8 <= end; p += 8) {
    uint64_t w, del;
    memcpy(&w, b + p, 8);
    del = w ^ (0x7f * ones);
    /* one of them is below 0x20, or is 0x7f */
    if ((((w - 0x20 * ones) & ~w) | ((del - ones) & ~del)) & (0x80 * ones)) break;
  }
  while (p < end && paw_is_text(b[p])) p++;
  return p;
}

/* The end of a line is CR LF and nothing else. Where the next line begins, or what is wrong with this one that ends at p. */
static inline intnat paw_next_line(const unsigned char *b, intnat p, intnat end) {
  if (p < end && b[p] != '\r') return PAW_MALFORMED;
  if (p + 1 >= end) return PAW_INCOMPLETE;
  return b[p + 1] == '\n' ? p + 2 : PAW_MALFORMED;
}

value paw_http_parse(value v_buf, value v_off, value v_len, value v_out, value v_maxh) {
  const unsigned char *b = (const unsigned char *)Caml_ba_data_val(v_buf);
  const intnat base = Long_val(v_off);
  const intnat end = base + Long_val(v_len);
  const intnat maxh = Long_val(v_maxh);
  intnat p = base, next;

  /* ---- request line: METHOD SP TARGET SP VERSION CRLF ---- */
  intnat method_off = p;
  while (p < end && paw_is_token(b[p])) p++;
  if (p >= end) return Val_long(PAW_INCOMPLETE);
  if (b[p] != ' ' || p == method_off) return Val_long(PAW_MALFORMED);
  Field(v_out, 0) = Val_long(method_off);
  Field(v_out, 1) = Val_long(p - method_off);
  p++; /* skip SP */

  intnat target_off = p;
  while (p < end && b[p] > ' ' && paw_is_text(b[p])) p++;
  if (p >= end) return Val_long(PAW_INCOMPLETE);
  if (b[p] != ' ' || p == target_off) return Val_long(PAW_MALFORMED);
  Field(v_out, 2) = Val_long(target_off);
  Field(v_out, 3) = Val_long(p - target_off);
  p++; /* skip SP */

  static const char version[] = "HTTP/1.";
  intnat version_off = p;
  while (p < end && p - version_off < 7 && b[p] == version[p - version_off]) p++;
  if (p >= end) return Val_long(PAW_INCOMPLETE);
  if (p - version_off < 7 || (b[p] != '0' && b[p] != '1')) return Val_long(PAW_MALFORMED);
  p++;
  Field(v_out, 4) = Val_long(version_off);
  Field(v_out, 5) = Val_long(p - version_off);
  if ((p = paw_next_line(b, p, end)) < 0) return Val_long(p);

  /* ---- headers: (NAME ":" OWS VALUE OWS CRLF)* CRLF ---- */
  intnat nh = 0;
  for (;;) {
    if (p >= end) return Val_long(PAW_INCOMPLETE);
    /* blank line terminates the head — record the header count, then return the head length */
    if (b[p] == '\r') {
      if ((next = paw_next_line(b, p, end)) < 0) return Val_long(next);
      Field(v_out, 6) = Val_long(nh);
      return Val_long(next - base);
    }

    /* The colon follows at once. A name with a blank before it is another one for whoever goes by the letters, and the same one for
       whoever is kind; a line that begins with a blank once went on with the one before. */
    intnat name_off = p;
    while (p < end && paw_is_token(b[p])) p++;
    if (p >= end) return Val_long(PAW_INCOMPLETE);
    if (b[p] != ':' || p == name_off) return Val_long(PAW_MALFORMED);
    intnat name_len = p - name_off;
    p++; /* skip ':' */

    /* value: skip leading OWS, read to line end, trim trailing OWS */
    while (p < end && paw_is_ows(b[p])) p++;
    intnat value_off = p;
    while ((p = paw_text_end(b, p, end)) < end && b[p] == '\t') p++;
    if ((next = paw_next_line(b, p, end)) < 0) return Val_long(next);
    intnat value_end = p;
    while (value_end > value_off && paw_is_ows(b[value_end - 1])) value_end--;
    p = next;

    if (nh >= maxh) return Val_long(PAW_TOO_MANY);
    intnat o = 7 + 4 * nh;
    Field(v_out, o + 0) = Val_long(name_off);
    Field(v_out, o + 1) = Val_long(name_len);
    Field(v_out, o + 2) = Val_long(value_off);
    Field(v_out, o + 3) = Val_long(value_end - value_off);
    nh++;
  }
}
