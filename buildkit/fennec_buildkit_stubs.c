/* OCaml <-> native FFI for Fennec Buildkit.
   esbuild functions come from the Go c-archive; CSS from the Rust staticlib. */
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/threads.h>
#include <string.h>
#include <stdlib.h>

/* Go c-archive (fennec_esbuild): C.int <-> int, *C.char <-> char* */
extern int fennec_esbuild_ctx_create(char *opts_json);
extern char *fennec_esbuild_ctx_rebuild(int handle, int *out_len);
extern void fennec_esbuild_ctx_dispose(int handle);

/* Rust staticlib (fennec_css) */
extern char *fennec_css_transform(const char *src, int minify, int *failed);
extern char *fennec_css_scss(const char *src, int minify, int *failed);
extern char *fennec_css_scss_path(const char *path, int minify, int *failed);
extern char *fennec_css_bundle_path(const char *path, int minify, int *failed);
extern void fennec_css_free(char *p);

/* Rust staticlib (fennec_css): cross-platform fs watching */
extern void *fennec_watch_start(const char *path, int recursive);
extern int fennec_watch_add(void *handle, const char *path, int recursive);
extern int fennec_watch_wait(void *handle, int timeout_ms);
extern void fennec_watch_free(void *handle);

/* ---- esbuild ---- */

CAMLprim value fennec_bk_ctx_create(value opts) {
  CAMLparam1(opts);
  CAMLreturn(Val_int(fennec_esbuild_ctx_create((char *)String_val(opts))));
}

CAMLprim value fennec_bk_ctx_rebuild(value handle) {
  CAMLparam1(handle);
  CAMLlocal1(res);
  int n = 0;
  char *out = fennec_esbuild_ctx_rebuild(Int_val(handle), &n);
  if (n == -2) { /* out holds the formatted error text */
    char buf[4096];
    if (out) {
      strncpy(buf, out, sizeof(buf) - 1);
      buf[sizeof(buf) - 1] = '\0';
      free(out);
    } else {
      strcpy(buf, "esbuild build error");
    }
    caml_failwith(buf);
  }
  if (n <= 0 || out == NULL) {
    res = caml_alloc_string(0);
  } else {
    res = caml_alloc_string(n);
    memcpy((char *)Bytes_val(res), out, n);
    free(out);
  }
  CAMLreturn(res);
}

CAMLprim value fennec_bk_ctx_dispose(value handle) {
  CAMLparam1(handle);
  fennec_esbuild_ctx_dispose(Int_val(handle));
  CAMLreturn(Val_unit);
}

/* ---- CSS / SCSS ---- */

/* The sheet, or Failure with what is wrong and where. */
static value compiled(char *text, int failed) {
  CAMLparam0();
  CAMLlocal1(res);
  if (text == NULL) caml_failwith("a stylesheet cannot have a NUL in it");
  res = caml_copy_string(text);
  fennec_css_free(text);
  if (failed) caml_failwith_value(res);
  CAMLreturn(res);
}

CAMLprim value fennec_bk_css(value src, value minify) {
  CAMLparam2(src, minify);
  int failed = 0;
  char *text = fennec_css_transform((char *)String_val(src), Int_val(minify), &failed);
  CAMLreturn(compiled(text, failed));
}

CAMLprim value fennec_bk_scss(value src, value minify) {
  CAMLparam2(src, minify);
  int failed = 0;
  char *text = fennec_css_scss((char *)String_val(src), Int_val(minify), &failed);
  CAMLreturn(compiled(text, failed));
}

CAMLprim value fennec_bk_scss_path(value path, value minify) {
  CAMLparam2(path, minify);
  int failed = 0;
  char *text = fennec_css_scss_path((char *)String_val(path), Int_val(minify), &failed);
  CAMLreturn(compiled(text, failed));
}

CAMLprim value fennec_bk_css_bundle_path(value path, value minify) {
  CAMLparam2(path, minify);
  int failed = 0;
  char *text = fennec_css_bundle_path((char *)String_val(path), Int_val(minify), &failed);
  CAMLreturn(compiled(text, failed));
}

/* ---- fs watching ---- */
/* handle is an opaque pointer carried as an OCaml nativeint (0 = failed/none). */

CAMLprim value fennec_bk_watch_start(value path, value recursive) {
  CAMLparam2(path, recursive);
  void *h = fennec_watch_start((char *)String_val(path), Int_val(recursive));
  CAMLreturn(caml_copy_nativeint((intnat)h));
}

CAMLprim value fennec_bk_watch_add(value handle, value path, value recursive) {
  CAMLparam3(handle, path, recursive);
  void *h = (void *)Nativeint_val(handle);
  int r = fennec_watch_add(h, (char *)String_val(path), Int_val(recursive));
  CAMLreturn(Val_int(r));
}

CAMLprim value fennec_bk_watch_wait(value handle, value timeout_ms) {
  CAMLparam2(handle, timeout_ms);
  void *h = (void *)Nativeint_val(handle);
  int t = Int_val(timeout_ms);
  /* blocking recv — release the runtime lock so GC/signals/other fibers proceed */
  caml_release_runtime_system();
  int r = fennec_watch_wait(h, t);
  caml_acquire_runtime_system();
  CAMLreturn(Val_int(r));
}

CAMLprim value fennec_bk_watch_free(value handle) {
  CAMLparam1(handle);
  fennec_watch_free((void *)Nativeint_val(handle));
  CAMLreturn(Val_unit);
}

/* ---- image processing (Rust staticlib) ---- */
/* Binary in/out (the payload is image bytes, not a C string), so we carry an explicit length like the
   esbuild rebuild path rather than the CSS copy_and_free. On error the Rust side writes a message into
   err and returns NULL with out_len < 0. */

extern unsigned char *fennec_image_process(const unsigned char *input, int input_len, const char *format,
                                           const char *opts, int *out_len, char *err_buf, int err_cap);
extern void fennec_image_free(unsigned char *ptr, int len);

CAMLprim value fennec_bk_image_process(value input, value format, value opts) {
  CAMLparam3(input, format, opts);
  CAMLlocal1(res);
  int out_len = 0;
  char err[1024];
  err[0] = '\0';
  unsigned char *out =
      fennec_image_process((const unsigned char *)Bytes_val(input), (int)caml_string_length(input),
                           String_val(format), String_val(opts), &out_len, err, (int)sizeof(err));
  if (out == NULL || out_len < 0) {
    char buf[1024];
    strncpy(buf, err[0] ? err : "image: processing failed", sizeof(buf) - 1);
    buf[sizeof(buf) - 1] = '\0';
    if (out) fennec_image_free(out, 0);
    caml_failwith(buf);
  }
  res = caml_alloc_string(out_len);
  memcpy((char *)Bytes_val(res), out, out_len);
  fennec_image_free(out, out_len);
  CAMLreturn(res);
}

/* ---- brotli, for the files of a release ---- */

extern unsigned char *fennec_brotli(const unsigned char *input, int input_len, int *out_len);

/* It takes a second for a large file, so others go on meanwhile, and it works on a copy that the GC does not move. */
CAMLprim value fennec_bk_brotli(value input) {
  CAMLparam1(input);
  CAMLlocal1(res);
  int len = (int)caml_string_length(input), out_len = 0;
  unsigned char *copy = caml_stat_alloc(len + 1);
  memcpy(copy, String_val(input), len);
  caml_release_runtime_system();
  unsigned char *out = fennec_brotli(copy, len, &out_len);
  caml_acquire_runtime_system();
  caml_stat_free(copy);
  if (out == NULL) caml_failwith("brotli: this cannot be compressed");
  res = caml_alloc_initialized_string(out_len, (char *)out);
  fennec_image_free(out, out_len);
  CAMLreturn(res);
}
