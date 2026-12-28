//! The smallest form of a text, for browsers. It takes its time, so it is made with a release and never for a request.

use brotli::enc::{backward_references::BrotliEncoderMode, BrotliEncoderParams};
use std::os::raw::c_int;

/// As brotli, with everything that the format has to give. The caller frees it with `fennec_image_free`; null if it cannot be done.
#[no_mangle]
pub extern "C" fn fennec_brotli(input: *const u8, input_len: c_int, out_len: *mut c_int) -> *mut u8 {
    let mut text: &[u8] = if input_len <= 0 { &[] } else { unsafe { std::slice::from_raw_parts(input, input_len as usize) } };
    let params = BrotliEncoderParams {
        quality: 11,
        lgwin: 22,
        mode: BrotliEncoderMode::BROTLI_MODE_TEXT,
        size_hint: text.len(),
        ..Default::default()
    };
    let mut small = Vec::new();
    match brotli::BrotliCompress(&mut text, &mut small, &params) {
        Ok(_) => {
            unsafe { *out_len = small.len() as c_int };
            Box::into_raw(small.into_boxed_slice()) as *mut u8
        }
        Err(_) => std::ptr::null_mut(),
    }
}
