//! Pure-Rust AV1 (`rav1d`, BSD-2-Clause) and H.264 (`rusty_h264-decoder`, BSD-2-Clause)
//! video decoder engine for CuBit (`video.app`, `CuBit.Video`).
//!
//! Credits:
//! - AV1 decoding: `rav1d` (https://github.com/memorysafety/rav1d, BSD-2-Clause),
//!   by the Rav1d Developers, ISRG / Prossimo, and VideoLAN `dav1d` authors.
//! - H.264 / AVC decoding: `rusty_h264-decoder` (https://github.com/remade-with-rust/rusty_h264,
//!   BSD-2-Clause, `#![forbid(unsafe_code)]`), by Mata Network and contributors.

#![deny(unsafe_op_in_unsafe_fn)]

use core::ffi::c_void;
use core::mem::MaybeUninit;
use core::ptr::{self, NonNull};
use core::slice;

use rav1d::include::dav1d::data::Dav1dData;
use rav1d::include::dav1d::dav1d::{Dav1dContext, Dav1dSettings};
use rav1d::include::dav1d::headers::{
    DAV1D_MC_BT709, DAV1D_PIXEL_LAYOUT_I400, DAV1D_PIXEL_LAYOUT_I420, DAV1D_PIXEL_LAYOUT_I422,
    DAV1D_PIXEL_LAYOUT_I444,
};
use rav1d::include::dav1d::picture::Dav1dPicture;
use rav1d::src::lib::{
    dav1d_close, dav1d_data_create, dav1d_data_unref, dav1d_default_settings, dav1d_flush,
    dav1d_get_picture, dav1d_open, dav1d_picture_unref, dav1d_send_data,
};
use rusty_h264_common::YuvFrame as H264YuvFrame;
use rusty_h264_decoder::Decoder as H264Decoder;

/// Capability flags returned by `cubit_video_codecs_caps`.
pub const CAP_H264: u32 = 1 << 0;
pub const CAP_AV1: u32 = 1 << 1;

/// Status codes returned across the C/Ada FFI boundary.
pub const STATUS_EAGAIN: i32 = 1;
pub const STATUS_OK: i32 = 0;
pub const STATUS_INVALID_ARG: i32 = -1;
pub const STATUS_DECODE_ERROR: i32 = -2;
pub const STATUS_NO_FRAME: i32 = -3;
pub const STATUS_BUFFER_TOO_SMALL: i32 = -4;
pub const STATUS_UNSUPPORTED_FORMAT: i32 = -5;

/// Guardrail against corrupted bitstreams requesting absurd output buffers (8K UHD ceiling).
const MAX_FRAME_WIDTH: usize = 7680;
const MAX_FRAME_HEIGHT: usize = 4320;
const MAX_FRAME_PIXELS: usize = MAX_FRAME_WIDTH * MAX_FRAME_HEIGHT;

// ---------------------------------------------------------------------------
// Native CuBit std allocator hooks (routes Rust std heap through CuAlloc)
// ---------------------------------------------------------------------------

#[cfg(feature = "native")]
mod native_hooks {
    use core::alloc::{GlobalAlloc, Layout};

    static ALLOCATOR: cubit_allocator::BoundedAllocator = cubit_allocator::BoundedAllocator;

    #[unsafe(no_mangle)]
    unsafe extern "C" fn cubit_std_allocate(size: usize, alignment: usize) -> *mut u8 {
        let Ok(layout) = Layout::from_size_align(size, alignment) else {
            return core::ptr::null_mut();
        };
        // SAFETY: delegates to CuBit's shared CuAlloc runtime allocator.
        unsafe { ALLOCATOR.alloc(layout) }
    }

    #[unsafe(no_mangle)]
    unsafe extern "C" fn cubit_std_release(ptr: *mut u8, size: usize, alignment: usize) {
        if let Ok(layout) = Layout::from_size_align(size, alignment) {
            // SAFETY: pointer and layout originated from `cubit_std_allocate`.
            unsafe { ALLOCATOR.dealloc(ptr, layout) };
        }
    }
}

// ---------------------------------------------------------------------------
// Fast integer fixed-point YUV -> 0xAARRGGBB conversion
// ---------------------------------------------------------------------------

#[inline(always)]
fn clamp_u8(v: i32) -> u8 {
    v.clamp(0, 255) as u8
}

#[derive(Clone, Copy)]
enum ColorMatrix {
    Bt601,
    Bt709,
}

#[inline(always)]
fn yuv_to_argb(y: u8, u: u8, v: u8, matrix: ColorMatrix, full_range: bool) -> u32 {
    let cb = (u as i32) - 128;
    let cr = (v as i32) - 128;
    let (r, g, b) = if full_range {
        let y_i = (y as i32) << 8;
        match matrix {
            ColorMatrix::Bt709 => (
                (y_i + 403 * cr + 128) >> 8,
                (y_i - 48 * cb - 120 * cr + 128) >> 8,
                (y_i + 475 * cb + 128) >> 8,
            ),
            ColorMatrix::Bt601 => (
                (y_i + 359 * cr + 128) >> 8,
                (y_i - 88 * cb - 183 * cr + 128) >> 8,
                (y_i + 454 * cb + 128) >> 8,
            ),
        }
    } else {
        // Studio / limited range: Y in [16..235], Cb/Cr in [16..240].
        let c = (y as i32) - 16;
        let y_s = 298 * c + 128;
        match matrix {
            ColorMatrix::Bt709 => (
                (y_s + 459 * cr) >> 8,
                (y_s - 55 * cb - 136 * cr) >> 8,
                (y_s + 541 * cb) >> 8,
            ),
            ColorMatrix::Bt601 => (
                (y_s + 409 * cr) >> 8,
                (y_s - 100 * cb - 208 * cr) >> 8,
                (y_s + 516 * cb) >> 8,
            ),
        }
    };
    0xFF00_0000u32
        | ((clamp_u8(r) as u32) << 16)
        | ((clamp_u8(g) as u32) << 8)
        | (clamp_u8(b) as u32)
}

/// Fast 2-pixel-pair YUV420p -> 0xAARRGGBB row converter: computes chroma
/// deltas once per horizontal pair so LLVM auto-vectorizes cleanly under x86-64-v3.
#[inline(always)]
fn convert_i420_row_pair(
    y0_row: &[u8],
    y1_row: &[u8],
    u_row: &[u8],
    v_row: &[u8],
    dst0: &mut [u32],
    dst1: &mut [u32],
    matrix: ColorMatrix,
    full_range: bool,
) {
    let pairs = u_row.len().min(v_row.len()).min(y0_row.len() / 2).min(y1_row.len() / 2);
    let (cr_r, cb_g, cr_g, cb_b) = match (matrix, full_range) {
        (ColorMatrix::Bt709, false) => (459i32, 55i32, 136i32, 541i32),
        (ColorMatrix::Bt601, false) => (409i32, 100i32, 208i32, 516i32),
        (ColorMatrix::Bt709, true) => (403i32, 48i32, 120i32, 475i32),
        (ColorMatrix::Bt601, true) => (359i32, 88i32, 183i32, 454i32),
    };
    let y_mul = if full_range { 256i32 } else { 298i32 };
    let y_sub = if full_range { 0i32 } else { 16i32 };

    for p in 0..pairs {
        let cb = (u_row[p] as i32) - 128;
        let cr = (v_row[p] as i32) - 128;
        let dr = cr_r * cr + 128;
        let dg = 128 - cb_g * cb - cr_g * cr;
        let db = cb_b * cb + 128;
        let x0 = p * 2;
        let x1 = x0 + 1;

        let ya = y_mul * ((y0_row[x0] as i32) - y_sub);
        dst0[x0] = 0xFF00_0000
            | ((clamp_u8((ya + dr) >> 8) as u32) << 16)
            | ((clamp_u8((ya + dg) >> 8) as u32) << 8)
            | (clamp_u8((ya + db) >> 8) as u32);

        let yb = y_mul * ((y0_row[x1] as i32) - y_sub);
        dst0[x1] = 0xFF00_0000
            | ((clamp_u8((yb + dr) >> 8) as u32) << 16)
            | ((clamp_u8((yb + dg) >> 8) as u32) << 8)
            | (clamp_u8((yb + db) >> 8) as u32);

        let yc = y_mul * ((y1_row[x0] as i32) - y_sub);
        dst1[x0] = 0xFF00_0000
            | ((clamp_u8((yc + dr) >> 8) as u32) << 16)
            | ((clamp_u8((yc + dg) >> 8) as u32) << 8)
            | (clamp_u8((yc + db) >> 8) as u32);

        let yd = y_mul * ((y1_row[x1] as i32) - y_sub);
        dst1[x1] = 0xFF00_0000
            | ((clamp_u8((yd + dr) >> 8) as u32) << 16)
            | ((clamp_u8((yd + dg) >> 8) as u32) << 8)
            | (clamp_u8((yd + db) >> 8) as u32);
    }
    if pairs * 2 < y0_row.len() {
        let last = pairs * 2;
        let c = u_row.len() - 1;
        dst0[last] = yuv_to_argb(y0_row[last], u_row[c], v_row[c], matrix, full_range);
        dst1[last] = yuv_to_argb(y1_row[last], u_row[c], v_row[c], matrix, full_range);
    }
}

fn convert_yuv420_packed(
    width: usize,
    height: usize,
    y_plane: &[u8],
    u_plane: &[u8],
    v_plane: &[u8],
    matrix: ColorMatrix,
    full_range: bool,
    out_argb: &mut [u32],
) -> i32 {
    if width == 0 || height == 0 || width > MAX_FRAME_WIDTH || height > MAX_FRAME_HEIGHT {
        return STATUS_UNSUPPORTED_FORMAT;
    }
    let Some(pixels) = width.checked_mul(height) else {
        return STATUS_UNSUPPORTED_FORMAT;
    };
    if pixels > MAX_FRAME_PIXELS || out_argb.len() < pixels {
        return STATUS_BUFFER_TOO_SMALL;
    }
    let cw = width.div_ceil(2);
    let ch = height.div_ceil(2);
    if y_plane.len() < pixels || u_plane.len() < cw * ch || v_plane.len() < cw * ch {
        return STATUS_DECODE_ERROR;
    }
    let row_pairs = height / 2;
    for rp in 0..row_pairs {
        let r0 = rp * 2;
        let r1 = r0 + 1;
        let y0_row = &y_plane[r0 * width..(r0 + 1) * width];
        let y1_row = &y_plane[r1 * width..(r1 + 1) * width];
        let u_row = &u_plane[rp * cw..(rp + 1) * cw];
        let v_row = &v_plane[rp * cw..(rp + 1) * cw];
        let (head, tail) = out_argb[r0 * width..(r1 + 1) * width].split_at_mut(width);
        convert_i420_row_pair(y0_row, y1_row, u_row, v_row, head, tail, matrix, full_range);
    }
    if height % 2 == 1 {
        let row = height - 1;
        let y_row = &y_plane[row * width..(row + 1) * width];
        let u_row = &u_plane[(ch - 1) * cw..ch * cw];
        let v_row = &v_plane[(ch - 1) * cw..ch * cw];
        let dst_row = &mut out_argb[row * width..(row + 1) * width];
        for col in 0..width {
            let c_col = col >> 1;
            dst_row[col] = yuv_to_argb(y_row[col], u_row[c_col], v_row[c_col], matrix, full_range);
        }
    }
    STATUS_OK
}

// ---------------------------------------------------------------------------
// Public C ABI — Capabilities
// ---------------------------------------------------------------------------

#[unsafe(no_mangle)]
pub extern "C" fn cubit_video_codecs_caps() -> u32 {
    CAP_H264 | CAP_AV1
}

// ---------------------------------------------------------------------------
// H.264 / AVC Decoder (`rusty_h264-decoder`, BSD-2-Clause, #![forbid(unsafe_code)])
// ---------------------------------------------------------------------------

struct H264Handle {
    decoder: H264Decoder,
}

fn write_h264_frame(
    frame: &H264YuvFrame,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    let w = frame.width;
    let h = frame.height;
    // SAFETY: callers validate out_w and out_h before calling.
    unsafe {
        *out_w = w as u32;
        *out_h = h as u32;
    }
    let Some(pixels) = w.checked_mul(h) else {
        return STATUS_UNSUPPORTED_FORMAT;
    };
    if pixels > max_pixels || pixels > MAX_FRAME_PIXELS {
        return STATUS_BUFFER_TOO_SMALL;
    }
    // SAFETY: caller guarantees out_argb has room for max_pixels >= pixels elements.
    let dst = unsafe { slice::from_raw_parts_mut(out_argb, pixels) };
    let matrix = if w >= 1280 || h >= 720 {
        ColorMatrix::Bt709
    } else {
        ColorMatrix::Bt601
    };
    convert_yuv420_packed(w, h, &frame.y, &frame.u, &frame.v, matrix, false, dst)
}

/// Open a stateful H.264 decoder for multi-frame I/P/B playback.
#[unsafe(no_mangle)]
pub extern "C" fn cubit_h264_open() -> *mut c_void {
    let handle = Box::new(H264Handle {
        decoder: H264Decoder::new(),
    });
    Box::into_raw(handle) as *mut c_void
}

/// Decode one Annex-B H.264 access unit using an open stateful decoder.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_h264_decode_au(
    ctx: *mut c_void,
    data: *const u8,
    len: usize,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    if ctx.is_null() || data.is_null() || len == 0 || out_argb.is_null() || out_w.is_null() || out_h.is_null() {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: ctx was created by cubit_h264_open; data/len is caller-owned input.
    let handle = unsafe { &mut *(ctx as *mut H264Handle) };
    let bytes = unsafe { slice::from_raw_parts(data, len) };

    match handle.decoder.decode(bytes) {
        Ok(Some(frame)) => {
            let rc = write_h264_frame(&frame, out_argb, max_pixels, out_w, out_h);
            handle.decoder.recycle_frame(frame);
            rc
        }
        Ok(None) => STATUS_NO_FRAME,
        Err(_) => STATUS_DECODE_ERROR,
    }
}

/// Close a stateful H.264 decoder opened with `cubit_h264_open`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_h264_close(ctx: *mut c_void) {
    if !ctx.is_null() {
        // SAFETY: ctx was returned by cubit_h264_open and not yet freed.
        let _ = unsafe { Box::from_raw(ctx as *mut H264Handle) };
    }
}

/// One-shot H.264 Annex-B decode (returns the first decoded display-order frame).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_video_decode_h264(
    data: *const u8,
    len: usize,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    if data.is_null() || len == 0 || out_argb.is_null() || out_w.is_null() || out_h.is_null() {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: data/len is a valid input byte slice for the duration of this call.
    let bytes = unsafe { slice::from_raw_parts(data, len) };
    let mut decoder = H264Decoder::new();
    match decoder.decode_stream(bytes) {
        Ok(frames) => {
            let Some(frame) = frames.first() else {
                return STATUS_NO_FRAME;
            };
            write_h264_frame(frame, out_argb, max_pixels, out_w, out_h)
        }
        Err(_) => STATUS_DECODE_ERROR,
    }
}

// ---------------------------------------------------------------------------
// AV1 Decoder (`rav1d`, BSD-2-Clause, pure-Rust port of VideoLAN dav1d)
// ---------------------------------------------------------------------------

struct Av1Handle {
    ctx: Option<Dav1dContext>,
}

impl Drop for Av1Handle {
    fn drop(&mut self) {
        if self.ctx.is_some() {
            // SAFETY: self.ctx was created by dav1d_open.
            unsafe {
                dav1d_close(NonNull::new(&mut self.ctx));
            }
        }
    }
}

fn write_av1_picture(
    pic: &Dav1dPicture,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    if pic.p.w <= 0 || pic.p.h <= 0 || pic.p.bpc != 8 {
        return STATUS_UNSUPPORTED_FORMAT;
    }
    let w = pic.p.w as usize;
    let h = pic.p.h as usize;
    // SAFETY: callers validate out_w and out_h before calling.
    unsafe {
        *out_w = w as u32;
        *out_h = h as u32;
    }
    if w > MAX_FRAME_WIDTH || h > MAX_FRAME_HEIGHT {
        return STATUS_UNSUPPORTED_FORMAT;
    }
    let Some(pixels) = w.checked_mul(h) else {
        return STATUS_UNSUPPORTED_FORMAT;
    };
    if pixels > max_pixels || pixels > MAX_FRAME_PIXELS {
        return STATUS_BUFFER_TOO_SMALL;
    }

    let Some(y_ptr) = pic.data[0] else {
        return STATUS_DECODE_ERROR;
    };
    let y_stride = pic.stride[0];
    let uv_stride = pic.stride[1];
    if y_stride < (w as isize) {
        return STATUS_DECODE_ERROR;
    }

    let (matrix, full_range) = if let Some(seq_ptr) = pic.seq_hdr {
        // SAFETY: seq_hdr is owned by the live Dav1dPicture.
        let seq = unsafe { seq_ptr.as_ref() };
        let m = if seq.mtrx == DAV1D_MC_BT709 {
            ColorMatrix::Bt709
        } else {
            ColorMatrix::Bt601
        };
        (m, seq.color_range != 0)
    } else {
        let m = if w >= 1280 || h >= 720 {
            ColorMatrix::Bt709
        } else {
            ColorMatrix::Bt601
        };
        (m, false)
    };

    // SAFETY: caller guarantees out_argb has room for max_pixels >= pixels elements.
    let dst = unsafe { slice::from_raw_parts_mut(out_argb, pixels) };
    let y_base = y_ptr.as_ptr() as *const u8;

    match pic.p.layout {
        DAV1D_PIXEL_LAYOUT_I400 => {
            for row in 0..h {
                // SAFETY: dav1d guarantees y_base has h rows of y_stride bytes.
                let y_row = unsafe { slice::from_raw_parts(y_base.offset(row as isize * y_stride), w) };
                let dst_row = &mut dst[row * w..(row + 1) * w];
                for col in 0..w {
                    dst_row[col] = yuv_to_argb(y_row[col], 128, 128, matrix, full_range);
                }
            }
            STATUS_OK
        }
        DAV1D_PIXEL_LAYOUT_I420 => {
            let (Some(u_ptr), Some(v_ptr)) = (pic.data[1], pic.data[2]) else {
                return STATUS_DECODE_ERROR;
            };
            let cw = w.div_ceil(2);
            if uv_stride < (cw as isize) {
                return STATUS_DECODE_ERROR;
            }
            let u_base = u_ptr.as_ptr() as *const u8;
            let v_base = v_ptr.as_ptr() as *const u8;
            let row_pairs = h / 2;
            for rp in 0..row_pairs {
                let r0 = rp * 2;
                let r1 = r0 + 1;
                // SAFETY: dav1d guarantees plane pointers cover w x h with their respective strides.
                let y0_row = unsafe { slice::from_raw_parts(y_base.offset(r0 as isize * y_stride), w) };
                let y1_row = unsafe { slice::from_raw_parts(y_base.offset(r1 as isize * y_stride), w) };
                let u_row = unsafe { slice::from_raw_parts(u_base.offset(rp as isize * uv_stride), cw) };
                let v_row = unsafe { slice::from_raw_parts(v_base.offset(rp as isize * uv_stride), cw) };
                let (dst0, dst1) = dst[r0 * w..(r1 + 1) * w].split_at_mut(w);
                convert_i420_row_pair(y0_row, y1_row, u_row, v_row, dst0, dst1, matrix, full_range);
            }
            if h % 2 == 1 {
                let row = h - 1;
                let c_row = (row >> 1) as isize;
                // SAFETY: valid final odd row.
                let y_row = unsafe { slice::from_raw_parts(y_base.offset(row as isize * y_stride), w) };
                let u_row = unsafe { slice::from_raw_parts(u_base.offset(c_row * uv_stride), cw) };
                let v_row = unsafe { slice::from_raw_parts(v_base.offset(c_row * uv_stride), cw) };
                let dst_row = &mut dst[row * w..(row + 1) * w];
                for col in 0..w {
                    let c_col = col >> 1;
                    dst_row[col] = yuv_to_argb(y_row[col], u_row[c_col], v_row[c_col], matrix, full_range);
                }
            }
            STATUS_OK
        }
        DAV1D_PIXEL_LAYOUT_I422 | DAV1D_PIXEL_LAYOUT_I444 => {
            let (Some(u_ptr), Some(v_ptr)) = (pic.data[1], pic.data[2]) else {
                return STATUS_DECODE_ERROR;
            };
            let ss_x = if pic.p.layout == DAV1D_PIXEL_LAYOUT_I422 { 1usize } else { 0usize };
            let cw = w.div_ceil(1 << ss_x);
            if uv_stride < (cw as isize) {
                return STATUS_DECODE_ERROR;
            }
            let u_base = u_ptr.as_ptr() as *const u8;
            let v_base = v_ptr.as_ptr() as *const u8;

            for row in 0..h {
                // SAFETY: dav1d guarantees plane pointers cover w x h with their respective strides.
                let y_row = unsafe { slice::from_raw_parts(y_base.offset(row as isize * y_stride), w) };
                let c_row = row as isize;
                let u_row = unsafe { slice::from_raw_parts(u_base.offset(c_row * uv_stride), cw) };
                let v_row = unsafe { slice::from_raw_parts(v_base.offset(c_row * uv_stride), cw) };
                let dst_row = &mut dst[row * w..(row + 1) * w];
                for col in 0..w {
                    let c_col = col >> ss_x;
                    dst_row[col] = yuv_to_argb(y_row[col], u_row[c_col], v_row[c_col], matrix, full_range);
                }
            }
            STATUS_OK
        }
        _ => STATUS_UNSUPPORTED_FORMAT,
    }
}

fn default_av1_threads() -> i32 {
    std::thread::available_parallelism()
        .map(|n| n.get().clamp(1, 16) as i32)
        .unwrap_or(1)
}

fn open_av1_context(n_threads: i32, max_frame_delay: i32) -> Option<Dav1dContext> {
    let mut settings_uninit = MaybeUninit::<Dav1dSettings>::zeroed();
    // SAFETY: dav1d_default_settings initializes all fields of Dav1dSettings.
    let mut settings = unsafe {
        dav1d_default_settings(NonNull::new_unchecked(settings_uninit.as_mut_ptr()));
        settings_uninit.assume_init()
    };
    settings.n_threads = if n_threads <= 0 {
        default_av1_threads()
    } else {
        n_threads.clamp(1, 32)
    };
    settings.max_frame_delay = max_frame_delay.clamp(0, 16);
    settings.apply_grain = 1;
    settings.frame_size_limit = MAX_FRAME_PIXELS as u32;

    let mut ctx: Option<Dav1dContext> = None;
    // SAFETY: settings is initialized; ctx receives the opened context on 0.
    let rc = unsafe { dav1d_open(NonNull::new(&mut ctx), NonNull::new(&mut settings)) };
    if rc.0 == 0 {
        ctx
    } else {
        None
    }
}

fn decode_av1_with_ctx(
    ctx: Dav1dContext,
    bytes: &[u8],
    drain_after_send: bool,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    let mut d = Dav1dData::default();
    // SAFETY: dav1d_data_create allocates a buffer of bytes.len() owned by `d`.
    let dst_ptr = unsafe { dav1d_data_create(NonNull::new(&mut d), bytes.len()) };
    if dst_ptr.is_null() {
        return STATUS_DECODE_ERROR;
    }
    // SAFETY: dst_ptr points to bytes.len() valid writable bytes.
    unsafe {
        ptr::copy_nonoverlapping(bytes.as_ptr(), dst_ptr, bytes.len());
    }

    let mut pic = Dav1dPicture::default();
    let mut got_pic = false;
    let mut rc_out = STATUS_NO_FRAME;

    // Feed the temporal unit (handling EAGAIN if a prior picture was queued).
    for _ in 0..8 {
        // SAFETY: ctx is a live Dav1dContext and `d` is valid Dav1dData.
        let send_rc = unsafe { dav1d_send_data(Some(ctx), NonNull::new(&mut d)) };
        if send_rc.0 == 0 {
            break;
        }
        // Negative EAGAIN means output buffer is full; drain a picture first.
        // SAFETY: ctx is live, pic receives decoded frame on 0.
        let get_rc = unsafe { dav1d_get_picture(Some(ctx), NonNull::new(&mut pic)) };
        if get_rc.0 == 0 {
            got_pic = true;
            rc_out = write_av1_picture(&pic, out_argb, max_pixels, out_w, out_h);
            // SAFETY: unref picture acquired from dav1d_get_picture.
            unsafe { dav1d_picture_unref(NonNull::new(&mut pic)) };
            continue;
        }
        // Any other error on send_data is a real decode error.
        // SAFETY: release any remaining buffer held by `d`.
        unsafe { dav1d_data_unref(NonNull::new(&mut d)) };
        return STATUS_DECODE_ERROR;
    }
    // SAFETY: ensure `d` is always unreferenced even if partially consumed.
    unsafe { dav1d_data_unref(NonNull::new(&mut d)) };

    if !got_pic {
        let attempts = if drain_after_send { 16 } else { 1 };
        for _ in 0..attempts {
            // SAFETY: ctx is live, pic is zero-initialized.
            let get_rc = unsafe { dav1d_get_picture(Some(ctx), NonNull::new(&mut pic)) };
            if get_rc.0 == 0 {
                rc_out = write_av1_picture(&pic, out_argb, max_pixels, out_w, out_h);
                // SAFETY: unref picture acquired from dav1d_get_picture.
                unsafe { dav1d_picture_unref(NonNull::new(&mut pic)) };
                break;
            }
            if !drain_after_send {
                rc_out = STATUS_EAGAIN;
            }
        }
    }

    rc_out
}

/// Open a multi-threaded stateful AV1 (`rav1d`) decoder with explicit thread
/// count (`0` = auto-detect logical CPUs) and `max_frame_delay` (`0` = auto
/// frame-level pipelining, `1` = zero-delay tile-only threading).
#[unsafe(no_mangle)]
pub extern "C" fn cubit_av1_open_mt(n_threads: u32, max_frame_delay: u32) -> *mut c_void {
    let Some(ctx) = open_av1_context(n_threads as i32, max_frame_delay as i32) else {
        return ptr::null_mut();
    };
    let handle = Box::new(Av1Handle { ctx: Some(ctx) });
    Box::into_raw(handle) as *mut c_void
}

/// Open a stateful AV1 (`rav1d`) decoder using auto multi-threading & frame pipelining.
#[unsafe(no_mangle)]
pub extern "C" fn cubit_av1_open() -> *mut c_void {
    cubit_av1_open_mt(0, 0)
}

/// Drain one buffered decoded frame from a pipelined multi-threaded AV1 decoder (call at EOF).
/// Returns `STATUS_OK` (0) when a picture is produced, or `STATUS_NO_FRAME` (-3) when drained.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_av1_drain(
    ctx: *mut c_void,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    if ctx.is_null() || out_argb.is_null() || out_w.is_null() || out_h.is_null() {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: ctx was created by cubit_av1_open(_mt).
    let handle = unsafe { &mut *(ctx as *mut Av1Handle) };
    let Some(dav1d_ctx) = handle.ctx else {
        return STATUS_INVALID_ARG;
    };
    let mut pic = Dav1dPicture::default();
    // SAFETY: dav1d_ctx is live; dav1d_get_picture drains queued frame-threaded pictures.
    let get_rc = unsafe { dav1d_get_picture(Some(dav1d_ctx), NonNull::new(&mut pic)) };
    if get_rc.0 == 0 {
        let rc = write_av1_picture(&pic, out_argb, max_pixels, out_w, out_h);
        // SAFETY: release picture acquired from dav1d_get_picture.
        unsafe { dav1d_picture_unref(NonNull::new(&mut pic)) };
        rc
    } else {
        STATUS_NO_FRAME
    }
}

/// Submit one AV1 temporal unit (raw OBUs) into a stateful multi-threaded decoder
/// without dropping any queued output frames.
/// Returns:
///   `STATUS_OK` (0)          = packet accepted (caller should now loop `cubit_av1_drain`)
///   `STATUS_EAGAIN` (1)      = output queue full; call `cubit_av1_drain` then retry this packet
///   `STATUS_DECODE_ERROR`    = malformed bitstream
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_av1_send_tu(
    ctx: *mut c_void,
    data: *const u8,
    len: usize,
) -> i32 {
    if ctx.is_null() || data.is_null() || len == 0 {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: ctx was created by cubit_av1_open(_mt); data/len is valid input.
    let handle = unsafe { &mut *(ctx as *mut Av1Handle) };
    let Some(dav1d_ctx) = handle.ctx else {
        return STATUS_INVALID_ARG;
    };
    let bytes = unsafe { slice::from_raw_parts(data, len) };

    let mut d = Dav1dData::default();
    // SAFETY: dav1d_data_create allocates a buffer of bytes.len() owned by `d`.
    let dst_ptr = unsafe { dav1d_data_create(NonNull::new(&mut d), bytes.len()) };
    if dst_ptr.is_null() {
        return STATUS_DECODE_ERROR;
    }
    // SAFETY: dst_ptr points to bytes.len() valid writable bytes.
    unsafe {
        ptr::copy_nonoverlapping(bytes.as_ptr(), dst_ptr, bytes.len());
    }
    // SAFETY: dav1d_ctx is live and `d` is valid Dav1dData.
    let send_rc = unsafe { dav1d_send_data(Some(dav1d_ctx), NonNull::new(&mut d)) };
    // SAFETY: release unconsumed buffer on EAGAIN or error.
    unsafe { dav1d_data_unref(NonNull::new(&mut d)) };
    if send_rc.0 == 0 {
        STATUS_OK
    } else if send_rc.0 == -11 {
        // POSIX -EAGAIN: output queue full, drain a picture before resending.
        STATUS_EAGAIN
    } else {
        STATUS_DECODE_ERROR
    }
}

/// Decode one AV1 temporal unit (raw OBUs, e.g. one IVF frame or MP4 av01 sample).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_av1_decode_tu(
    ctx: *mut c_void,
    data: *const u8,
    len: usize,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    if ctx.is_null() || data.is_null() || len == 0 || out_argb.is_null() || out_w.is_null() || out_h.is_null() {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: ctx was created by cubit_av1_open; data/len is caller-owned input.
    let handle = unsafe { &mut *(ctx as *mut Av1Handle) };
    let Some(dav1d_ctx) = handle.ctx else {
        return STATUS_INVALID_ARG;
    };
    let bytes = unsafe { slice::from_raw_parts(data, len) };
    decode_av1_with_ctx(dav1d_ctx, bytes, false, out_argb, max_pixels, out_w, out_h)
}

/// Flush buffered reference state in a stateful AV1 decoder (e.g. on seek).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_av1_flush(ctx: *mut c_void) {
    if ctx.is_null() {
        return;
    }
    // SAFETY: ctx was created by cubit_av1_open.
    let handle = unsafe { &mut *(ctx as *mut Av1Handle) };
    if let Some(dav1d_ctx) = handle.ctx {
        // SAFETY: dav1d_ctx is live.
        unsafe { dav1d_flush(dav1d_ctx) };
    }
}

/// Close a stateful AV1 decoder opened with `cubit_av1_open`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_av1_close(ctx: *mut c_void) {
    if !ctx.is_null() {
        // SAFETY: ctx was created by cubit_av1_open and not yet freed.
        let _ = unsafe { Box::from_raw(ctx as *mut Av1Handle) };
    }
}

/// One-shot AV1 temporal-unit decode (Sequence Header OBU + Frame OBU -> 0xAARRGGBB).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_video_decode_av1(
    data: *const u8,
    len: usize,
    out_argb: *mut u32,
    max_pixels: usize,
    out_w: *mut u32,
    out_h: *mut u32,
) -> i32 {
    if data.is_null() || len == 0 || out_argb.is_null() || out_w.is_null() || out_h.is_null() {
        return STATUS_INVALID_ARG;
    }
    let Some(dav1d_ctx) = open_av1_context(1, 1) else {
        return STATUS_DECODE_ERROR;
    };
    let handle = Av1Handle {
        ctx: Some(dav1d_ctx),
    };
    // SAFETY: data/len is a valid input byte slice for the duration of this call.
    let bytes = unsafe { slice::from_raw_parts(data, len) };
    let rc = decode_av1_with_ctx(dav1d_ctx, bytes, true, out_argb, max_pixels, out_w, out_h);
    drop(handle);
    rc
}

// ---------------------------------------------------------------------------
// Unit tests (real H.264 encode->decode + real AV1 OBU decode + fuzz guardrails)
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use rusty_h264_encoder::{Encoder, EncoderConfig};

    #[test]
    fn caps_report_both_codecs() {
        let caps = cubit_video_codecs_caps();
        assert_ne!(caps & CAP_H264, 0, "H.264 decoder must be enabled");
        assert_ne!(caps & CAP_AV1, 0, "AV1 decoder must be enabled");
    }

    #[test]
    fn h264_real_encode_and_decode_roundtrip() {
        let w = 64usize;
        let h = 48usize;
        // Build a synthetic YUV420 frame with distinct blue-top / warm-bottom regions.
        let mut y = vec![0u8; w * h];
        let mut u = vec![128u8; (w / 2) * (h / 2)];
        let mut v = vec![128u8; (w / 2) * (h / 2)];
        for row in 0..h {
            for col in 0..w {
                y[row * w + col] = if row < h / 2 { 90 } else { 190 };
            }
        }
        for row in 0..(h / 2) {
            for col in 0..(w / 2) {
                if row < h / 4 {
                    u[row * (w / 2) + col] = 190; // cool blue
                    v[row * (w / 2) + col] = 100;
                } else {
                    u[row * (w / 2) + col] = 90; // warm orange
                    v[row * (w / 2) + col] = 185;
                }
            }
        }

        let mut cfg = EncoderConfig::baseline(w, h);
        cfg.qp = 18;
        let mut enc = Encoder::new(cfg).expect("encoder config valid");
        let frame = H264YuvFrame {
            width: w,
            height: h,
            y,
            u,
            v,
        };
        let annex_b = enc.encode(&frame);
        assert!(annex_b.len() > 20, "encoded H.264 stream too short");

        let mut argb = vec![0u32; w * h];
        let mut out_w = 0u32;
        let mut out_h = 0u32;
        // SAFETY: valid buffers and pointers.
        let rc = unsafe {
            cubit_video_decode_h264(
                annex_b.as_ptr(),
                annex_b.len(),
                argb.as_mut_ptr(),
                argb.len(),
                &mut out_w,
                &mut out_h,
            )
        };
        assert_eq!(rc, STATUS_OK);
        assert_eq!(out_w as usize, w);
        assert_eq!(out_h as usize, h);

        // Verify top half is bluish (B > R) and bottom half is warm (R > B).
        let top_px = argb[(h / 4) * w + (w / 2)];
        let top_r = (top_px >> 16) & 0xFF;
        let top_b = top_px & 0xFF;
        assert!(top_b > top_r + 30, "top pixel should be blue: 0x{top_px:08X}");

        let bot_px = argb[(3 * h / 4) * w + (w / 2)];
        let bot_r = (bot_px >> 16) & 0xFF;
        let bot_b = bot_px & 0xFF;
        assert!(bot_r > bot_b + 30, "bottom pixel should be warm: 0x{bot_px:08X}");
    }

    #[test]
    fn h264_stateful_multi_frame_playback() {
        let w = 64usize;
        let h = 48usize;
        let mut cfg = EncoderConfig::baseline(w, h);
        cfg.qp = 22;
        let mut enc = Encoder::new(cfg).expect("encoder config valid");
        let ctx = cubit_h264_open();
        assert!(!ctx.is_null());

        let mut argb = vec![0u32; w * h];
        let mut out_w = 0u32;
        let mut out_h = 0u32;

        for idx in 0..4u8 {
            let luma = 50u8.saturating_add(idx * 45);
            let frame = H264YuvFrame {
                width: w,
                height: h,
                y: vec![luma; w * h],
                u: vec![128u8; (w / 2) * (h / 2)],
                v: vec![128u8; (w / 2) * (h / 2)],
            };
            let au = enc.encode(&frame);
            // SAFETY: valid open context and output buffer.
            let rc = unsafe {
                cubit_h264_decode_au(
                    ctx,
                    au.as_ptr(),
                    au.len(),
                    argb.as_mut_ptr(),
                    argb.len(),
                    &mut out_w,
                    &mut out_h,
                )
            };
            assert_eq!(rc, STATUS_OK, "frame {idx} decode failed");
            assert_eq!(out_w as usize, w);
            assert_eq!(out_h as usize, h);
        }

        // SAFETY: close opened handle.
        unsafe { cubit_h264_close(ctx) };
    }

    #[test]
    fn av1_real_rav1d_decode_svt_av1_keyframe() {
        // Real 64x64 AV1 Main-profile keyframe OBU encoded with SVT-AV1 v4.1.0:
        // top half cool blue (Y=90, U=190, V=100), bottom half warm amber (Y=190, U=90, V=185).
        const AV1_OBU: &[u8] = &[
            18, 0, 10, 10, 0, 0, 0, 2, 175, 255, 137, 95, 32, 8, 50, 41, 16, 0, 155, 130,
            3, 12, 16, 64, 0, 2, 180, 78, 197, 179, 189, 25, 170, 101, 10, 201, 126, 35,
            208, 62, 198, 112, 108, 15, 9, 104, 199, 60, 0, 83, 69, 105, 151, 35, 233,
            203, 94,
        ];
        let mut argb = vec![0u32; 64 * 64];
        let mut out_w = 0u32;
        let mut out_h = 0u32;
        // SAFETY: valid input OBU and output buffer.
        let rc = unsafe {
            cubit_video_decode_av1(
                AV1_OBU.as_ptr(),
                AV1_OBU.len(),
                argb.as_mut_ptr(),
                argb.len(),
                &mut out_w,
                &mut out_h,
            )
        };
        assert_eq!(rc, STATUS_OK, "rav1d must decode real SVT-AV1 keyframe");
        assert_eq!(out_w, 64);
        assert_eq!(out_h, 64);

        let top_px = argb[16 * 64 + 32];
        let top_r = (top_px >> 16) & 0xFF;
        let top_b = top_px & 0xFF;
        assert!(top_b > top_r + 30, "AV1 top pixel should be blue: 0x{top_px:08X}");

        let bot_px = argb[48 * 64 + 32];
        let bot_r = (bot_px >> 16) & 0xFF;
        let bot_b = bot_px & 0xFF;
        assert!(bot_r > bot_b + 30, "AV1 bottom pixel should be warm: 0x{bot_px:08X}");
    }

    #[test]
    fn av1_real_rav1d_open_and_reject_garbage_safely() {
        let ctx = cubit_av1_open();
        assert!(!ctx.is_null(), "rav1d context must open cleanly");

        let garbage = [0xFFu8, 0x00, 0xAA, 0x55, 0x12, 0x34, 0x56, 0x78];
        let mut argb = vec![0u32; 64 * 64];
        let mut out_w = 0u32;
        let mut out_h = 0u32;
        // SAFETY: valid buffers and live context.
        let rc = unsafe {
            cubit_av1_decode_tu(
                ctx,
                garbage.as_ptr(),
                garbage.len(),
                argb.as_mut_ptr(),
                argb.len(),
                &mut out_w,
                &mut out_h,
            )
        };
        assert_ne!(rc, STATUS_OK, "garbage must not decode as a valid AV1 frame");

        // SAFETY: flush & close live context.
        unsafe {
            cubit_av1_flush(ctx);
            cubit_av1_close(ctx);
        }
    }
}
