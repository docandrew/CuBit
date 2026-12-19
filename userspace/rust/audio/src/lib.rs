//! Pure-Rust `#![no_std]` zero-allocation MPEG Layer I/II/III (MP3) decoder
//! for CuBit Amp (`music.app`, `CuBit.Audio_Codecs`).
//!
//! Powered by `nanomp3-core` (MIT OR Apache-2.0, `#![forbid(unsafe_code)]`),
//! a bit-exact safe Rust port of `minimp3`.

#![cfg_attr(feature = "native", no_std)]
#![deny(unsafe_op_in_unsafe_fn)]

use core::cell::UnsafeCell;
use core::mem::MaybeUninit;
use core::slice;

use nanomp3_core::{Channels, Decoder, MAX_SAMPLES_PER_FRAME};

#[cfg(all(feature = "native", not(test)))]
#[panic_handler]
fn panic(_info: &core::panic::PanicInfo) -> ! {
    loop {
        core::hint::spin_loop();
    }
}

/// Static zero-allocation decoder slot (owned exclusively by Music_Stream's
/// single background network/decode thread or hosted test thread).
struct DecoderSlot {
    init: UnsafeCell<bool>,
    dec: UnsafeCell<MaybeUninit<Decoder>>,
}

// SAFETY: CuBit Amp calls reset/decode strictly sequentially from one decode thread.
unsafe impl Sync for DecoderSlot {}

static SLOT: DecoderSlot = DecoderSlot {
    init: UnsafeCell::new(false),
    dec: UnsafeCell::new(MaybeUninit::uninit()),
};

/// Returns capability bitmask (bit 0 = MP3 Layer I/II/III active).
#[unsafe(no_mangle)]
pub extern "C" fn cubit_mp3_caps() -> u32 {
    1
}

/// Reset the MP3 decoder state cleanly before starting a new stream or track.
#[unsafe(no_mangle)]
pub extern "C" fn cubit_mp3_reset() {
    // SAFETY: single decoder owner.
    unsafe {
        (*SLOT.dec.get()).write(Decoder::new());
        *SLOT.init.get() = true;
    }
}

/// Decode one MPEG audio frame from `data[0..len]`.
///
/// Always writes interleaved **stereo** `i16` samples into `out_pcm` (mono
/// frames are duplicated L=R so the caller always receives stereo frames).
///
/// Returns the number of input bytes consumed (`0` means more input bytes are
/// needed before a complete frame can be decoded).
/// Sets `*out_frames` to the number of stereo frames written (`0` if skipped or
/// still priming the bit reservoir).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_mp3_decode_frame(
    data: *const u8,
    len: usize,
    out_pcm: *mut i16,
    out_cap_samples: usize,
    out_frames: *mut u32,
    out_channels: *mut u32,
    out_sample_rate: *mut u32,
    out_bitrate: *mut u32,
) -> usize {
    if !out_frames.is_null() {
        unsafe { *out_frames = 0 };
    }
    if !out_channels.is_null() {
        unsafe { *out_channels = 0 };
    }
    if !out_sample_rate.is_null() {
        unsafe { *out_sample_rate = 0 };
    }
    if !out_bitrate.is_null() {
        unsafe { *out_bitrate = 0 };
    }
    if data.is_null() || len == 0 || out_pcm.is_null() || out_cap_samples < MAX_SAMPLES_PER_FRAME {
        return 0;
    }

    // SAFETY: caller guarantees valid slices of `len` and `out_cap_samples`.
    let input = unsafe { slice::from_raw_parts(data, len) };
    let out = unsafe { slice::from_raw_parts_mut(out_pcm, out_cap_samples) };

    // SAFETY: single decoder owner.
    let dec = unsafe {
        if !*SLOT.init.get() {
            (*SLOT.dec.get()).write(Decoder::new());
            *SLOT.init.get() = true;
        }
        (*SLOT.dec.get()).assume_init_mut()
    };

    let (consumed, result) = dec.decode(input, &mut out[..MAX_SAMPLES_PER_FRAME]);
    if let Ok(info) = result {
        let frames = info.samples_produced;
        if frames > 0 {
            if info.channels == Channels::Mono {
                // Expand mono in-place from the back so we don't overwrite unread samples.
                let mut i = frames;
                while i > 0 {
                    i -= 1;
                    let s = out[i];
                    out[i * 2] = s;
                    out[i * 2 + 1] = s;
                }
            }
            if !out_frames.is_null() {
                unsafe { *out_frames = frames as u32 };
            }
            if !out_channels.is_null() {
                unsafe { *out_channels = info.channels.num() as u32 };
            }
            if !out_sample_rate.is_null() {
                unsafe { *out_sample_rate = info.sample_rate };
            }
            if !out_bitrate.is_null() {
                unsafe { *out_bitrate = info.bitrate };
            }
        }
    }

    consumed
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reset_and_garbage_input_are_safe() {
        assert_eq!(cubit_mp3_caps(), 1);
        cubit_mp3_reset();
        let junk = [0x12u8; 512];
        let mut pcm = [0i16; MAX_SAMPLES_PER_FRAME];
        let mut frames = 99u32;
        let mut ch = 99u32;
        let mut sr = 99u32;
        let mut br = 99u32;
        let consumed = unsafe {
            cubit_mp3_decode_frame(
                junk.as_ptr(),
                junk.len(),
                pcm.as_mut_ptr(),
                pcm.len(),
                &mut frames,
                &mut ch,
                &mut sr,
                &mut br,
            )
        };
        assert_eq!(frames, 0);
        assert!(consumed <= junk.len());
    }
}
