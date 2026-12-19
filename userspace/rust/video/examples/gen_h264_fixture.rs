//! Generates real spec-compliant 384x216 H.264 Annex-B (.h264) and ISO BMFF
//! MP4 (avc1 + avcC + stco + stsz + mdat) test fixtures using `rusty_h264-encoder`.

use rusty_h264_common::YuvFrame;
use rusty_h264_encoder::{Encoder, EncoderConfig};
use std::env;
use std::fs;

fn build_box(kind: &[u8; 4], payload: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(8 + payload.len());
    out.extend_from_slice(&((8 + payload.len()) as u32).to_be_bytes());
    out.extend_from_slice(kind);
    out.extend_from_slice(payload);
    out
}

fn split_annex_b_nalus(data: &[u8]) -> Vec<&[u8]> {
    let mut starts = Vec::new();
    let mut i = 0;
    while i + 3 <= data.len() {
        if i + 4 <= data.len() && data[i..i + 4] == [0, 0, 0, 1] {
            starts.push((i, i + 4));
            i += 4;
        } else if data[i..i + 3] == [0, 0, 1] {
            starts.push((i, i + 3));
            i += 3;
        } else {
            i += 1;
        }
    }
    let mut nalus = Vec::new();
    for idx in 0..starts.len() {
        let s = starts[idx].1;
        let e = if idx + 1 < starts.len() {
            starts[idx + 1].0
        } else {
            data.len()
        };
        if s < e {
            nalus.push(&data[s..e]);
        }
    }
    nalus
}

fn build_avc1_mp4(w: u16, h: u16, annex_b: &[u8]) -> Vec<u8> {
    let nalus = split_annex_b_nalus(annex_b);
    let mut sps: Vec<&[u8]> = Vec::new();
    let mut pps: Vec<&[u8]> = Vec::new();
    let mut avcc_sample = Vec::new();

    for nal in nalus {
        match nal[0] & 0x1F {
            7 => sps.push(nal),
            8 => pps.push(nal),
            _ => {
                avcc_sample.extend_from_slice(&(nal.len() as u32).to_be_bytes());
                avcc_sample.extend_from_slice(nal);
            }
        }
    }

    // ISO 14496-15 AVCDecoderConfigurationRecord
    let mut avcc_pay = Vec::new();
    let profile = sps.first().and_then(|s| s.get(1).copied()).unwrap_or(66);
    let compat = sps.first().and_then(|s| s.get(2).copied()).unwrap_or(0xC0);
    let level = sps.first().and_then(|s| s.get(3).copied()).unwrap_or(30);
    avcc_pay.extend_from_slice(&[1, profile, compat, level, 0xFF, 0xE0 | (sps.len() as u8 & 0x1F)]);
    for s in &sps {
        avcc_pay.extend_from_slice(&(s.len() as u16).to_be_bytes());
        avcc_pay.extend_from_slice(s);
    }
    avcc_pay.push(pps.len() as u8);
    for p in &pps {
        avcc_pay.extend_from_slice(&(p.len() as u16).to_be_bytes());
        avcc_pay.extend_from_slice(p);
    }
    let avcc = build_box(b"avcC", &avcc_pay);

    // VisualSampleEntry ('avc1'): 78-byte payload before child boxes (total 86 bytes incl. 8-byte header)
    let mut avc1_pay = vec![0u8; 78];
    avc1_pay[6..8].copy_from_slice(&1u16.to_be_bytes());
    avc1_pay[24..26].copy_from_slice(&w.to_be_bytes());
    avc1_pay[26..28].copy_from_slice(&h.to_be_bytes());
    avc1_pay[28..32].copy_from_slice(&0x0048_0000u32.to_be_bytes());
    avc1_pay[32..36].copy_from_slice(&0x0048_0000u32.to_be_bytes());
    avc1_pay[40..42].copy_from_slice(&1u16.to_be_bytes());
    avc1_pay[74..76].copy_from_slice(&24u16.to_be_bytes());
    avc1_pay[76..78].copy_from_slice(&0xFFFFu16.to_be_bytes());
    avc1_pay.extend_from_slice(&avcc);
    let avc1 = build_box(b"avc1", &avc1_pay);

    let mut stsd_pay = Vec::new();
    stsd_pay.extend_from_slice(&0u32.to_be_bytes());
    stsd_pay.extend_from_slice(&1u32.to_be_bytes());
    stsd_pay.extend_from_slice(&avc1);
    let stsd = build_box(b"stsd", &stsd_pay);

    let mut stts_pay = Vec::new();
    stts_pay.extend_from_slice(&0u32.to_be_bytes());
    stts_pay.extend_from_slice(&1u32.to_be_bytes());
    stts_pay.extend_from_slice(&1u32.to_be_bytes());
    stts_pay.extend_from_slice(&33u32.to_be_bytes());
    let stts = build_box(b"stts", &stts_pay);

    let mut stss_pay = Vec::new();
    stss_pay.extend_from_slice(&0u32.to_be_bytes());
    stss_pay.extend_from_slice(&1u32.to_be_bytes());
    stss_pay.extend_from_slice(&1u32.to_be_bytes());
    let stss = build_box(b"stss", &stss_pay);

    let mut stsz_pay = Vec::new();
    stsz_pay.extend_from_slice(&0u32.to_be_bytes());
    stsz_pay.extend_from_slice(&0u32.to_be_bytes()); // variable sizes
    stsz_pay.extend_from_slice(&1u32.to_be_bytes()); // 1 sample
    stsz_pay.extend_from_slice(&(avcc_sample.len() as u32).to_be_bytes());
    let stsz = build_box(b"stsz", &stsz_pay);

    let ftyp = build_box(b"ftyp", b"isom\x00\x00\x02\x00isomavc1");
    let mut mvhd_pay = vec![0u8; 100];
    mvhd_pay[12..16].copy_from_slice(&1000u32.to_be_bytes());
    mvhd_pay[16..20].copy_from_slice(&1000u32.to_be_bytes());
    mvhd_pay[20..24].copy_from_slice(&0x0001_0000u32.to_be_bytes());
    let mvhd = build_box(b"mvhd", &mvhd_pay);

    let mut tkhd_pay = vec![0u8; 84];
    tkhd_pay[76..80].copy_from_slice(&((w as u32) << 16).to_be_bytes());
    tkhd_pay[80..84].copy_from_slice(&((h as u32) << 16).to_be_bytes());
    let tkhd = build_box(b"tkhd", &tkhd_pay);

    // Two-pass to compute exact mdat payload offset for stco
    let build_moov = |chunk_off: u32| -> Vec<u8> {
        let mut stco_pay = Vec::new();
        stco_pay.extend_from_slice(&0u32.to_be_bytes());
        stco_pay.extend_from_slice(&1u32.to_be_bytes());
        stco_pay.extend_from_slice(&chunk_off.to_be_bytes());
        let stco = build_box(b"stco", &stco_pay);
        let mut stbl_pay = Vec::new();
        stbl_pay.extend_from_slice(&stsd);
        stbl_pay.extend_from_slice(&stts);
        stbl_pay.extend_from_slice(&stss);
        stbl_pay.extend_from_slice(&stsz);
        stbl_pay.extend_from_slice(&stco);
        let stbl = build_box(b"stbl", &stbl_pay);
        let minf = build_box(b"minf", &stbl);
        let mdia = build_box(b"mdia", &minf);
        let mut trak_pay = Vec::new();
        trak_pay.extend_from_slice(&tkhd);
        trak_pay.extend_from_slice(&mdia);
        let trak = build_box(b"trak", &trak_pay);
        let mut moov_pay = Vec::new();
        moov_pay.extend_from_slice(&mvhd);
        moov_pay.extend_from_slice(&trak);
        build_box(b"moov", &moov_pay)
    };

    let moov_est = build_moov(0);
    let mdat_payload_off = (ftyp.len() + moov_est.len() + 8) as u32;
    let moov = build_moov(mdat_payload_off);
    let mdat = build_box(b"mdat", &avcc_sample);

    let mut mp4 = Vec::new();
    mp4.extend_from_slice(&ftyp);
    mp4.extend_from_slice(&moov);
    mp4.extend_from_slice(&mdat);
    mp4
}

fn main() {
    let args: Vec<String> = env::args().collect();
    if args.len() != 3 {
        eprintln!("usage: {} <out.h264> <out.mp4>", args[0]);
        std::process::exit(1);
    }

    let w = 384usize;
    let h = 216usize;
    // Synthesize a vivid Pacific Northwest golden-hour coastal sunset frame in YUV420p.
    let mut y = vec![0u8; w * h];
    let mut u = vec![128u8; (w / 2) * (h / 2)];
    let mut v = vec![128u8; (w / 2) * (h / 2)];

    let horiz = (h * 46) / 100;
    for row in 0..h {
        for col in 0..w {
            let luma = if row < horiz {
                // Deep twilight sky transitioning to golden horizon glow
                let t = (row * 160) / horiz;
                (54 + t).min(230) as u8
            } else {
                // Ocean reflection & dark coastal pine cliff
                let d = row - horiz;
                if col < (w * 38) / 100 {
                    (42 + (d / 4)).min(90) as u8
                } else {
                    (175usize.saturating_sub(d / 2)).max(60) as u8
                }
            };
            y[row * w + col] = luma;
        }
    }
    for row in 0..(h / 2) {
        let full_row = row * 2;
        for col in 0..(w / 2) {
            let full_col = col * 2;
            let (cb, cr) = if full_row < horiz / 2 {
                (176u8, 102u8) // cool twilight blue zenith
            } else if full_row < horiz {
                (92u8, 178u8) // warm amber sunset band
            } else if full_col < (w * 38) / 100 {
                (118u8, 114u8) // deep pine cliff
            } else {
                (154u8, 118u8) // dusk coastal sea
            };
            u[row * (w / 2) + col] = cb;
            v[row * (w / 2) + col] = cr;
        }
    }

    let mut cfg = EncoderConfig::baseline(w, h);
    cfg.qp = 20;
    let mut enc = Encoder::new(cfg).expect("valid H.264 encoder config");
    let frame = YuvFrame {
        width: w,
        height: h,
        y,
        u,
        v,
    };
    let annex_b = enc.encode(&frame);
    let mp4 = build_avc1_mp4(w as u16, h as u16, &annex_b);

    fs::write(&args[1], &annex_b).expect("write .h264");
    fs::write(&args[2], &mp4).expect("write .mp4");
}
