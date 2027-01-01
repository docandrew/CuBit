// SPDX-License-Identifier: MIT OR Apache-2.0
//! CuBit `process-observer` IPC client (`CuBit.Process_Observer`).

use crate::{
    Endpoint, MappedMemory, Message, Process, RIGHT_READ, RIGHT_WRITE, SentHandle,
};

const LIST_LABEL: u32 = 0x0107;
const REPLY_OK: u32 = 0xF000;

const PAGE_BYTES: usize = 4096;
const RECORD_BYTES: usize = 128;
const PAGE_RECORDS: usize = PAGE_BYTES / RECORD_BYTES;

const PID_OFFSET: usize = 0;
const FRAMES_OFFSET: usize = 20;
const NAME_LENGTH_OFFSET: usize = 32;
const NAME_OFFSET: usize = 33;
const NAME_MAX: usize = 16;
const IDENTITY_LENGTH_OFFSET: usize = 49;
const IDENTITY_OFFSET: usize = 50;
const IDENTITY_MAX: usize = 64;

/// A single decoded process record from `process-observer`.
#[derive(Clone, Copy, Debug)]
pub struct ProcessRecord {
    pub pid: u64,
    pub frames: u32,
    pub name: [u8; NAME_MAX],
    pub name_len: usize,
    pub identity: [u8; IDENTITY_MAX],
    pub identity_len: usize,
}

impl ProcessRecord {
    pub fn name_bytes(&self) -> &[u8] {
        &self.name[..self.name_len]
    }

    pub fn identity_bytes(&self) -> &[u8] {
        &self.identity[..self.identity_len]
    }

    pub fn rss_bytes(&self) -> u64 {
        u64::from(self.frames) * (PAGE_BYTES as u64)
    }
}

fn read_u32_le(buf: &[u8], off: usize) -> u32 {
    u32::from_le_bytes([buf[off], buf[off + 1], buf[off + 2], buf[off + 3]])
}

fn read_u64_le(buf: &[u8], off: usize) -> u64 {
    u64::from_le_bytes([
        buf[off],
        buf[off + 1],
        buf[off + 2],
        buf[off + 3],
        buf[off + 4],
        buf[off + 5],
        buf[off + 6],
        buf[off + 7],
    ])
}

/// Query `process-observer` (`List_Label = 0x0107`) for the process matching
/// `process_name` (by process name or manifest identity) and return
/// `Some((frames, bytes))` where `bytes = frames * 4096`.
pub fn own_rss_frames(
    observer: &Endpoint,
    self_proc: &Process,
    process_name: &str,
) -> Option<(u32, u64)> {
    let page = MappedMemory::create(self_proc, 1, true).ok()?;
    let target = process_name.as_bytes();
    let mut first_record: u64 = 0;

    for _ in 0..32 {
        let req = Message::new(LIST_LABEL, 2, [0, first_record, 0, 0]);
        let handles = [SentHandle::copy_memory(page.memory(), RIGHT_READ | RIGHT_WRITE)];
        let (reply, mut rec) = observer.call_with(req, &handles, 0).ok()?;
        let sent_taken = rec.sent_taken;
        rec.close_remaining();
        if !sent_taken || reply.tag.label != REPLY_OK {
            return None;
        }
        let written = (reply.words[1] as usize).min(PAGE_RECORDS);
        let total = reply.words[2];
        if written == 0 {
            return None;
        }

        let buf = page.as_slice();
        for i in 0..written {
            let off = i * RECORD_BYTES;
            let rec_bytes = &buf[off..off + RECORD_BYTES];
            let frames = read_u32_le(rec_bytes, FRAMES_OFFSET);
            let name_len = (rec_bytes[NAME_LENGTH_OFFSET] as usize).min(NAME_MAX);
            let name = &rec_bytes[NAME_OFFSET..NAME_OFFSET + name_len];
            let id_len = (rec_bytes[IDENTITY_LENGTH_OFFSET] as usize).min(IDENTITY_MAX);
            let identity = &rec_bytes[IDENTITY_OFFSET..IDENTITY_OFFSET + id_len];

            let matched = name == target
                || identity == target
                || (name_len == NAME_MAX
                    && target.len() >= NAME_MAX - 2
                    && name.starts_with(&target[..NAME_MAX.min(target.len())]));
            if matched {
                let _ = read_u64_le(rec_bytes, PID_OFFSET);
                return Some((frames, u64::from(frames) * (PAGE_BYTES as u64)));
            }
        }

        first_record += written as u64;
        if first_record >= total {
            break;
        }
    }

    None
}
