// SPDX-License-Identifier: MIT OR Apache-2.0
//! Wire constants and record codecs for `CuBit.Volume_Backend_Protocol`
//! (`0x0501..0x0512`).

pub const OP_MOUNT: u32 = 0x0501;
pub const OP_FLUSH_VOLUME: u32 = 0x0503;
pub const OP_REBIND: u32 = 0x0504;
pub const OP_STAT_VOLUME: u32 = 0x0505;
pub const OP_LOOKUP_PATH: u32 = 0x0506;
pub const OP_LOOKUP_CHILD: u32 = 0x0507;
pub const OP_STAT_OBJECT: u32 = 0x0508;
pub const OP_READ_DIR: u32 = 0x0509;
pub const OP_READ_DATA: u32 = 0x050A;
pub const OP_WRITE_DATA: u32 = 0x050B;
pub const OP_CREATE_FILE: u32 = 0x050C;
pub const OP_RESIZE_FILE: u32 = 0x050D;
pub const OP_UNLINK: u32 = 0x050E;
pub const OP_RECLAIM_OBJECT: u32 = 0x050F;
pub const OP_RENAME: u32 = 0x0510;
pub const OP_MKDIR: u32 = 0x0511;
pub const OP_RMDIR: u32 = 0x0512;
pub const OP_OPEN_BACKEND_RING: u32 = 0x0513;
pub const OP_CLOSE_BACKEND_RING: u32 = 0x0514;
pub const OP_READ_DIR_PAGES: u32 = 0x0515;

pub const REPLY_OK: u32 = 0xF000;
pub const REPLY_ERR: u32 = 0xF001;
pub const REPLY_NO_SPACE: u32 = 0xF002;
pub const REPLY_READ_ONLY: u32 = 0xF003;
pub const REPLY_OUT_OF_RANGE: u32 = 0xF004;
pub const REPLY_FILE_RANGE_UNSUPPORTED: u32 = 0xF005;
pub const REPLY_IO_ERROR: u32 = 0xF006;
pub const REPLY_ACCESS_DENIED: u32 = 0xF007;
pub const REPLY_MALFORMED_FILESYSTEM: u32 = 0xF008;
pub const REPLY_WRONG_OBJECT_TYPE: u32 = 0xF009;
pub const REPLY_ALREADY_EXISTS: u32 = 0xF00A;
pub const REPLY_NOT_FOUND: u32 = 0xF00B;
pub const REPLY_RECOVERY_REQUIRED: u32 = 0xF00C;
pub const REPLY_DURABILITY_UNSUPPORTED: u32 = 0xF00D;
pub const REPLY_UNSUPPORTED_OBJECT: u32 = 0xF00E;
pub const REPLY_SHARING_VIOLATION: u32 = 0xF00F;
pub const REPLY_NOT_EMPTY: u32 = 0xF010;
pub const REPLY_IS_DIRECTORY: u32 = 0xF011;
pub const REPLY_INVALID_MOVE: u32 = 0xF012;
pub const REPLY_CROSS_VOLUME: u32 = 0xF013;
pub const REPLY_BUSY: u32 = 0xF016;
pub const REPLY_UNSUPPORTED_FS: u32 = 0xF019;

pub const BACKEND_EXT2: u32 = 1;
pub const BACKEND_EXT3: u32 = 2;
pub const BACKEND_FAT32: u32 = 3;
pub const BACKEND_BCACHEFS: u32 = 4;

pub const FLAG_READ_ONLY: u32 = 1 << 0;
pub const FLAG_JOURNALED: u32 = 1 << 1;
pub const FLAG_DURABLE_FLUSH: u32 = 1 << 2;

pub const OBJECT_KIND_UNKNOWN: u32 = 0;
pub const OBJECT_KIND_REGULAR: u32 = 1;
pub const OBJECT_KIND_DIRECTORY: u32 = 2;
pub const OBJECT_KIND_SYMLINK: u32 = 3;

pub const READ_DIR_FLAG_WANT_STAT: u64 = 1 << 0;

pub const VOLUME_STAT_RECORD_BYTES: usize = 64;
pub const OBJECT_ATTR_RECORD_BYTES: usize = 72;
pub const BACKEND_DIR_ENTRY_BYTES: usize = 336;
pub const MAX_DIR_BATCH: usize = 128;
pub const MAX_DIR_NAME_BYTES: usize = 255;

/// Persistent zero-syscall `Volume_Backend_Ring` v2 geometry matching
/// `CuBit.Volume_Backend_Protocol` byte-for-byte.
pub const RING_PROTOCOL_VERSION: u64 = 1;
pub const RING_SLOT_BITS: usize = 6;
pub const RING_SLOTS: usize = 1 << RING_SLOT_BITS;
pub const RING_PAGE_BYTES: usize = 4096;
pub const RING_CLIENT_HDR_PAGES: usize = 2;
pub const RING_SERVER_HDR_PAGES: usize = 2;
pub const RING_CLIENT_ARENA_OFF: usize = RING_CLIENT_HDR_PAGES * RING_PAGE_BYTES;
pub const RING_SERVER_ARENA_OFF: usize = RING_SERVER_HDR_PAGES * RING_PAGE_BYTES;
pub const RING_DEFAULT_PAGES: usize = 256;
pub const RING_MAX_PAGES: usize = 512;

/// 64-byte SQE (`Token` + `Ring_Request`), 64 fit in one 4 KiB page.
#[repr(C, align(8))]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct RingSubmission {
    pub token: u64,
    pub opcode: u32,
    pub flags: u32,
    pub w0: u64,
    pub w1: u64,
    pub w2: u64,
    pub w3: u64,
    pub data_len: u64,
    pub reserved: u64,
}

/// 64-byte CQE (`Token` + `Ring_Result`), 64 fit in one 4 KiB page.
#[repr(C, align(8))]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct RingCompletion {
    pub token: u64,
    pub reply_label: u32,
    pub word_count: u32,
    pub w0: u64,
    pub w1: u64,
    pub w2: u64,
    pub w3: u64,
    pub data_len: u64,
    pub reserved: u64,
}

const _: () = {
    assert!(core::mem::size_of::<RingSubmission>() == 64);
    assert!(core::mem::size_of::<RingCompletion>() == 64);
    assert!(core::mem::offset_of!(RingSubmission, opcode) == 8);
    assert!(core::mem::offset_of!(RingSubmission, w0) == 16);
    assert!(core::mem::offset_of!(RingSubmission, data_len) == 48);
    assert!(core::mem::offset_of!(RingCompletion, reply_label) == 8);
    assert!(core::mem::offset_of!(RingCompletion, w0) == 16);
    assert!(core::mem::offset_of!(RingCompletion, data_len) == 48);
    assert!(RING_SLOTS * core::mem::size_of::<RingSubmission>() == RING_PAGE_BYTES);
    assert!(RING_SLOTS * core::mem::size_of::<RingCompletion>() == RING_PAGE_BYTES);
};

#[inline]
pub const fn pack_mount_info(backend_kind: u32, flags: u32, block_size: u32) -> u64 {
    ((backend_kind & 0xFF) as u64)
        | (((flags & 0xFF) as u64) << 8)
        | ((block_size as u64) << 32)
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct VolumeStatRecord {
    pub backend_kind: u32,
    pub flags: u32,
    pub block_size: u32,
    pub dirty_flag: u32,
    pub total_blocks: u64,
    pub free_blocks: u64,
    pub releasing_blocks: u64,
    pub total_inodes: u64,
    pub free_inodes: u64,
    pub reserved: u64,
}

impl VolumeStatRecord {
    pub fn encode(&self, out: &mut [u8]) -> Result<(), ()> {
        if out.len() < VOLUME_STAT_RECORD_BYTES {
            return Err(());
        }
        out[0..4].copy_from_slice(&self.backend_kind.to_le_bytes());
        out[4..8].copy_from_slice(&self.flags.to_le_bytes());
        out[8..12].copy_from_slice(&self.block_size.to_le_bytes());
        out[12..16].copy_from_slice(&self.dirty_flag.to_le_bytes());
        out[16..24].copy_from_slice(&self.total_blocks.to_le_bytes());
        out[24..32].copy_from_slice(&self.free_blocks.to_le_bytes());
        out[32..40].copy_from_slice(&self.releasing_blocks.to_le_bytes());
        out[40..48].copy_from_slice(&self.total_inodes.to_le_bytes());
        out[48..56].copy_from_slice(&self.free_inodes.to_le_bytes());
        out[56..64].copy_from_slice(&self.reserved.to_le_bytes());
        Ok(())
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, ()> {
        if bytes.len() < VOLUME_STAT_RECORD_BYTES {
            return Err(());
        }
        Ok(Self {
            backend_kind: u32::from_le_bytes(bytes[0..4].try_into().unwrap()),
            flags: u32::from_le_bytes(bytes[4..8].try_into().unwrap()),
            block_size: u32::from_le_bytes(bytes[8..12].try_into().unwrap()),
            dirty_flag: u32::from_le_bytes(bytes[12..16].try_into().unwrap()),
            total_blocks: u64::from_le_bytes(bytes[16..24].try_into().unwrap()),
            free_blocks: u64::from_le_bytes(bytes[24..32].try_into().unwrap()),
            releasing_blocks: u64::from_le_bytes(bytes[32..40].try_into().unwrap()),
            total_inodes: u64::from_le_bytes(bytes[40..48].try_into().unwrap()),
            free_inodes: u64::from_le_bytes(bytes[48..56].try_into().unwrap()),
            reserved: u64::from_le_bytes(bytes[56..64].try_into().unwrap()),
        })
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ObjectAttrRecord {
    pub object_id: u64,
    pub size_bytes: u64,
    pub modified_sec: u64,
    pub changed_sec: u64,
    pub accessed_sec: u64,
    pub generation: u32,
    pub mode: u32,
    pub nlink: u32,
    pub uid: u32,
    pub gid: u32,
    pub object_flags: u32,
    pub kind: u32,
    pub reserved: u32,
}

impl ObjectAttrRecord {
    pub fn encode(&self, out: &mut [u8]) -> Result<(), ()> {
        if out.len() < OBJECT_ATTR_RECORD_BYTES {
            return Err(());
        }
        out[0..8].copy_from_slice(&self.object_id.to_le_bytes());
        out[8..16].copy_from_slice(&self.size_bytes.to_le_bytes());
        out[16..24].copy_from_slice(&self.modified_sec.to_le_bytes());
        out[24..32].copy_from_slice(&self.changed_sec.to_le_bytes());
        out[32..40].copy_from_slice(&self.accessed_sec.to_le_bytes());
        out[40..44].copy_from_slice(&self.generation.to_le_bytes());
        out[44..48].copy_from_slice(&self.mode.to_le_bytes());
        out[48..52].copy_from_slice(&self.nlink.to_le_bytes());
        out[52..56].copy_from_slice(&self.uid.to_le_bytes());
        out[56..60].copy_from_slice(&self.gid.to_le_bytes());
        out[60..64].copy_from_slice(&self.object_flags.to_le_bytes());
        out[64..68].copy_from_slice(&self.kind.to_le_bytes());
        out[68..72].copy_from_slice(&self.reserved.to_le_bytes());
        Ok(())
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, ()> {
        if bytes.len() < OBJECT_ATTR_RECORD_BYTES {
            return Err(());
        }
        Ok(Self {
            object_id: u64::from_le_bytes(bytes[0..8].try_into().unwrap()),
            size_bytes: u64::from_le_bytes(bytes[8..16].try_into().unwrap()),
            modified_sec: u64::from_le_bytes(bytes[16..24].try_into().unwrap()),
            changed_sec: u64::from_le_bytes(bytes[24..32].try_into().unwrap()),
            accessed_sec: u64::from_le_bytes(bytes[32..40].try_into().unwrap()),
            generation: u32::from_le_bytes(bytes[40..44].try_into().unwrap()),
            mode: u32::from_le_bytes(bytes[44..48].try_into().unwrap()),
            nlink: u32::from_le_bytes(bytes[48..52].try_into().unwrap()),
            uid: u32::from_le_bytes(bytes[52..56].try_into().unwrap()),
            gid: u32::from_le_bytes(bytes[56..60].try_into().unwrap()),
            object_flags: u32::from_le_bytes(bytes[60..64].try_into().unwrap()),
            kind: u32::from_le_bytes(bytes[64..68].try_into().unwrap()),
            reserved: u32::from_le_bytes(bytes[68..72].try_into().unwrap()),
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct BackendDirEntry {
    pub object_id: u64,
    pub next_cursor: u64,
    pub size_bytes: u64,
    pub modified_sec: u64,
    pub changed_sec: u64,
    pub accessed_sec: u64,
    pub mode: u32,
    pub nlink: u32,
    pub uid: u32,
    pub gid: u32,
    pub kind: u8,
    pub has_stat: u8,
    pub name_len: u16,
    pub name: [u8; MAX_DIR_NAME_BYTES],
}

impl Default for BackendDirEntry {
    fn default() -> Self {
        Self {
            object_id: 0,
            next_cursor: 0,
            size_bytes: 0,
            modified_sec: 0,
            changed_sec: 0,
            accessed_sec: 0,
            mode: 0,
            nlink: 0,
            uid: 0,
            gid: 0,
            kind: 0,
            has_stat: 0,
            name_len: 0,
            name: [0; MAX_DIR_NAME_BYTES],
        }
    }
}

impl BackendDirEntry {
    pub fn set_name(&mut self, bytes: &[u8]) -> Result<(), ()> {
        if bytes.is_empty() || bytes.len() > MAX_DIR_NAME_BYTES {
            return Err(());
        }
        self.name_len = bytes.len() as u16;
        self.name.fill(0);
        self.name[..bytes.len()].copy_from_slice(bytes);
        Ok(())
    }

    pub fn encode(&self, out: &mut [u8]) -> Result<(), ()> {
        if out.len() < BACKEND_DIR_ENTRY_BYTES || usize::from(self.name_len) > MAX_DIR_NAME_BYTES {
            return Err(());
        }
        out[0..8].copy_from_slice(&self.object_id.to_le_bytes());
        out[8..16].copy_from_slice(&self.next_cursor.to_le_bytes());
        out[16..24].copy_from_slice(&self.size_bytes.to_le_bytes());
        out[24..32].copy_from_slice(&self.modified_sec.to_le_bytes());
        out[32..40].copy_from_slice(&self.changed_sec.to_le_bytes());
        out[40..48].copy_from_slice(&self.accessed_sec.to_le_bytes());
        out[48..52].copy_from_slice(&self.mode.to_le_bytes());
        out[52..56].copy_from_slice(&self.nlink.to_le_bytes());
        out[56..60].copy_from_slice(&self.uid.to_le_bytes());
        out[60..64].copy_from_slice(&self.gid.to_le_bytes());
        out[64] = self.kind;
        out[65] = self.has_stat;
        out[66..68].copy_from_slice(&self.name_len.to_le_bytes());
        out[68..323].copy_from_slice(&self.name);
        out[323..336].fill(0);
        Ok(())
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, ()> {
        if bytes.len() < BACKEND_DIR_ENTRY_BYTES {
            return Err(());
        }
        let name_len = u16::from_le_bytes(bytes[66..68].try_into().unwrap());
        if usize::from(name_len) > MAX_DIR_NAME_BYTES {
            return Err(());
        }
        let mut name = [0u8; MAX_DIR_NAME_BYTES];
        name.copy_from_slice(&bytes[68..323]);
        Ok(Self {
            object_id: u64::from_le_bytes(bytes[0..8].try_into().unwrap()),
            next_cursor: u64::from_le_bytes(bytes[8..16].try_into().unwrap()),
            size_bytes: u64::from_le_bytes(bytes[16..24].try_into().unwrap()),
            modified_sec: u64::from_le_bytes(bytes[24..32].try_into().unwrap()),
            changed_sec: u64::from_le_bytes(bytes[32..40].try_into().unwrap()),
            accessed_sec: u64::from_le_bytes(bytes[40..48].try_into().unwrap()),
            mode: u32::from_le_bytes(bytes[48..52].try_into().unwrap()),
            nlink: u32::from_le_bytes(bytes[52..56].try_into().unwrap()),
            uid: u32::from_le_bytes(bytes[56..60].try_into().unwrap()),
            gid: u32::from_le_bytes(bytes[60..64].try_into().unwrap()),
            kind: bytes[64],
            has_stat: bytes[65],
            name_len,
            name,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mount_info_packing_matches_spec() {
        let packed = pack_mount_info(BACKEND_BCACHEFS, FLAG_JOURNALED | FLAG_DURABLE_FLUSH, 4096);
        assert_eq!(packed & 0xFF, 4);
        assert_eq!((packed >> 8) & 0xFF, 6);
        assert_eq!(packed >> 32, 4096);
    }

    #[test]
    fn volume_stat_round_trip() {
        let stat = VolumeStatRecord {
            backend_kind: BACKEND_BCACHEFS,
            flags: FLAG_JOURNALED | FLAG_DURABLE_FLUSH,
            block_size: 4096,
            dirty_flag: 0,
            total_blocks: 32768,
            free_blocks: 30000,
            releasing_blocks: 12,
            total_inodes: 1000,
            free_inodes: 990,
            reserved: 0,
        };
        let mut buf = [0u8; VOLUME_STAT_RECORD_BYTES];
        stat.encode(&mut buf).unwrap();
        assert_eq!(VolumeStatRecord::decode(&buf).unwrap(), stat);
        assert_eq!(u32::from_le_bytes(buf[0..4].try_into().unwrap()), BACKEND_BCACHEFS);
        assert_eq!(u64::from_le_bytes(buf[16..24].try_into().unwrap()), 32768);
        assert_eq!(u64::from_le_bytes(buf[56..64].try_into().unwrap()), 0);
    }

    #[test]
    fn object_attr_round_trip() {
        let attr = ObjectAttrRecord {
            object_id: 4096,
            size_bytes: 12345,
            modified_sec: 1_700_000_000,
            changed_sec: 1_700_000_001,
            accessed_sec: 1_700_000_002,
            generation: 7,
            mode: 0o100644,
            nlink: 1,
            uid: 0,
            gid: 0,
            object_flags: 0,
            kind: OBJECT_KIND_REGULAR,
            reserved: 0,
        };
        let mut buf = [0u8; OBJECT_ATTR_RECORD_BYTES];
        attr.encode(&mut buf).unwrap();
        assert_eq!(ObjectAttrRecord::decode(&buf).unwrap(), attr);
        assert_eq!(u64::from_le_bytes(buf[0..8].try_into().unwrap()), 4096);
        assert_eq!(u32::from_le_bytes(buf[64..68].try_into().unwrap()), OBJECT_KIND_REGULAR);
    }

    #[test]
    fn dir_entry_round_trip() {
        let mut entry = BackendDirEntry {
            object_id: 4097,
            next_cursor: 99,
            size_bytes: 35,
            modified_sec: 100,
            changed_sec: 101,
            accessed_sec: 102,
            mode: 0o100644,
            nlink: 1,
            uid: 0,
            gid: 0,
            kind: OBJECT_KIND_REGULAR as u8,
            has_stat: 1,
            ..Default::default()
        };
        entry.set_name(b"hello.txt").unwrap();
        let mut buf = [0xAAu8; BACKEND_DIR_ENTRY_BYTES];
        entry.encode(&mut buf).unwrap();
        assert_eq!(BackendDirEntry::decode(&buf).unwrap(), entry);
        assert_eq!(u16::from_le_bytes(buf[66..68].try_into().unwrap()), 9);
        assert_eq!(&buf[68..77], b"hello.txt");
        assert_eq!(&buf[323..336], &[0u8; 13]);
    }
}
