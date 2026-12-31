// SPDX-License-Identifier: MIT OR Apache-2.0
//! CuBit `CAP_MEMORY` objects (`Memory_Object_ABI`).

use core::ptr::NonNull;

use crate::{
    CALL_FOREVER, Message, Process, RIGHT_GRANT, RIGHT_READ, RIGHT_WRITE, Syscall,
    close_handle_word, is_handle_word, syscall5,
};

const CREATE_LABEL: u32 = 0x1001;
const DESCRIBE_LABEL: u32 = 0x1002;
const MAP_LABEL: u32 = 0x1003;
const UNMAP_LABEL: u32 = 0x1004;
const REVOKE_LABEL: u32 = 0x1005;
const ADOPT_LABEL: u32 = 0x1006;
const UNADOPT_LABEL: u32 = 0x1007;

const MAP_READ: u64 = 1;
const MAP_READ_WRITE: u64 = 2;

pub const PAGE_BYTES: usize = 4096;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u64)]
pub enum MemoryView {
    Handle = 1,
    Counts = 2,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u64)]
pub enum MemoryOutcome {
    Done = 1,
    Malformed = 2,
    UnknownOperation = 3,
    NotMemory = 4,
    RightsRefused = 5,
    NotAuthorized = 6,
    Quota = 7,
    NoMemory = 8,
    TooMany = 9,
    Ended = 10,
    NotMapped = 11,
    AlreadyMapped = 12,
    NotCreator = 13,
    AlreadyAdopted = 14,
    NotAdopted = 15,
    EpochExhausted = 16,
}

impl MemoryOutcome {
    fn from_word(w: u64) -> Self {
        match w {
            1 => Self::Done,
            2 => Self::Malformed,
            3 => Self::UnknownOperation,
            4 => Self::NotMemory,
            5 => Self::RightsRefused,
            6 => Self::NotAuthorized,
            7 => Self::Quota,
            8 => Self::NoMemory,
            9 => Self::TooMany,
            10 => Self::Ended,
            11 => Self::NotMapped,
            12 => Self::AlreadyMapped,
            13 => Self::NotCreator,
            14 => Self::AlreadyAdopted,
            15 => Self::NotAdopted,
            16 => Self::EpochExhausted,
            _ => Self::UnknownOperation,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct MemoryDescription {
    pub value: u64,
    pub mapping: u64,
    pub flags: u64,
}

impl MemoryDescription {
    /// For `MemoryView::Handle`, the object's page count (low 32 bits of `value`).
    pub const fn pages(&self) -> u64 {
        self.value & 0xFFFF_FFFF
    }

    /// For `MemoryView::Handle`, whether this handle is current (`Describe_Current`).
    pub const fn is_current(&self) -> bool {
        (self.flags & (1 << 5)) != 0
    }
}

/// An owned `CAP_MEMORY` handle. Closed via `CloseHandle` on drop.
pub struct MemoryObject(pub(crate) u64);

impl MemoryObject {
    pub(crate) fn from_word(word: u64) -> Self {
        Self(word)
    }

    pub(crate) fn word(&self) -> u64 {
        self.0
    }

    fn ask(word: u64, label: u32, len: u8, w0: u64, w1: u64, w2: u64) -> Result<Message, MemoryOutcome> {
        let mut msg = Message::new(label, len, [w0, w1, w2, 0]);
        // SAFETY: `msg` lives on the stack for the synchronous syscall.
        let tag = unsafe {
            syscall5(
                Syscall::Call,
                word,
                &raw mut msg as u64,
                0,
                CALL_FOREVER,
                0,
            )
        };
        if tag == 0 || tag == u64::MAX || msg.tag.length != 4 {
            return Err(MemoryOutcome::UnknownOperation);
        }
        let outcome = MemoryOutcome::from_word(msg.words[0]);
        if outcome != MemoryOutcome::Done {
            return Err(outcome);
        }
        Ok(msg)
    }

    /// Create a zeroed memory object of `pages` 4 KiB pages charged to `owner`.
    pub fn create(
        owner: &Process,
        pages: u64,
        writable: bool,
        grant: bool,
    ) -> Result<Self, MemoryOutcome> {
        let rights = RIGHT_READ
            | if writable { RIGHT_WRITE } else { 0 }
            | if grant { RIGHT_GRANT } else { 0 };
        let reply = Self::ask(owner.0, CREATE_LABEL, 3, pages, rights, 0)?;
        let handle = reply.words[1];
        if !is_handle_word(handle) {
            return Err(MemoryOutcome::UnknownOperation);
        }
        Ok(Self(handle))
    }

    /// Describe this memory handle (`Handle` or `Counts` view).
    pub fn describe(&self, view: MemoryView) -> Result<MemoryDescription, MemoryOutcome> {
        let reply = Self::ask(self.0, DESCRIBE_LABEL, 1, view as u64, 0, 0)?;
        Ok(MemoryDescription {
            value: reply.words[1],
            mapping: reply.words[2],
            flags: reply.words[3],
        })
    }

    /// Number of 4 KiB pages in this object if current, else 0.
    pub fn page_count(&self) -> u64 {
        match self.describe(MemoryView::Handle) {
            Ok(d) if d.is_current() => d.pages(),
            _ => 0,
        }
    }

    /// Map this object into the caller's address space.
    pub fn map(&self, writable: bool) -> Result<NonNull<u8>, MemoryOutcome> {
        let mode = if writable { MAP_READ_WRITE } else { MAP_READ };
        let reply = Self::ask(self.0, MAP_LABEL, 2, mode, 0, 0)?;
        NonNull::new(core::ptr::with_exposed_provenance_mut(reply.words[1] as usize))
            .ok_or(MemoryOutcome::NoMemory)
    }

    /// Unmap this handle's mapping.
    pub fn unmap(&self) -> Result<(), MemoryOutcome> {
        Self::ask(self.0, UNMAP_LABEL, 0, 0, 0, 0)?;
        Ok(())
    }

    /// Revoke all copies and swap older-generation mappings to zeroes.
    pub fn revoke(&self) -> Result<(), MemoryOutcome> {
        Self::ask(self.0, REVOKE_LABEL, 0, 0, 0, 0)?;
        Ok(())
    }

    /// Adopt this object's pages into the caller's memory account.
    pub fn adopt(&self) -> Result<(), MemoryOutcome> {
        Self::ask(self.0, ADOPT_LABEL, 0, 0, 0, 0)?;
        Ok(())
    }

    /// Release this handle's adoption charge.
    pub fn unadopt(&self) -> Result<(), MemoryOutcome> {
        Self::ask(self.0, UNADOPT_LABEL, 0, 0, 0, 0)?;
        Ok(())
    }

    /// Close this handle explicitly.
    pub fn close(self) {
        drop(self);
    }
}

impl Drop for MemoryObject {
    fn drop(&mut self) {
        if is_handle_word(self.0) {
            close_handle_word(self.0);
            self.0 = 0;
        }
    }
}

/// Convenience wrapper holding a grantable RW [`MemoryObject`] and its RW mapping.
pub struct MappedMemory {
    mem: MemoryObject,
    base: NonNull<u8>,
    pages: usize,
}

// SAFETY: The mapping is owned exclusively by this wrapper until drop.
unsafe impl Send for MappedMemory {}
unsafe impl Sync for MappedMemory {}

impl MappedMemory {
    pub fn create(owner: &Process, pages: usize, grant: bool) -> Result<Self, MemoryOutcome> {
        if pages == 0 {
            return Err(MemoryOutcome::Malformed);
        }
        let mem = MemoryObject::create(owner, pages as u64, true, grant)?;
        let base = mem.map(true)?;
        Ok(Self { mem, base, pages })
    }

    pub fn memory(&self) -> &MemoryObject {
        &self.mem
    }

    pub fn pages(&self) -> usize {
        self.pages
    }

    pub fn byte_len(&self) -> usize {
        self.pages * PAGE_BYTES
    }

    pub fn as_ptr(&self) -> *const u8 {
        self.base.as_ptr()
    }

    pub fn as_mut_ptr(&mut self) -> *mut u8 {
        self.base.as_ptr()
    }

    pub fn as_slice(&self) -> &[u8] {
        // SAFETY: `base` maps `pages * PAGE_BYTES` readable bytes for `self`'s lifetime.
        unsafe { core::slice::from_raw_parts(self.base.as_ptr(), self.byte_len()) }
    }

    pub fn as_mut_slice(&mut self) -> &mut [u8] {
        // SAFETY: `base` maps `pages * PAGE_BYTES` writable bytes exclusively via `&mut self`.
        unsafe { core::slice::from_raw_parts_mut(self.base.as_ptr(), self.byte_len()) }
    }

    pub fn revoke_peers(&self) -> Result<(), MemoryOutcome> {
        self.mem.revoke()
    }
}

impl Drop for MappedMemory {
    fn drop(&mut self) {
        let _ = self.mem.revoke();
    }
}
