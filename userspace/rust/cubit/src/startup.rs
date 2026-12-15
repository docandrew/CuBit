//! A program's startup capabilities by name (CAP-002, docs/capability-handles.md).
//!
//! The launcher appends the startup table (CuBit.Startup_Tables) to the
//! launch block it installs before the program first runs, followed by a
//! trailer (u64 table bytes, u64 "CUBITLB1"; CuBit.Launch_Envelopes). The
//! kernel maps the block read-only at a fixed address and starts the main
//! thread with its length in RDI. `Table::load` copies the table once
//! (single fetch) and validates it; lookups are by binding name and kind.
//! No numbers: the only way to get a handle is a lookup in this table.

use crate::Endpoint;

/// Where the kernel maps a launch block (kernel Process_Launch).
const BLOCK_ADDRESS: usize = 0x0000_5A00_0000_0000;
/// "CUBITLB1" read as a little-endian word.
const ENVELOPE_MAGIC: u64 = 0x3142_4C54_4942_5543;
const TRAILER_BYTES: usize = 16;
/// "CBST" read as a little-endian word.
const TABLE_MAGIC: u32 = 0x5453_4243;
const FORMAT_VERSION: u16 = 1;
const MAXIMUM_ENTRIES: usize = 40;
const HEADER_BYTES: usize = 16;
const NAME_BYTES: usize = 64;
const ENTRY_FIXED_BYTES: usize = 16;
const ENTRY_BYTES: usize = ENTRY_FIXED_BYTES + NAME_BYTES;
/// CuBit.Startup_Tables.Maximum_Table_Bytes.
pub const MAXIMUM_TABLE_BYTES: usize = HEADER_BYTES + MAXIMUM_ENTRIES * ENTRY_BYTES;
/// The most the kernel accepts: a 64 KiB payload, the padded table, the trailer.
const MAXIMUM_BLOCK_BYTES: usize = 64 * 1024 + MAXIMUM_TABLE_BYTES + TRAILER_BYTES;

// Entry field offsets.
const KIND_AT: usize = 0;
const NEED_AT: usize = 1;
const STATE_AT: usize = 2;
const NAME_LENGTH_AT: usize = 3;
const HANDLE_AT: usize = 8;
const NAME_AT: usize = ENTRY_FIXED_BYTES;

/// What a startup capability is (CuBit.Startup_Tables.Capability_Kind codes).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum Kind {
    Endpoint = 1,
    Notification = 2,
    Framebuffer = 3,
    Render = 4,
    Network = 5,
    DeviceMemory = 6,
    IoPorts = 7,
    Interrupt = 8,
    Dma = 9,
    Scheduling = 10,
    Process = 11,
    Resource = 12,
    FirmwareSnapshot = 13,
    AcpiHardware = 14,
    /// A kernel publication page mapped read-only (KERN-002); the handle
    /// word is the page's address.
    Publication = 15,
    /// The platform power object (KERN-004).
    PlatformPower = 16,
    /// The kernel trace object (Trace_ABI).
    Trace = 17,
    /// The test console object (Test_Console_ABI): test builds' logstore.
    TestConsole = 18,
    /// The VM creation authority (VMM-001, CuBit.VM_Create_Authority).
    VmCreate = 19,
    /// The process's own created-endpoint receive right (IPC rev 2, E7).
    EndpointRecv = 20,
    /// A shared memory object (CAP_MEMORY, IPC rev 2 M2).
    Memory = 21,
}

const LAST_KIND: u8 = Kind::Memory as u8;

/// Whether a program's launch needs a startup capability
/// (CuBit.Startup_Tables.Need).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Need {
    Required,
    Optional,
}

/// One capability a program's manifest declares; its generated bindings
/// list them (ccl-manifest --rust-output, CAP-003).
#[derive(Clone, Copy, Debug)]
pub struct Expectation {
    pub name: &'static str,
    pub kind: Kind,
    pub need: Need,
}

/// Why a loaded table falls short of a declaration.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Shortfall {
    NotLoaded,
    Missing,
    WrongKind,
    WrongNeed,
    NotGranted,
}

/// sysexits.h's EX_CONFIG, as CuBit.Startup_Check.Startup_Refused.
pub const STARTUP_REFUSED: u64 = 78;

/// The startup check (CAP-003), run by the shared start code before the
/// language's start (the generated __cubit_startup_check): when the
/// table the start code kept lacks something `expected` declares, or the
/// launch block carried none, stop the process with STARTUP_REFUSED.
/// procmgr's exit line names the refusal; a no_std program has no console
/// of its own to say which entry (ABI-002: the kernel console is gone).
/// `_program` is the identity the generated check passes.
#[cfg(feature = "start-symbols")]
pub fn require(expected: &[Expectation], _program: &str) {
    let refused = match Table::from_start() {
        None => true,
        Some(table) => table.verify(expected).is_err(),
    };
    if refused {
        crate::exit(STARTUP_REFUSED);
    }
}

const NEED_REQUIRED: u8 = 1;
const NEED_OPTIONAL: u8 = 2;
const STATE_GRANTED: u8 = 2;
const STATE_ABSENT: u8 = 3;

/// A validated copy of the startup table.
pub struct Table {
    bytes: [u8; MAXIMUM_TABLE_BYTES],
    count: usize,
}

fn word_at(bytes: &[u8], at: usize) -> u64 {
    let mut value = [0u8; 8];
    value.copy_from_slice(&bytes[at..at + 8]);
    u64::from_le_bytes(value)
}

impl Table {
    /// The table of a launch block of `block_length` bytes mapped at
    /// `block_address`, or None when it has none or it is malformed.
    ///
    /// # Safety
    /// `block_address` must point to at least `block_length` readable bytes
    /// mapped for the life of the process.
    pub unsafe fn load_at(block_address: usize, block_length: u64) -> Option<Table> {
        let length = usize::try_from(block_length).ok()?;
        if block_address == 0 || length < TRAILER_BYTES || length > MAXIMUM_BLOCK_BYTES {
            return None;
        }
        // SAFETY: the caller guarantees `length` readable bytes at `block_address`.
        let block = unsafe {
            core::slice::from_raw_parts(core::ptr::with_exposed_provenance::<u8>(block_address), length)
        };
        Self::from_block(block)
    }

    /// The table of a launch block of `block_length` bytes at the default
    /// boot-module address, or None when it has none or it is malformed.
    ///
    /// # Safety
    /// `block_length` must be the value the kernel passed at entry.
    pub unsafe fn load(block_length: u64) -> Option<Table> {
        // SAFETY: caller's guarantee for the boot-module address.
        unsafe { Self::load_at(BLOCK_ADDRESS, block_length) }
    }

    /// The table, from the address and length the start code kept (feature
    /// `start-symbols`: every program's entry is the shared
    /// userspace/runtime/start/cubit_start.S, which defines
    /// __cubit_launch_block_address and __cubit_launch_block_length).
    /// Resolves any pending bootstrap-meeting handles (IPC rev 2, E9) once
    /// and caches them for later lookups.
    #[cfg(feature = "start-symbols")]
    pub fn from_start() -> Option<Table> {
        unsafe extern "C" {
            static __cubit_launch_block_address: usize;
            static __cubit_launch_block_length: u64;
        }
        // SAFETY: the start code wrote the mapped address and byte length
        // before any Rust code ran; neither is written again.
        let mut table = unsafe {
            Self::load_at(
                core::ptr::read_volatile(&raw const __cubit_launch_block_address),
                core::ptr::read_volatile(&raw const __cubit_launch_block_length),
            )
        }?;
        table.resolve_bootstrap()?;
        Some(table)
    }

    #[cfg(feature = "start-symbols")]
    fn resolve_bootstrap(&mut self) -> Option<()> {
        const PENDING_GEN: u64 = 0xFFFF_FFFE;
        const BOOTSTRAP_LABEL: u32 = 0x1320;
        const SYSCALL_REPLY_RECV: u64 = 3;
        const NO_REPLY: u64 = 0;
        const REPLY_CURRENT: u64 = 1;
        const NOTIFICATION_WOKEN: u64 = u64::MAX - 4;
        const MAX_HANDLES: usize = 64;

        unsafe extern "C" {
            static mut __cubit_bootstrap_resolved_state: u64;
            static mut __cubit_bootstrap_resolved_count: u64;
            static mut __cubit_bootstrap_resolved_words: [u64; MAXIMUM_ENTRIES];
        }

        #[repr(C)]
        struct RawMsg {
            tag: u64,
            authority: u64,
            words: [u64; 4],
        }
        #[repr(C)]
        struct TransferList {
            header: [u64; 7],
            entries: [[u64; 6]; MAX_HANDLES],
            words: [u64; MAX_HANDLES],
        }

        // SAFETY: invokes SYSCALL_REPLY_RECV with valid user pointers.
        #[cfg(target_arch = "x86_64")]
        unsafe fn reply_recv(
            a0: u64, a1: u64, a2: u64, a3: u64, a4: u64, a5: u64, a6: u64,
        ) -> u64 {
            let result: u64;
            unsafe {
                core::arch::asm!(
                    "push r12",
                    "mov r12, {a6}",
                    "syscall",
                    "pop r12",
                    a6 = in(reg) a6,
                    inlateout("rax") SYSCALL_REPLY_RECV => result,
                    in("rdi") a0,
                    in("rsi") a1,
                    in("rdx") a2,
                    in("r10") a3,
                    in("r8") a4,
                    in("r9") a5,
                    lateout("rcx") _,
                    lateout("r11") _,
                );
            }
            result
        }

        #[cfg(target_arch = "aarch64")]
        unsafe fn reply_recv(
            a0: u64, a1: u64, a2: u64, a3: u64, a4: u64, a5: u64, a6: u64,
        ) -> u64 {
            let result: u64;
            unsafe {
                core::arch::asm!(
                    "svc #0",
                    in("x8") SYSCALL_REPLY_RECV,
                    inlateout("x0") a0 => result,
                    inlateout("x1") a1 => _,
                    inlateout("x2") a2 => _,
                    inlateout("x3") a3 => _,
                    inlateout("x4") a4 => _,
                    inlateout("x5") a5 => _,
                    inlateout("x6") a6 => _,
                    lateout("x7") _,
                    options(nostack),
                );
            }
            result
        }

        let mut pending: usize = 0;
        for index in 0..self.count {
            let at = HEADER_BYTES + index * ENTRY_BYTES;
            if self.bytes[at + STATE_AT] == STATE_GRANTED {
                let handle = word_at(&self.bytes, at + HANDLE_AT);
                if (handle >> 32) == PENDING_GEN {
                    let idx = (handle & 0xFFFF_FFFF) as usize;
                    if idx == 0 || idx > MAXIMUM_ENTRIES {
                        return None;
                    }
                    if idx > pending {
                        pending = idx;
                    }
                }
            }
        }
        if pending == 0 {
            return Some(());
        }

        // SAFETY: shared cache lives in .data.cubit_launch; startup is single-threaded.
        let state = unsafe { core::ptr::read_volatile(&raw const __cubit_bootstrap_resolved_state) };
        match state {
            1 => {
                let cached = unsafe {
                    core::ptr::read_volatile(&raw const __cubit_bootstrap_resolved_count)
                } as usize;
                if cached < pending {
                    return None;
                }
            }
            2 => return None,
            _ => {
                let self_recv = self.granted("self-recv", Kind::EndpointRecv)?;
                let mut offset: usize = 0;
                let mut need_ack = false;
                let ack = RawMsg { tag: BOOTSTRAP_LABEL as u64, authority: 0, words: [0; 4] };
                let mut req = RawMsg { tag: 0, authority: 0, words: [0; 4] };
                let mut list = TransferList {
                    header: [0; 7],
                    entries: [[0; 6]; MAX_HANDLES],
                    words: [0; MAX_HANDLES],
                };
                while offset < pending {
                    let batch = (pending - offset).min(MAX_HANDLES);
                    loop {
                        list.header = [0, batch as u64, 0, 0, 0, 0, 0];
                        // SAFETY: stack-local RawMsg and TransferList live for the call.
                        let res = unsafe {
                            reply_recv(
                                if need_ack { REPLY_CURRENT } else { NO_REPLY },
                                if need_ack { &raw const ack as u64 } else { 0 },
                                0,
                                self_recv,
                                &raw mut req as u64,
                                &raw mut list as u64,
                                u64::MAX,
                            )
                        };
                        need_ack = false;
                        if res >= NOTIFICATION_WOKEN {
                            unsafe {
                                core::ptr::write_volatile(&raw mut __cubit_bootstrap_resolved_state, 2);
                            }
                            return None;
                        }
                        let label = (req.tag & 0xFFFF_FFFF) as u32;
                        let length = ((req.tag >> 32) & 0xFF) as u8;
                        let rec = list.header[3];
                        if label == BOOTSTRAP_LABEL && req.authority == 0 {
                            if length != 2
                                || req.words[0] != (offset + 1) as u64
                                || req.words[1] != batch as u64
                                || rec != batch as u64
                            {
                                unsafe {
                                    core::ptr::write_volatile(&raw mut __cubit_bootstrap_resolved_state, 2);
                                }
                                return None;
                            }
                            for k in 0..batch {
                                // SAFETY: written once during single-threaded startup before state=1.
                                unsafe {
                                    (&raw mut __cubit_bootstrap_resolved_words)
                                        .cast::<u64>()
                                        .add(offset + k)
                                        .write_volatile(list.words[k]);
                                }
                            }
                            need_ack = true;
                            break;
                        }
                    }
                    offset += batch;
                }
                // Final ACK so the launcher's Deliver_Bootstrap returns.
                // SAFETY: ack lives for the call.
                unsafe {
                    reply_recv(REPLY_CURRENT, &raw const ack as u64, 0, 0, 0, 0, 0);
                    core::ptr::write_volatile(&raw mut __cubit_bootstrap_resolved_count, pending as u64);
                    core::ptr::write_volatile(&raw mut __cubit_bootstrap_resolved_state, 1);
                }
            }
        }

        for index in 0..self.count {
            let at = HEADER_BYTES + index * ENTRY_BYTES;
            if self.bytes[at + STATE_AT] == STATE_GRANTED {
                let handle = word_at(&self.bytes, at + HANDLE_AT);
                if (handle >> 32) == PENDING_GEN {
                    let idx = (handle & 0xFFFF_FFFF) as usize;
                    // SAFETY: state == 1 ensures resolved_words[0..pending] are initialized.
                    let real = unsafe {
                        (&raw const __cubit_bootstrap_resolved_words)
                            .cast::<u64>()
                            .add(idx - 1)
                            .read_volatile()
                    };
                    self.bytes[at + HANDLE_AT..at + HANDLE_AT + 8]
                        .copy_from_slice(&real.to_le_bytes());
                }
            }
        }
        Some(())
    }

    /// The table a launch block's bytes end with (see `load`).
    pub fn from_block(block: &[u8]) -> Option<Table> {
        let length = block.len();
        if length < TRAILER_BYTES || word_at(block, length - 8) != ENVELOPE_MAGIC {
            return None;
        }
        let table_bytes = usize::try_from(word_at(block, length - TRAILER_BYTES)).ok()?;
        if table_bytes > MAXIMUM_TABLE_BYTES {
            return None;
        }
        let padded = (table_bytes + 7) / 8 * 8;
        if padded > length - TRAILER_BYTES {
            return None;
        }
        let first = length - TRAILER_BYTES - padded;
        let mut table = Table { bytes: [0; MAXIMUM_TABLE_BYTES], count: 0 };
        // One copy: everything below reads the copy only.
        table.bytes[..table_bytes].copy_from_slice(&block[first..first + table_bytes]);
        table.count = table.validate(table_bytes)?;
        Some(table)
    }

    fn validate(&self, length: usize) -> Option<usize> {
        let b = &self.bytes;
        if length < HEADER_BYTES
            || u32::from_le_bytes([b[0], b[1], b[2], b[3]]) != TABLE_MAGIC
            || u16::from_le_bytes([b[4], b[5]]) != FORMAT_VERSION
        {
            return None;
        }
        let count = usize::from(u16::from_le_bytes([b[6], b[7]]));
        if count > MAXIMUM_ENTRIES || length != HEADER_BYTES + count * ENTRY_BYTES {
            return None;
        }
        for index in 0..count {
            let e = &b[HEADER_BYTES + index * ENTRY_BYTES..HEADER_BYTES + (index + 1) * ENTRY_BYTES];
            let name_length = usize::from(e[NAME_LENGTH_AT]);
            let handle = word_at(e, HANDLE_AT);
            let state_ok = match e[STATE_AT] {
                STATE_GRANTED => handle != 0,
                STATE_ABSENT => handle == 0 && e[NEED_AT] == NEED_OPTIONAL,
                _ => false,
            };
            if !(1..=LAST_KIND).contains(&e[KIND_AT])
                || !(NEED_REQUIRED..=NEED_OPTIONAL).contains(&e[NEED_AT])
                || !state_ok
                || !(1..=NAME_BYTES).contains(&name_length)
            {
                return None;
            }
        }
        Some(count)
    }

    /// The handle word of the granted entry `name` of `kind`.
    fn granted(&self, name: &str, kind: Kind) -> Option<u64> {
        for index in 0..self.count {
            let e = &self.bytes[HEADER_BYTES + index * ENTRY_BYTES..HEADER_BYTES + (index + 1) * ENTRY_BYTES];
            let name_length = usize::from(e[NAME_LENGTH_AT]);
            if &e[NAME_AT..NAME_AT + name_length] == name.as_bytes() {
                return if e[KIND_AT] == kind as u8 && e[STATE_AT] == STATE_GRANTED {
                    Some(word_at(e, HANDLE_AT))
                } else {
                    None
                };
            }
        }
        None
    }

    /// The entry named `name`: its kind, need and state codes.
    fn entry(&self, name: &str) -> Option<(u8, u8, u8)> {
        (0..self.count).find_map(|index| {
            let e = &self.bytes[HEADER_BYTES + index * ENTRY_BYTES..HEADER_BYTES + (index + 1) * ENTRY_BYTES];
            let name_length = usize::from(e[NAME_LENGTH_AT]);
            (&e[NAME_AT..NAME_AT + name_length] == name.as_bytes())
                .then(|| (e[KIND_AT], e[NEED_AT], e[STATE_AT]))
        })
    }

    /// Whether this table holds every entry `expected` declares, with its
    /// kind and need, and every required one granted; the first that falls
    /// short otherwise, and why (CuBit.Startup_State.Verify's cases).
    pub fn verify(&self, expected: &[Expectation]) -> Result<(), (usize, Shortfall)> {
        for (index, item) in expected.iter().enumerate() {
            let need = match item.need {
                Need::Required => NEED_REQUIRED,
                Need::Optional => NEED_OPTIONAL,
            };
            match self.entry(item.name) {
                None => return Err((index, Shortfall::Missing)),
                Some((kind, _, _)) if kind != item.kind as u8 => return Err((index, Shortfall::WrongKind)),
                Some((_, table_need, _)) if table_need != need => return Err((index, Shortfall::WrongNeed)),
                Some((_, _, state)) if need == NEED_REQUIRED && state != STATE_GRANTED => {
                    return Err((index, Shortfall::NotGranted));
                }
                Some(_) => {}
            }
        }
        Ok(())
    }

    /// The notification handle word granted as `name` (a registration
    /// role's, for the kernel's REGISTER_DRIVER).
    pub fn notification(&self, name: &str) -> Option<u64> {
        self.granted(name, Kind::Notification)
    }

    /// The process handle word granted as `name` (e.g. `"self-process"`).
    pub fn process(&self, name: &str) -> Option<u64> {
        self.granted(name, Kind::Process)
    }

    /// The endpoint receive right granted as `name` (e.g. `"self-recv"`).
    pub fn endpoint_recv(&self, name: &str) -> Option<u64> {
        self.granted(name, Kind::EndpointRecv)
    }

    /// The endpoint granted as `name` (a service, render or network entry).
    pub fn endpoint(&self, name: &str) -> Option<Endpoint> {
        [Kind::Endpoint, Kind::Render, Kind::Network]
            .into_iter()
            .find_map(|kind| self.granted(name, kind))
            .map(Endpoint)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::vec::Vec;

    fn entry(kind: Kind, need: u8, state: u8, handle: u64, name: &str) -> Vec<u8> {
        let mut e = std::vec![0u8; ENTRY_BYTES];
        e[KIND_AT] = kind as u8;
        e[NEED_AT] = need;
        e[STATE_AT] = state;
        e[NAME_LENGTH_AT] = name.len() as u8;
        e[HANDLE_AT..HANDLE_AT + 8].copy_from_slice(&handle.to_le_bytes());
        e[NAME_AT..NAME_AT + name.len()].copy_from_slice(name.as_bytes());
        e
    }

    fn block(payload: &[u8], entries: &[Vec<u8>]) -> Vec<u8> {
        let mut table = Vec::new();
        table.extend_from_slice(&TABLE_MAGIC.to_le_bytes());
        table.extend_from_slice(&FORMAT_VERSION.to_le_bytes());
        table.extend_from_slice(&(entries.len() as u16).to_le_bytes());
        table.extend_from_slice(&[1, 0, 0, 0, 0, 0, 0, 0]);
        for e in entries {
            table.extend_from_slice(e);
        }
        let mut b = payload.to_vec();
        b.extend_from_slice(&table);
        while (b.len() - payload.len()) % 8 != 0 {
            b.push(0);
        }
        b.extend_from_slice(&(table.len() as u64).to_le_bytes());
        b.extend_from_slice(&ENVELOPE_MAGIC.to_le_bytes());
        b
    }

    const CLOCK: u64 = (1 << 32) | 5;

    #[test]
    fn finds_granted_entries_by_name_and_kind() {
        let b = block(b"args", &[
            entry(Kind::Endpoint, NEED_REQUIRED, STATE_GRANTED, CLOCK, "clock"),
            entry(Kind::Endpoint, NEED_OPTIONAL, STATE_ABSENT, 0, "mixer"),
            entry(Kind::Notification, NEED_REQUIRED, STATE_GRANTED, CLOCK + 1, "registration"),
        ]);
        let t = Table::from_block(&b).unwrap();
        assert_eq!(t.endpoint("clock").map(|e| e.0), Some(CLOCK));
        assert!(t.endpoint("mixer").is_none());
        assert!(t.endpoint("registration").is_none());
        assert!(t.endpoint("clocks").is_none());
    }

    #[test]
    fn rejects_malformed_tables() {
        let good = block(b"", &[entry(Kind::Endpoint, NEED_REQUIRED, STATE_GRANTED, CLOCK, "clock")]);
        assert!(Table::from_block(&good).is_some());
        // No trailer, wrong magic, a granted entry without a handle, an
        // absent required entry, a length that disagrees with the count.
        assert!(Table::from_block(&good[..good.len() - 8]).is_none());
        let mut bad = good.clone();
        bad[0] ^= 1;
        assert!(Table::from_block(&bad).is_none());
        let zero = block(b"", &[entry(Kind::Endpoint, NEED_REQUIRED, STATE_GRANTED, 0, "clock")]);
        assert!(Table::from_block(&zero).is_none());
        let absent = block(b"", &[entry(Kind::Endpoint, NEED_REQUIRED, STATE_ABSENT, 0, "clock")]);
        assert!(Table::from_block(&absent).is_none());
        let mut short = good.clone();
        let n = short.len();
        short[n - 16..n - 8].copy_from_slice(&((HEADER_BYTES + ENTRY_BYTES + 8) as u64).to_le_bytes());
        assert!(Table::from_block(&short).is_none());
    }

    #[test]
    fn verifies_a_declaration() {
        let b = block(b"", &[
            entry(Kind::Endpoint, NEED_REQUIRED, STATE_GRANTED, CLOCK, "clock"),
            entry(Kind::Endpoint, NEED_OPTIONAL, STATE_ABSENT, 0, "mixer"),
        ]);
        let t = Table::from_block(&b).unwrap();
        let clock = Expectation { name: "clock", kind: Kind::Endpoint, need: Need::Required };
        let mixer = Expectation { name: "mixer", kind: Kind::Endpoint, need: Need::Optional };
        assert_eq!(t.verify(&[clock, mixer]), Ok(()));
        assert_eq!(t.verify(&[]), Ok(()));
        let missing = Expectation { name: "config", ..clock };
        assert_eq!(t.verify(&[clock, missing]), Err((1, Shortfall::Missing)));
        let kind = Expectation { kind: Kind::Notification, ..clock };
        assert_eq!(t.verify(&[kind]), Err((0, Shortfall::WrongKind)));
        let need = Expectation { need: Need::Optional, ..clock };
        assert_eq!(t.verify(&[need]), Err((0, Shortfall::WrongNeed)));
    }

    #[test]
    fn accepts_every_startup_kind_and_no_later_one() {
        // CuBit.Startup_Tables.Capability_Kind'Last is Endpoint_Recv (20).
        let ep = block(b"", &[entry(Kind::EndpointRecv, NEED_REQUIRED, STATE_GRANTED, CLOCK, "self-recv")]);
        assert!(Table::from_block(&ep).is_some());
        let mut later = ep.clone();
        later[HEADER_BYTES + KIND_AT] = Kind::EndpointRecv as u8 + 1;
        assert!(Table::from_block(&later).is_none());
    }

    #[test]
    fn a_block_without_a_table_has_none() {
        assert!(Table::from_block(b"only arguments here").is_none());
        assert!(Table::from_block(b"").is_none());
    }
}
