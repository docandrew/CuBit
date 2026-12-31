// SPDX-License-Identifier: MIT OR Apache-2.0
//! Minimal native CuBit boundary. No libc, descriptors, or ambient stdout.
#![no_std]
#![deny(unsafe_op_in_unsafe_fn)]

#[cfg(feature = "alloc")]
extern crate alloc;
#[cfg(test)]
extern crate std;

use core::arch::asm;
use core::sync::atomic::{AtomicU64, Ordering};

pub mod memory;
pub mod notification;
pub mod process_observer;
pub mod startup;

// The shared program entry (CAP-003), for programs without the std runtime
// (whose moto-rt carries it instead): see the `start` feature.
#[cfg(all(feature = "start", target_arch = "x86_64"))]
core::arch::global_asm!(include_str!("../../../runtime/start/cubit_start.S"));
#[cfg(all(feature = "start", target_arch = "aarch64"))]
core::arch::global_asm!(include_str!("../../../runtime/start/cubit_start_aarch64.S"));

pub mod logstore;
pub mod sync;
#[cfg(feature = "alloc")]
pub mod thread;

pub use memory::{MappedMemory, MemoryDescription, MemoryObject, MemoryOutcome, MemoryView};
pub use notification::{
    NotificationOutcome, NotificationWaitable, NotificationWaker, WaitOutcome,
};

#[repr(u64)]
pub(crate) enum Syscall {
    /// Endpoint_ABI.Call_Number (IPC revision 2, contiguous 1..14 ABI).
    Call = 1,
    /// Endpoint_ABI.Send_Number.
    Send = 2,
    /// Endpoint_ABI.Reply_Recv_Number.
    ReplyRecv = 3,
    /// Notification_ABI (Wait on one object, Wake it).
    WaitOne = 4,
    Wake = 5,
    /// CuBit.Handles.Kernel.Close_Handle.
    CloseHandle = 6,
    Exit = 7,
    #[allow(dead_code)]
    ThreadCreate = 9,
    #[allow(dead_code)]
    ThreadExit = 10,
    /// Owned memory (Process.Owned_Memory, ABI-002).
    ReserveOwnedRegion = 11,
    ChangeOwnedRange = 12,
    ReleaseOwnedRegion = 13,
}

/// Capability rights mask bits (`Capability_ABI`).
pub const RIGHT_READ: u64 = 1 << 0;
pub const RIGHT_WRITE: u64 = 1 << 1;
pub const RIGHT_EXECUTE: u64 = 1 << 2;
pub const RIGHT_GRANT: u64 = 1 << 3;
pub const RIGHT_REVOKE: u64 = 1 << 4;

/// Derivation flags (`Capability_ABI`).
const SET_TAG: u64 = 1 << 0;
#[allow(dead_code)]
const NARROW: u64 = 1 << 1;
const COPY_HANDLE: u64 = 1 << 2;

/// Maximum handles transferred in one message (`Capability_ABI.Max_Message_Handles`).
pub const MAX_MESSAGE_HANDLES: usize = 64;

/// Capability kinds reported by `Capability_ABI.Inspect_Label` (`0x1310`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u64)]
pub enum CapabilityKind {
    Endpoint = 1,
    Notification = 2,
    Memory = 3,
    Process = 6,
    Reply = 8,
    NotificationObject = 25,
    EndpointRecv = 26,
}

/// Kernel clock publication page (`Clock_Publication.Milliseconds_Address`).
const CLOCK_MILLISECONDS_ADDRESS: usize = 0x0000_5B00_0000_0000 + 64;

/// Read the kernel-published monotonic millisecond clock without a syscall.
#[inline]
pub fn monotonic_ms() -> u64 {
    // SAFETY: The kernel maps the clock publication page read-only in every process.
    unsafe { (*(CLOCK_MILLISECONDS_ADDRESS as *const AtomicU64)).load(Ordering::Acquire) }
}

/// Sleep until the absolute monotonic microsecond deadline (`Notification_ABI.Timer = 3`).
pub fn wait_timer_until_us(deadline_us: u64) {
    const TIMER_KIND: u64 = 3;
    // SAFETY: Timer wait takes no user pointers.
    unsafe {
        let _ = syscall5(Syscall::WaitOne, TIMER_KIND, 0, 0, deadline_us, 0);
    }
}

/// Sleep for approximately `ms` milliseconds using `Notification_ABI.Timer`.
pub fn sleep_ms(ms: u64) {
    if ms == 0 {
        return;
    }
    let deadline_us = monotonic_ms().saturating_add(ms).saturating_mul(1_000);
    wait_timer_until_us(deadline_us);
}

#[inline]
pub(crate) fn is_handle_word(word: u64) -> bool {
    (word >> 32) != 0 && word != u64::MAX
}

#[inline]
pub(crate) fn close_handle_word(word: u64) -> u64 {
    if !is_handle_word(word) {
        return 0;
    }
    // SAFETY: CloseHandle takes only a handle word.
    unsafe { syscall2(Syscall::CloseHandle, word, 0) }
}

/// Debug text, through the Ada run time the program links (feature
/// `console`): CuBit.Messages.Console_Put, which publishes it in the
/// program's logstore ring once routed. There is no kernel console.
#[cfg(feature = "console")]
pub fn debug_write(text: &str) {
    unsafe extern "C" {
        fn cubit_console_put(text: *const u8, length: u64);
    }
    // SAFETY: the run time copies the borrowed bytes before it returns.
    unsafe { cubit_console_put(text.as_ptr(), text.len() as u64) };
}

/// A call's deadline: none (Endpoint_ABI.Forever; deadlines are absolute
/// microseconds on the user monotonic clock).
const CALL_FOREVER: u64 = u64::MAX;

/// Two-argument raw machine boundary for native operations.
///
/// Safety: the caller must satisfy the selected syscall's pointer/lifetime
/// requirements. Do not mark this asm `nomem`, `readonly`, or `preserves_flags`.
#[cfg(target_arch = "x86_64")]
pub(crate) unsafe fn syscall2(number: Syscall, arg0: u64, arg1: u64) -> u64 {
    let result;
    unsafe {
        asm!("syscall",
            inlateout("rax") number as u64 => result,
            in("rdi") arg0, in("rsi") arg1,
            lateout("rcx") _, lateout("r11") _,
            options(nostack));
    }
    result
}

/// Three-argument raw machine boundary; same contract as `syscall2`.
#[cfg(target_arch = "x86_64")]
pub(crate) unsafe fn syscall3(number: Syscall, arg0: u64, arg1: u64, arg2: u64) -> u64 {
    let result;
    unsafe {
        asm!("syscall",
            inlateout("rax") number as u64 => result,
            in("rdi") arg0, in("rsi") arg1, in("rdx") arg2,
            lateout("rcx") _, lateout("r11") _,
            options(nostack));
    }
    result
}

/// Five-argument raw machine boundary (R10 carries the fourth argument);
/// same contract as `syscall2`.
#[cfg(target_arch = "x86_64")]
pub(crate) unsafe fn syscall5(
    number: Syscall,
    arg0: u64,
    arg1: u64,
    arg2: u64,
    arg3: u64,
    arg4: u64,
) -> u64 {
    let result;
    unsafe {
        asm!("syscall",
            inlateout("rax") number as u64 => result,
            in("rdi") arg0, in("rsi") arg1, in("rdx") arg2, in("r10") arg3,
            in("r8") arg4,
            lateout("rcx") _, lateout("r11") _,
            options(nostack));
    }
    result
}

/// Seven-argument raw machine boundary (`r12` carries the seventh argument).
#[cfg(target_arch = "x86_64")]
pub(crate) unsafe fn syscall7(
    number: Syscall,
    arg0: u64,
    arg1: u64,
    arg2: u64,
    arg3: u64,
    arg4: u64,
    arg5: u64,
    arg6: u64,
) -> u64 {
    let result;
    unsafe {
        asm!(
            "push r12",
            "mov r12, {a6}",
            "syscall",
            "pop r12",
            a6 = in(reg) arg6,
            inlateout("rax") number as u64 => result,
            in("rdi") arg0,
            in("rsi") arg1,
            in("rdx") arg2,
            in("r10") arg3,
            in("r8") arg4,
            in("r9") arg5,
            lateout("rcx") _,
            lateout("r11") _,
        );
    }
    result
}

/// Raw AArch64 `svc #0` machine boundary (`x8` = number, `x0..x6` = args, `x0` = return).
///
/// Safety: same contract as `syscall2`.
#[cfg(target_arch = "aarch64")]
pub(crate) unsafe fn syscall_raw(
    number: Syscall,
    arg0: u64,
    arg1: u64,
    arg2: u64,
    arg3: u64,
    arg4: u64,
    arg5: u64,
    arg6: u64,
) -> u64 {
    let result;
    unsafe {
        asm!("svc #0",
            in("x8") number as u64,
            inlateout("x0") arg0 => result,
            inlateout("x1") arg1 => _,
            inlateout("x2") arg2 => _,
            inlateout("x3") arg3 => _,
            inlateout("x4") arg4 => _,
            inlateout("x5") arg5 => _,
            inlateout("x6") arg6 => _,
            lateout("x7") _,
            options(nostack));
    }
    result
}

/// Two-argument raw machine boundary for native operations.
#[cfg(target_arch = "aarch64")]
pub(crate) unsafe fn syscall2(number: Syscall, arg0: u64, arg1: u64) -> u64 {
    unsafe { syscall_raw(number, arg0, arg1, 0, 0, 0, 0, 0) }
}

/// Three-argument raw machine boundary; same contract as `syscall2`.
#[cfg(target_arch = "aarch64")]
pub(crate) unsafe fn syscall3(number: Syscall, arg0: u64, arg1: u64, arg2: u64) -> u64 {
    unsafe { syscall_raw(number, arg0, arg1, arg2, 0, 0, 0, 0) }
}

/// Five-argument raw machine boundary; same contract as `syscall2`.
#[cfg(target_arch = "aarch64")]
pub(crate) unsafe fn syscall5(
    number: Syscall,
    arg0: u64,
    arg1: u64,
    arg2: u64,
    arg3: u64,
    arg4: u64,
) -> u64 {
    unsafe { syscall_raw(number, arg0, arg1, arg2, arg3, arg4, 0, 0) }
}

/// Seven-argument raw machine boundary; same contract as `syscall2`.
#[cfg(target_arch = "aarch64")]
pub(crate) unsafe fn syscall7(
    number: Syscall,
    arg0: u64,
    arg1: u64,
    arg2: u64,
    arg3: u64,
    arg4: u64,
    arg5: u64,
    arg6: u64,
) -> u64 {
    unsafe { syscall_raw(number, arg0, arg1, arg2, arg3, arg4, arg5, arg6) }
}

/// The tag's flag byte (Capability_ABI): the protocol's own four flags in
/// the low nibble, the IPC layer's in the high nibble. A program sets
/// protocol flags only; the kernel's (transferred, refused, offered) are
/// read-only here, and a send claiming them is refused.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[repr(transparent)]
pub struct TagFlags(u8);

impl TagFlags {
    pub const NONE: Self = Self(0);
    const PROTOCOL_MASK: u8 = 0x0F;
    const ACCEPTS_CAPABILITY: u8 = 0x10;
    const CAPABILITY_TRANSFERRED: u8 = 0x20;
    const CAPABILITY_REFUSED: u8 = 0x40;
    const CAPABILITY_OFFERED: u8 = 0x80;

    /// Protocol flags; `None` when they do not fit in four bits.
    pub const fn with_protocol(protocol: u8) -> Option<Self> {
        if protocol & !Self::PROTOCOL_MASK == 0 { Some(Self(protocol)) } else { None }
    }
    pub const fn protocol(self) -> u8 { self.0 & Self::PROTOCOL_MASK }
    pub const fn accepts_capability(self) -> bool { self.0 & Self::ACCEPTS_CAPABILITY != 0 }
    pub const fn capability_transferred(self) -> bool { self.0 & Self::CAPABILITY_TRANSFERRED != 0 }
    pub const fn capability_refused(self) -> bool { self.0 & Self::CAPABILITY_REFUSED != 0 }
    pub const fn capability_offered(self) -> bool { self.0 & Self::CAPABILITY_OFFERED != 0 }
    pub const fn bits(self) -> u8 { self.0 }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(C)]
pub struct MessageTag {
    pub label: u32,
    pub length: u8,
    pub flags: TagFlags,
    pub reserved: u16,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(C)]
pub struct Message {
    pub tag: MessageTag,
    // Only the kernel's stamp at the receiver is authenticated.
    pub authority_tag: u64,
    pub words: [u64; 4],
    // Kernel-stamped 64-bit Trust Domain identity of the sender (CTX-001).
    pub sender_domain: u64,
}

impl Message {
    pub const fn new(label: u32, length: u8, words: [u64; 4]) -> Self {
        Self {
            tag: MessageTag {
                label,
                length,
                flags: TagFlags::NONE,
                reserved: 0,
            },
            authority_tag: 0,
            words,
            sender_domain: 0,
        }
    }

    pub const fn empty() -> Self {
        Self::new(0, 0, [0; 4])
    }
}

const _: () = {
    assert!(core::mem::size_of::<MessageTag>() == 8);
    assert!(core::mem::size_of::<Message>() == 56);
    assert!(core::mem::align_of::<Message>() == 8);
    assert!(core::mem::offset_of!(Message, authority_tag) == 8);
    assert!(core::mem::offset_of!(Message, words) == 16);
    assert!(core::mem::offset_of!(Message, sender_domain) == 48);
};

/// `Capability_ABI.Transfer_List` layout shared with the kernel.
#[repr(C)]
pub struct TransferList {
    pub header: [u64; 7],
    pub entries: [[u64; 6]; MAX_MESSAGE_HANDLES],
    pub words: [u64; MAX_MESSAGE_HANDLES],
}

impl TransferList {
    pub const SENT_COUNT: usize = 0;
    pub const TAKE_CAPACITY: usize = 1;
    pub const TAKE_ADOPTED_PAGES: usize = 2;
    pub const RECEIVED_COUNT: usize = 3;
    pub const REFUSED_ENTRY: usize = 4;
    pub const REFUSAL_CODE: usize = 5;
    pub const OUTCOME: usize = 6;

    pub const fn new(sent_count: usize, take_capacity: usize) -> Self {
        Self {
            header: [sent_count as u64, take_capacity as u64, 0, 0, 0, 0, 0],
            entries: [[0; 6]; MAX_MESSAGE_HANDLES],
            words: [0; MAX_MESSAGE_HANDLES],
        }
    }
}

const _: () = {
    assert!(core::mem::size_of::<TransferList>() == 3640);
    assert!(core::mem::offset_of!(TransferList, entries) == 56);
    assert!(core::mem::offset_of!(TransferList, words) == 3128);
};

/// A handle derivation or move entry for [`Endpoint::call_with`] / [`EndpointRecv::reply_recv`].
#[derive(Clone, Copy, Debug)]
pub struct SentHandle {
    pub(crate) entry: [u64; 6],
}

impl SentHandle {
    /// Copy a [`MemoryObject`] with the given `RIGHT_*` subset.
    pub fn copy_memory(mem: &MemoryObject, rights: u64) -> Self {
        Self {
            entry: [mem.word(), rights, COPY_HANDLE, 0, 0, 0],
        }
    }

    /// Copy an [`Endpoint`] with the given `RIGHT_*` subset.
    pub fn copy_endpoint(ep: &Endpoint, rights: u64) -> Self {
        Self {
            entry: [ep.0, rights, COPY_HANDLE, 0, 0, 0],
        }
    }

    /// Copy an [`Endpoint`] with a kernel-stamped authority `tag` (`Set_Tag`).
    pub fn copy_endpoint_badged(ep: &Endpoint, rights: u64, tag: u64) -> Self {
        Self {
            entry: [ep.0, rights, COPY_HANDLE | SET_TAG, tag, 0, 0],
        }
    }

    /// Move an [`Endpoint`] handle into the message.
    pub fn move_endpoint(ep: Endpoint) -> Self {
        Self {
            entry: [ep.0, 0, 0, 0, 0, 0],
        }
    }

    /// Copy a [`NotificationWaker`] with the given `RIGHT_*` subset.
    pub fn copy_waker(waker: &NotificationWaker, rights: u64) -> Self {
        Self {
            entry: [waker.word(), rights, COPY_HANDLE, 0, 0, 0],
        }
    }

    /// Move a [`NotificationWaker`] handle into the message (consuming ownership
    /// without closing it on drop, matching `HIPC.Moved(Client_Waker)`).
    pub fn move_waker(waker: NotificationWaker) -> Self {
        let w = core::mem::ManuallyDrop::new(waker);
        Self {
            entry: [w.word(), 0, 0, 0, 0, 0],
        }
    }

    /// Close a moved handle that was never transferred because `call_with`
    /// failed or `ReceivedHandles::sent_taken` was `false`.
    pub fn close_untaken(self) {
        if self.entry[0] != 0 {
            close_handle_word(self.entry[0]);
        }
    }
}

/// Handles received in a [`TransferList`] from `call_with` or `reply_recv`.
/// Any handle not taken before drop is closed via `CloseHandle`.
pub struct ReceivedHandles {
    count: usize,
    words: [u64; MAX_MESSAGE_HANDLES],
    pub refusal_code: u64,
    pub refused_entry: u64,
    pub answered: bool,
    pub sent_taken: bool,
}

impl ReceivedHandles {
    pub fn count(&self) -> usize {
        self.count
    }

    /// Take the received handle at `index` as a [`MemoryObject`].
    pub fn take_memory(&mut self, index: usize) -> Option<MemoryObject> {
        if index >= self.count {
            return None;
        }
        let w = self.words[index];
        if !is_handle_word(w) {
            return None;
        }
        self.words[index] = 0;
        Some(MemoryObject::from_word(w))
    }

    /// Take the received handle at `index` as an [`Endpoint`].
    pub fn take_endpoint(&mut self, index: usize) -> Option<Endpoint> {
        if index >= self.count {
            return None;
        }
        let w = self.words[index];
        if !is_handle_word(w) {
            return None;
        }
        self.words[index] = 0;
        Some(Endpoint(w))
    }

    /// Take the received handle at `index` as a [`NotificationWaker`].
    pub fn take_waker(&mut self, index: usize) -> Option<NotificationWaker> {
        if index >= self.count {
            return None;
        }
        let w = self.words[index];
        if !is_handle_word(w) {
            return None;
        }
        self.words[index] = 0;
        Some(NotificationWaker::from_word(w))
    }

    /// Close all remaining untaken handles immediately.
    pub fn close_remaining(&mut self) {
        for slot in &mut self.words[..self.count] {
            if is_handle_word(*slot) {
                close_handle_word(*slot);
            }
            *slot = 0;
        }
        self.count = 0;
    }
}

impl Drop for ReceivedHandles {
    fn drop(&mut self) {
        self.close_remaining();
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum CallError {
    InvalidMessage,
    Rejected,
    /// The current kernel returns a null tag for missing/stale authority or
    /// unavailable peers. This is not a detailed policy-denial diagnostic.
    Unavailable,
    MalformedReply,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SendOutcome {
    NotDelivered,
    Taken,
    TimedOut,
    Revoked,
}

/// An endpoint handle (CAP-002): a name in this process's capability table,
/// obtained only from the startup table (`startup::Table::endpoint`). Every
/// call is checked by the kernel against the entry the handle names.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Endpoint(pub(crate) u64);

impl Endpoint {
    pub fn call(&self, mut message: Message) -> Result<Message, CallError> {
        if message.tag.length > 4 || message.tag.reserved != 0 {
            return Err(CallError::InvalidMessage);
        }
        // SAFETY: a uniquely borrowed, initialized, correctly aligned 56-byte
        // message lives until the synchronous syscall returns. The kernel
        // copies the request before blocking; it retains no pointer afterward.
        // CALL: the handle, the message, no Transfer_List, the deadline
        // (Endpoint_ABI.Forever).
        let returned_tag = unsafe {
            syscall5(
                Syscall::Call,
                self.0,
                &mut message as *mut Message as u64,
                0,
                CALL_FOREVER,
                0,
            )
        };
        if returned_tag == u64::MAX {
            return Err(CallError::Rejected);
        }
        if returned_tag == 0 {
            return Err(CallError::Unavailable);
        }
        let expected_tag = u64::from(message.tag.label)
            | (u64::from(message.tag.length) << 32)
            | (u64::from(message.tag.flags.bits()) << 40)
            | (u64::from(message.tag.reserved) << 48);
        if expected_tag != returned_tag || message.tag.length > 4 {
            return Err(CallError::MalformedReply);
        }
        Ok(message)
    }

    /// Synchronous Call carrying `handles` and accepting up to `take_capacity`
    /// handles in the reply (`Capability_ABI.Transfer_List`).
    pub fn call_with(
        &self,
        mut message: Message,
        handles: &[SentHandle],
        take_capacity: usize,
    ) -> Result<(Message, ReceivedHandles), CallError> {
        if message.tag.length > 4
            || message.tag.reserved != 0
            || handles.len() > MAX_MESSAGE_HANDLES
            || take_capacity > MAX_MESSAGE_HANDLES
        {
            return Err(CallError::InvalidMessage);
        }
        let mut list = TransferList::new(handles.len(), take_capacity);
        for (i, h) in handles.iter().enumerate() {
            list.entries[i] = h.entry;
        }
        // SAFETY: `message` and `list` live on the stack for the synchronous call.
        let returned_tag = unsafe {
            syscall5(
                Syscall::Call,
                self.0,
                &raw mut message as u64,
                &raw mut list as u64,
                CALL_FOREVER,
                0,
            )
        };
        let answered = list.header[TransferList::OUTCOME] == 1;
        let rec_raw = list.header[TransferList::RECEIVED_COUNT];
        let rec_count = (rec_raw as usize).min(take_capacity).min(MAX_MESSAGE_HANDLES);
        let received = ReceivedHandles {
            count: rec_count,
            words: list.words,
            refusal_code: list.header[TransferList::REFUSAL_CODE],
            refused_entry: list.header[TransferList::REFUSED_ENTRY],
            answered,
            sent_taken: answered && !handles.is_empty() && list.header[TransferList::REFUSAL_CODE] == 0,
        };
        if returned_tag == u64::MAX {
            return Err(CallError::Rejected);
        }
        if returned_tag == 0 {
            return Err(CallError::Unavailable);
        }
        let expected_tag = u64::from(message.tag.label)
            | (u64::from(message.tag.length) << 32)
            | (u64::from(message.tag.flags.bits()) << 40)
            | (u64::from(message.tag.reserved) << 48);
        if expected_tag != returned_tag || message.tag.length > 4 {
            return Err(CallError::MalformedReply);
        }
        Ok((message, received))
    }

    /// One-way send (`Endpoint_ABI.Send_Number`). `deadline_us == 0` is non-blocking (`Now`).
    pub fn send(&self, mut message: Message, deadline_us: u64) -> SendOutcome {
        if message.tag.length > 4 || message.tag.reserved != 0 {
            return SendOutcome::NotDelivered;
        }
        // SAFETY: `message` lives for the syscall.
        let res = unsafe {
            syscall5(
                Syscall::Send,
                self.0,
                &raw mut message as u64,
                0,
                deadline_us,
                0,
            )
        };
        match res {
            1 => SendOutcome::Taken,
            2 => SendOutcome::TimedOut,
            3 => SendOutcome::Revoked,
            _ => SendOutcome::NotDelivered,
        }
    }

    /// Close this endpoint handle (`CloseHandle = 6`).
    pub fn close(self) {
        close_handle_word(self.0);
    }
}

/// Capability inspection record (`Capability_ABI.Inspection`).
#[derive(Clone, Copy, Debug)]
#[repr(C)]
pub struct CapabilityInspection {
    pub kind: u64,
    pub rights_mask: u64,
    pub authority_tag: u64,
    pub object: u64,
    pub parameter: u64,
    pub generation: u64,
}

/// A process capability (`CAP_PROCESS`), e.g. `"self-process"` from the startup table.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Process(pub(crate) u64);

impl Process {
    /// Inspect any capability handle word owned by this process (`Capability_ABI.Inspect_Label`).
    pub fn inspect_word(&self, word: u64) -> Option<CapabilityInspection> {
        const INSPECT_LABEL: u32 = 0x1310;
        let mut info = CapabilityInspection {
            kind: 0,
            rights_mask: 0,
            authority_tag: 0,
            object: 0,
            parameter: 0,
            generation: 0,
        };
        let mut msg = Message::new(
            INSPECT_LABEL,
            2,
            [word, &raw mut info as u64, 0, 0],
        );
        // SAFETY: `msg` and `info` live for the synchronous Call.
        let tag = unsafe {
            syscall5(
                Syscall::Call,
                self.0,
                &raw mut msg as u64,
                0,
                CALL_FOREVER,
                0,
            )
        };
        if tag == 0 || tag == u64::MAX || msg.tag.label != INSPECT_LABEL || msg.words[0] != 0 {
            return None;
        }
        Some(info)
    }

    pub fn inspect_memory(&self, mem: &MemoryObject) -> Option<CapabilityInspection> {
        self.inspect_word(mem.word())
    }

    pub fn inspect_endpoint(&self, ep: &Endpoint) -> Option<CapabilityInspection> {
        self.inspect_word(ep.0)
    }
}

/// Receive right on an endpoint (`Kind::EndpointRecv`, `"self-recv"`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct EndpointRecv(pub(crate) u64);

/// What [`EndpointRecv::reply_recv`] answers before waiting to receive.
#[derive(Clone, Copy, Debug)]
pub enum ReplyTarget<'a> {
    NoReply,
    ReplyCurrent(&'a Message, &'a [SentHandle]),
}

/// Result of [`EndpointRecv::reply_recv`].
pub enum ReceiveResult {
    Received {
        sender: u64,
        message: Message,
        handles: ReceivedHandles,
    },
    NotificationWoken(u64),
    TimedOut,
    EndpointEnded,
    RightMoved,
    Refused,
}

impl EndpointRecv {
    /// Answer `reply` (if any), then receive on this endpoint up to `take_capacity`
    /// handles until `deadline_us` (`u64::MAX` = forever, `0` = now).
    pub fn reply_recv(
        &self,
        reply: ReplyTarget<'_>,
        take_capacity: usize,
        deadline_us: u64,
    ) -> ReceiveResult {
        const NO_REPLY: u64 = 0;
        const REPLY_CURRENT: u64 = 1;
        const NOTHING: u64 = u64::MAX;
        const REFUSED: u64 = u64::MAX - 1;
        const ENDPOINT_ENDED: u64 = u64::MAX - 2;
        const RIGHT_MOVED: u64 = u64::MAX - 3;
        const NOTIFICATION_WOKEN: u64 = u64::MAX - 4;

        let cap = take_capacity.min(MAX_MESSAGE_HANDLES);
        let mut req = Message::empty();
        let mut recv_list = TransferList::new(0, cap);
        let recv_list_ptr = if cap > 0 { &raw mut recv_list as u64 } else { 0 };

        let (target, mut _ans_copy, mut _ans_list) = match reply {
            ReplyTarget::NoReply => (NO_REPLY, Message::empty(), TransferList::new(0, 0)),
            ReplyTarget::ReplyCurrent(ans, sent) => {
                if sent.len() > MAX_MESSAGE_HANDLES {
                    return ReceiveResult::Refused;
                }
                let ans_copy = *ans;
                let mut ans_list = TransferList::new(sent.len(), 0);
                for (i, h) in sent.iter().enumerate() {
                    ans_list.entries[i] = h.entry;
                }
                (REPLY_CURRENT, ans_copy, ans_list)
            }
        };

        let (ans_ptr, ans_list_ptr) = match reply {
            ReplyTarget::NoReply => (0u64, 0u64),
            ReplyTarget::ReplyCurrent(_, sent) => (
                &raw mut _ans_copy as u64,
                if sent.is_empty() { 0 } else { &raw mut _ans_list as u64 },
            ),
        };

        // SAFETY: all buffers live on the stack for the synchronous syscall.
        let res = unsafe {
            syscall7(
                Syscall::ReplyRecv,
                target,
                ans_ptr,
                ans_list_ptr,
                self.0,
                &raw mut req as u64,
                recv_list_ptr,
                deadline_us,
            )
        };

        if res < NOTIFICATION_WOKEN {
            let rec_count = if cap > 0 {
                (recv_list.header[TransferList::RECEIVED_COUNT] as usize)
                    .min(cap)
                    .min(MAX_MESSAGE_HANDLES)
            } else {
                0
            };
            let handles = ReceivedHandles {
                count: rec_count,
                words: recv_list.words,
                refusal_code: recv_list.header[TransferList::REFUSAL_CODE],
                refused_entry: recv_list.header[TransferList::REFUSED_ENTRY],
                answered: true,
                sent_taken: false,
            };
            return ReceiveResult::Received {
                sender: res,
                message: req,
                handles,
            };
        }

        match res {
            NOTIFICATION_WOKEN => ReceiveResult::NotificationWoken(req.words[0]),
            NOTHING => ReceiveResult::TimedOut,
            ENDPOINT_ENDED => ReceiveResult::EndpointEnded,
            RIGHT_MOVED => ReceiveResult::RightMoved,
            REFUSED | _ => ReceiveResult::Refused,
        }
    }

    /// Answer the current caller without receiving the next request.
    pub fn answer_current(&self, answer: &Message, handles: &[SentHandle]) -> bool {
        const REPLY_CURRENT: u64 = 1;
        if handles.len() > MAX_MESSAGE_HANDLES {
            return false;
        }
        let mut ans_copy = *answer;
        let mut ans_list = TransferList::new(handles.len(), 0);
        for (i, h) in handles.iter().enumerate() {
            ans_list.entries[i] = h.entry;
        }
        let list_ptr = if handles.is_empty() { 0 } else { &raw mut ans_list as u64 };
        // SAFETY: buffers live for the synchronous syscall.
        let res = unsafe {
            syscall7(
                Syscall::ReplyRecv,
                REPLY_CURRENT,
                &raw mut ans_copy as u64,
                list_ptr,
                0,
                0,
                0,
                0,
            )
        };
        if handles.is_empty() {
            res == 1
        } else {
            is_handle_word(res)
        }
    }
}

pub fn exit(code: u64) -> ! {
    loop {
        // SAFETY: exit takes a value, not a userspace pointer.
        unsafe {
            syscall2(Syscall::Exit, code, 0);
        }
    }
}

/// Allocate a page-rounded committed owned region (zero-filled, read/write).
/// Failure leaves no reservation or mapping behind.
///
/// # Safety
/// The caller owns the returned byte range (`bytes` rounded up to 4096) and
/// must not alias or use bytes beyond it.
pub unsafe fn grow_heap(bytes: usize) -> Option<core::ptr::NonNull<u8>> {
    const PAGE: u64 = 4096;
    const OP_COMMIT: u64 = 0;
    const REFUSAL_LAST: u64 = 4095;
    if bytes == 0 {
        return None;
    }
    let size = (bytes as u64).checked_add(PAGE - 1)? & !(PAGE - 1);
    let base = unsafe { syscall2(Syscall::ReserveOwnedRegion, size, 0) };
    if base <= REFUSAL_LAST {
        return None;
    }
    if unsafe { syscall3(Syscall::ChangeOwnedRange, base, size, OP_COMMIT) } != 0 {
        unsafe { syscall2(Syscall::ReleaseOwnedRegion, base, size) };
        return None;
    }
    core::ptr::NonNull::new(core::ptr::with_exposed_provenance_mut(base as usize))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn move_waker_and_close_untaken_zero_entry() {
        let waker = NotificationWaker::from_word(0);
        let sent = SentHandle::move_waker(waker);
        assert_eq!(sent.entry, [0, 0, 0, 0, 0, 0]);
        sent.close_untaken();
    }

    #[test]
    fn invalid_messages_never_enter_the_kernel() {
        let endpoint = Endpoint((1 << 32) | 25);
        assert_eq!(
            endpoint.call(Message::new(1, 5, [0; 4])),
            Err(CallError::InvalidMessage)
        );
        let mut message = Message::new(1, 1, [0; 4]);
        message.tag.reserved = 1;
        assert_eq!(endpoint.call(message), Err(CallError::InvalidMessage));
    }
}

#[cfg(test)]
mod tag_flags_tests {
    use super::TagFlags;

    #[test]
    fn protocol_flags_are_four_bits_and_never_ipc() {
        for value in 0u8..=15 {
            let flags = TagFlags::with_protocol(value).expect("four bits fit");
            assert_eq!(flags.protocol(), value);
            assert!(!flags.accepts_capability() && !flags.capability_transferred());
            assert!(!flags.capability_refused() && !flags.capability_offered());
        }
        for value in 16u8..=255 {
            assert!(TagFlags::with_protocol(value).is_none(), "{value} would set an IPC bit");
        }
    }
}
