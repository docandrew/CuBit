// SPDX-License-Identifier: MIT OR Apache-2.0
//! CuBit notification objects (`Notification_ABI`).

use crate::{
    CALL_FOREVER, Message, Process, Syscall, close_handle_word, is_handle_word, syscall3,
    syscall5,
};

const NOTIFICATION_KIND: u64 = 1;
const STATUS_FIRST: u64 = 1 << 63;
const BUSY: u64 = STATUS_FIRST + 1;
const ENDED: u64 = STATUS_FIRST + 2;
const REFUSED: u64 = STATUS_FIRST + 3;
const BAD_ARGUMENT: u64 = STATUS_FIRST + 4;
const REVOKED: u64 = STATUS_FIRST + 5;

const CREATE_LABEL: u32 = 0x0F01;
const MINT_WAKE_LABEL: u32 = 0x0F02;
const BIND_LEAF_LABEL: u32 = 0x0F03;
const UNBIND_LEAF_LABEL: u32 = 0x0F04;
const BIND_THREAD_LABEL: u32 = 0x0F05;
const UNBIND_THREAD_LABEL: u32 = 0x0F06;
const REVOKE_LABEL: u32 = 0x0F07;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u64)]
pub enum NotificationOutcome {
    Ok = 0,
    RefusedCall = 1,
    NotAllowed = 2,
    Already = 3,
    BusyObject = 4,
    LimitReached = 5,
    NoMemory = 6,
    EndedObject = 7,
    RevokedObject = 8,
}

impl NotificationOutcome {
    fn from_word(w: u64) -> Self {
        match w {
            0 => Self::Ok,
            2 => Self::NotAllowed,
            3 => Self::Already,
            4 => Self::BusyObject,
            5 => Self::LimitReached,
            6 => Self::NoMemory,
            7 => Self::EndedObject,
            8 => Self::RevokedObject,
            _ => Self::RefusedCall,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum WaitOutcome {
    Bits(u64),
    TimedOut,
    Busy,
    Ended,
    Revoked,
    Refused,
}

/// Owned Wait handle for a kernel notification object.
pub struct NotificationWaitable(pub(crate) u64);

/// Owned Wake handle for a kernel notification object.
pub struct NotificationWaker(pub(crate) u64);

impl NotificationWaitable {
    fn ask(word: u64, label: u32, w0: u64, w1: u64) -> Result<u64, NotificationOutcome> {
        let mut msg = Message::new(label, 4, [w0, w1, 0, 0]);
        // SAFETY: `msg` lives for the synchronous syscall.
        let status = unsafe {
            syscall5(
                Syscall::Call,
                word,
                &raw mut msg as u64,
                0,
                CALL_FOREVER,
                0,
            )
        };
        if status == 0 || status == u64::MAX || msg.tag.length != 4 {
            return Err(NotificationOutcome::RefusedCall);
        }
        let outcome = NotificationOutcome::from_word(msg.words[0]);
        if outcome != NotificationOutcome::Ok {
            return Err(outcome);
        }
        Ok(msg.words[1])
    }

    /// Create a new notification owned by `owner` (`Create_Label = 0x0F01`).
    pub fn create(owner: &Process) -> Result<Self, NotificationOutcome> {
        let word = Self::ask(owner.0, CREATE_LABEL, 0, 0)?;
        if !is_handle_word(word) {
            return Err(NotificationOutcome::RefusedCall);
        }
        Ok(Self(word))
    }

    /// Mint a Wake handle carrying `badge` (`Mint_Wake_Label = 0x0F02`).
    pub fn mint_waker(&self, badge: u64, grant: bool) -> Result<NotificationWaker, NotificationOutcome> {
        let word = Self::ask(self.0, MINT_WAKE_LABEL, badge, u64::from(grant))?;
        if !is_handle_word(word) {
            return Err(NotificationOutcome::RefusedCall);
        }
        Ok(NotificationWaker(word))
    }

    /// Bind this leaf notification to a root waker (`Bind_Leaf_Label = 0x0F03`).
    pub fn bind_leaf(&self, root: &NotificationWaker) -> Result<(), NotificationOutcome> {
        Self::ask(self.0, BIND_LEAF_LABEL, root.0, 0)?;
        Ok(())
    }

    /// Unbind this leaf notification (`Unbind_Leaf_Label = 0x0F04`).
    pub fn unbind_leaf(&self) -> Result<(), NotificationOutcome> {
        Self::ask(self.0, UNBIND_LEAF_LABEL, 0, 0)?;
        Ok(())
    }

    /// Bind this notification to the calling thread (`Bind_Thread_Label = 0x0F05`).
    pub fn bind_thread(&self) -> Result<(), NotificationOutcome> {
        Self::ask(self.0, BIND_THREAD_LABEL, 0, 0)?;
        Ok(())
    }

    /// Unbind this notification from the calling thread (`Unbind_Thread_Label = 0x0F06`).
    pub fn unbind_thread(&self) -> Result<(), NotificationOutcome> {
        Self::ask(self.0, UNBIND_THREAD_LABEL, 0, 0)?;
        Ok(())
    }

    /// Revoke all existing Wake handles and re-stamp this Wait handle.
    pub fn revoke(&mut self) -> Result<(), NotificationOutcome> {
        let word = Self::ask(self.0, REVOKE_LABEL, 0, 0)?;
        if !is_handle_word(word) {
            return Err(NotificationOutcome::RefusedCall);
        }
        self.0 = word;
        Ok(())
    }

    /// Wait on this notification until `deadline_us` (`u64::MAX` = forever, `0` = now).
    pub fn wait(&self, deadline_us: u64) -> WaitOutcome {
        // SAFETY: WaitOne takes handle word and deadline.
        let res = unsafe { syscall5(Syscall::WaitOne, NOTIFICATION_KIND, self.0, 0, deadline_us, 0) };
        if res == 0 {
            WaitOutcome::TimedOut
        } else if res < STATUS_FIRST {
            WaitOutcome::Bits(res)
        } else {
            match res {
                BUSY => WaitOutcome::Busy,
                ENDED => WaitOutcome::Ended,
                REVOKED => WaitOutcome::Revoked,
                REFUSED | BAD_ARGUMENT | _ => WaitOutcome::Refused,
            }
        }
    }
}

impl Drop for NotificationWaitable {
    fn drop(&mut self) {
        if is_handle_word(self.0) {
            close_handle_word(self.0);
            self.0 = 0;
        }
    }
}

impl NotificationWaker {
    pub(crate) fn from_word(word: u64) -> Self {
        Self(word)
    }

    pub(crate) fn word(&self) -> u64 {
        self.0
    }

    /// Signal the target notification (`Wake(Notification = 1, handle, urgent)`).
    pub fn wake(&self, urgent: bool) -> u64 {
        // SAFETY: Wake takes handle word and urgency flag.
        unsafe { syscall3(Syscall::Wake, NOTIFICATION_KIND, self.0, u64::from(urgent)) }
    }
}

impl Drop for NotificationWaker {
    fn drop(&mut self) {
        if is_handle_word(self.0) {
            close_handle_word(self.0);
            self.0 = 0;
        }
    }
}
