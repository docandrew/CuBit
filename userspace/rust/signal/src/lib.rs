//! Official Signal Protocol (`signalapp/libsignal` v0.99.4, AGPL-3.0-only)
//! staticlib wrapper for CuBit `signal.app` (`APP-010.15`).
//!
//! Provides:
//! - Real PQXDH (Curve25519 + formally verified ML-KEM-1024 / FIPS 203) session setup
//! - Real Double Ratchet + SPQR end-to-end encryption & decryption
//! - Real 60-digit Signal Safety Number (`Fingerprint::new(2, 5200, ...)`)
//! - Linked-Device provisioning URI (`sgnl://linkdevice?uuid=...&pub_key=...`)
//! - FIPS-approved AES-256-GCM at-rest vault sealing (`signal-crypto`)

#![deny(unsafe_op_in_unsafe_fn)]

use core::ffi::c_void;
use core::future::Future;
use core::pin::pin;
use core::slice;
use core::task::{Context, Poll, Waker};
use std::time::{Duration, SystemTime};

use libsignal_protocol::{
    CiphertextMessage, CiphertextMessageType, DeviceId, Fingerprint, GenericSignedPreKey,
    IdentityKey, IdentityKeyPair, InMemSignalProtocolStore, KeyPair, KyberPreKeyId,
    KyberPreKeyRecord, KyberPreKeyStore, PreKeyBundle, PreKeyId, PreKeyRecord,
    PreKeySignalMessage, PreKeyStore, ProtocolAddress, PublicKey, SignalMessage, SignedPreKeyId,
    SignedPreKeyRecord, SignedPreKeyStore, Timestamp, kem, message_decrypt, message_encrypt,
    process_prekey_bundle,
};
use rand::rngs::OsRng;
use rand::{RngCore, SeedableRng, TryRngCore};
use rand_chacha::ChaCha20Rng;
use signal_crypto::{Aes256GcmDecryption, Aes256GcmEncryption};

pub const STATUS_OK: i32 = 0;
pub const STATUS_INVALID_ARG: i32 = -1;
pub const STATUS_CRYPTO_ERROR: i32 = -2;
pub const STATUS_BUFFER_TOO_SMALL: i32 = -3;
pub const STATUS_AUTH_FAILED: i32 = -4;

pub const MSG_TYPE_SIGNAL: u32 = 2;
pub const MSG_TYPE_PREKEY: u32 = 3;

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

/// Execute an immediately-ready `InMemSignalProtocolStore` future synchronously
/// without pulling in Tokio or any async executor.
fn block_on_ready<F: Future>(fut: F) -> F::Output {
    let waker = Waker::noop();
    let mut cx = Context::from_waker(waker);
    let mut fut = pin!(fut);
    match fut.as_mut().poll(&mut cx) {
        Poll::Ready(val) => val,
        Poll::Pending => panic!("InMemSignalProtocolStore future unexpectedly returned Pending"),
    }
}

fn new_csprng() -> ChaCha20Rng {
    let mut seed = [0u8; 32];
    let mut os = OsRng.unwrap_err();
    os.fill_bytes(&mut seed);
    ChaCha20Rng::from_seed(seed)
}

fn sys_time(ts_secs: u64) -> SystemTime {
    SystemTime::UNIX_EPOCH + Duration::from_secs(ts_secs)
}

fn base64url_encode(input: &[u8]) -> String {
    const TABLE: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";
    let mut out = String::with_capacity((input.len() * 4).div_ceil(3));
    let mut i = 0;
    while i < input.len() {
        let b0 = input[i] as u32;
        let b1 = if i + 1 < input.len() { input[i + 1] as u32 } else { 0 };
        let b2 = if i + 2 < input.len() { input[i + 2] as u32 } else { 0 };
        let triple = (b0 << 16) | (b1 << 8) | b2;
        out.push(TABLE[((triple >> 18) & 0x3F) as usize] as char);
        out.push(TABLE[((triple >> 12) & 0x3F) as usize] as char);
        if i + 1 < input.len() {
            out.push(TABLE[((triple >> 6) & 0x3F) as usize] as char);
        }
        if i + 2 < input.len() {
            out.push(TABLE[(triple & 0x3F) as usize] as char);
        }
        i += 3;
    }
    out
}

struct SignalAccount {
    local_id: String,
    local_addr: ProtocolAddress,
    identity_pair: IdentityKeyPair,
    registration_id: u32,
    device_id: DeviceId,
    pre_key_id: PreKeyId,
    pre_key_pub: PublicKey,
    signed_pre_key_id: SignedPreKeyId,
    signed_pre_key_pub: PublicKey,
    signed_pre_key_sig: Vec<u8>,
    kyber_pre_key_id: KyberPreKeyId,
    kyber_pre_key_pub: kem::PublicKey,
    kyber_pre_key_sig: Vec<u8>,
    next_pre_key_num: u32,
    next_kyber_key_num: u32,
    ts_millis: u64,
    link_uuid: String,
    link_pub_key: [u8; 32],
    store: InMemSignalProtocolStore,
    rng: ChaCha20Rng,
}

fn put_u32_be(out: &mut Vec<u8>, v: u32) {
    out.extend_from_slice(&v.to_be_bytes());
}

fn put_bytes(out: &mut Vec<u8>, b: &[u8]) {
    put_u32_be(out, b.len() as u32);
    out.extend_from_slice(b);
}

fn read_u32_be(data: &[u8], pos: &mut usize) -> Option<u32> {
    if *pos + 4 > data.len() {
        return None;
    }
    let v = u32::from_be_bytes([data[*pos], data[*pos + 1], data[*pos + 2], data[*pos + 3]]);
    *pos += 4;
    Some(v)
}

fn read_bytes<'a>(data: &'a [u8], pos: &mut usize) -> Option<&'a [u8]> {
    let len = read_u32_be(data, pos)? as usize;
    if *pos + len > data.len() {
        return None;
    }
    let slice = &data[*pos..*pos + len];
    *pos += len;
    Some(slice)
}

fn copy_out(src: &[u8], dst: *mut u8, max_len: usize, out_len: *mut usize) -> i32 {
    // SAFETY: callers validate out_len before calling.
    unsafe { *out_len = src.len() };
    if src.len() > max_len {
        return STATUS_BUFFER_TOO_SMALL;
    }
    if !src.is_empty() {
        // SAFETY: dst has room for max_len >= src.len() bytes.
        unsafe { core::ptr::copy_nonoverlapping(src.as_ptr(), dst, src.len()) };
    }
    STATUS_OK
}

// ---------------------------------------------------------------------------
// Public C ABI
// ---------------------------------------------------------------------------

/// Encodes official libsignal version (0.99.4 -> 0x0000_6304: major=0, minor=99, patch=4).
#[unsafe(no_mangle)]
pub extern "C" fn cubit_signal_version() -> u32 {
    (0u32 << 16) | (99u32 << 8) | 4u32
}

/// Create a fresh Signal account with Curve25519 IdentityKeyPair, signed PreKey,
/// one-time PreKey, and formally verified ML-KEM-1024 (FIPS 203) Kyber PreKey.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_account_open(
    local_id_ptr: *const u8,
    local_id_len: usize,
    device_id: u32,
    ts_secs: u64,
) -> *mut c_void {
    if local_id_ptr.is_null() || local_id_len == 0 || local_id_len > 128 {
        return core::ptr::null_mut();
    }
    // SAFETY: local_id_ptr points to local_id_len valid bytes.
    let id_bytes = unsafe { slice::from_raw_parts(local_id_ptr, local_id_len) };
    let Ok(local_id) = core::str::from_utf8(id_bytes) else {
        return core::ptr::null_mut();
    };
    let Ok(dev_id) = DeviceId::new(device_id.clamp(1, 127) as u8) else {
        return core::ptr::null_mut();
    };

    let mut rng = new_csprng();
    let identity_pair = IdentityKeyPair::generate(&mut rng);
    let registration_id = (rng.next_u32() & 0x3FFF).max(1);
    let mut store = match InMemSignalProtocolStore::new(identity_pair, registration_id) {
        Ok(s) => s,
        Err(_) => return core::ptr::null_mut(),
    };

    let ts = Timestamp::from_epoch_millis(ts_secs.saturating_mul(1000));

    // One-time Curve25519 PreKey
    let pre_key_id: PreKeyId = 1u32.into();
    let pre_key_pair = KeyPair::generate(&mut rng);
    let pre_key_pub = pre_key_pair.public_key;
    let pre_key_rec = PreKeyRecord::new(pre_key_id, &pre_key_pair);
    if block_on_ready(store.save_pre_key(pre_key_id, &pre_key_rec)).is_err() {
        return core::ptr::null_mut();
    }

    // Signed Curve25519 PreKey
    let signed_pre_key_id: SignedPreKeyId = 1u32.into();
    let signed_pre_key_pair = KeyPair::generate(&mut rng);
    let signed_pre_key_pub = signed_pre_key_pair.public_key;
    let Ok(signed_pre_key_sig) = identity_pair
        .private_key()
        .calculate_signature(&signed_pre_key_pub.serialize(), &mut rng)
    else {
        return core::ptr::null_mut();
    };
    let signed_pre_key_rec = SignedPreKeyRecord::new(
        signed_pre_key_id,
        ts,
        &signed_pre_key_pair,
        &signed_pre_key_sig,
    );
    if block_on_ready(store.save_signed_pre_key(signed_pre_key_id, &signed_pre_key_rec)).is_err() {
        return core::ptr::null_mut();
    }

    // Signed ML-KEM-1024 (FIPS 203 / Kyber1024) PreKey for PQXDH!
    let kyber_pre_key_id: KyberPreKeyId = 1u32.into();
    let kyber_key_pair = kem::KeyPair::generate(kem::KeyType::Kyber1024, &mut rng);
    let kyber_pre_key_pub = kyber_key_pair.public_key.clone();
    let Ok(kyber_pre_key_sig) = identity_pair
        .private_key()
        .calculate_signature(&kyber_pre_key_pub.serialize(), &mut rng)
    else {
        return core::ptr::null_mut();
    };
    let kyber_rec = KyberPreKeyRecord::new(
        kyber_pre_key_id,
        ts,
        &kyber_key_pair,
        &kyber_pre_key_sig,
    );
    if block_on_ready(store.save_kyber_pre_key(kyber_pre_key_id, &kyber_rec)).is_err() {
        return core::ptr::null_mut();
    }

    // Linked-Device ephemeral X25519 provisioning material
    let link_kp = KeyPair::generate(&mut rng);
    let mut link_pub_key = [0u8; 32];
    link_pub_key.copy_from_slice(link_kp.public_key.public_key_bytes());
    let mut uuid_bytes = [0u8; 16];
    rng.fill_bytes(&mut uuid_bytes);
    let link_uuid = uuid::Builder::from_random_bytes(uuid_bytes).into_uuid().to_string();

    let account = Box::new(SignalAccount {
        local_id: local_id.to_owned(),
        local_addr: ProtocolAddress::new(local_id.to_owned(), dev_id),
        identity_pair,
        registration_id,
        device_id: dev_id,
        pre_key_id,
        pre_key_pub,
        signed_pre_key_id,
        signed_pre_key_pub,
        signed_pre_key_sig: signed_pre_key_sig.to_vec(),
        kyber_pre_key_id,
        kyber_pre_key_pub,
        kyber_pre_key_sig: kyber_pre_key_sig.to_vec(),
        next_pre_key_num: 2,
        next_kyber_key_num: 2,
        ts_millis: ts_secs.saturating_mul(1000),
        link_uuid,
        link_pub_key,
        store,
        rng,
    });
    Box::into_raw(account) as *mut c_void
}

/// Free a SignalAccount created by `cubit_signal_account_open`.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_account_close(ctx: *mut c_void) {
    if !ctx.is_null() {
        // SAFETY: ctx was created by cubit_signal_account_open.
        let _ = unsafe { Box::from_raw(ctx as *mut SignalAccount) };
    }
}

/// Export the 33-byte public IdentityKey for Safety Number verification.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_identity_key(
    ctx: *const c_void,
    out_key: *mut u8,
    max_len: usize,
    out_len: *mut usize,
) -> i32 {
    if ctx.is_null() || out_key.is_null() || out_len.is_null() {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: ctx is a live SignalAccount.
    let acct = unsafe { &*(ctx as *const SignalAccount) };
    let serialized = acct.identity_pair.identity_key().serialize();
    copy_out(&serialized, out_key, max_len, out_len)
}

/// Export a fresh serialized PQXDH PreKeyBundle (fresh single-use Curve25519
/// PreKey + fresh single-use ML-KEM-1024 Kyber PreKey stored in `store` so
/// every peer gets genuine one-time forward-secret PQXDH keys!).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_export_prekey_bundle(
    ctx: *mut c_void,
    out_buf: *mut u8,
    max_len: usize,
    out_len: *mut usize,
) -> i32 {
    if ctx.is_null() || out_buf.is_null() || out_len.is_null() {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: ctx is a live mutable SignalAccount.
    let acct = unsafe { &mut *(ctx as *mut SignalAccount) };

    // Mint a fresh single-use Curve25519 PreKey + single-use ML-KEM-1024 PreKey
    let pk_id: PreKeyId = acct.next_pre_key_num.into();
    acct.next_pre_key_num = acct.next_pre_key_num.wrapping_add(1).max(1);
    let pk_pair = KeyPair::generate(&mut acct.rng);
    let pk_rec = PreKeyRecord::new(pk_id, &pk_pair);
    if block_on_ready(acct.store.save_pre_key(pk_id, &pk_rec)).is_err() {
        return STATUS_CRYPTO_ERROR;
    }

    let kpk_id: KyberPreKeyId = acct.next_kyber_key_num.into();
    acct.next_kyber_key_num = acct.next_kyber_key_num.wrapping_add(1).max(1);
    let kpk_pair = kem::KeyPair::generate(kem::KeyType::Kyber1024, &mut acct.rng);
    let Ok(kpk_sig) = acct
        .identity_pair
        .private_key()
        .calculate_signature(&kpk_pair.public_key.serialize(), &mut acct.rng)
    else {
        return STATUS_CRYPTO_ERROR;
    };
    let kpk_rec = KyberPreKeyRecord::new(
        kpk_id,
        Timestamp::from_epoch_millis(acct.ts_millis),
        &kpk_pair,
        &kpk_sig,
    );
    if block_on_ready(acct.store.save_kyber_pre_key(kpk_id, &kpk_rec)).is_err() {
        return STATUS_CRYPTO_ERROR;
    }

    acct.pre_key_id = pk_id;
    acct.pre_key_pub = pk_pair.public_key;
    acct.kyber_pre_key_id = kpk_id;
    acct.kyber_pre_key_pub = kpk_pair.public_key;
    acct.kyber_pre_key_sig = kpk_sig.to_vec();

    let mut buf = Vec::with_capacity(2048);
    buf.extend_from_slice(b"SPQB");
    put_u32_be(&mut buf, acct.registration_id);
    put_u32_be(&mut buf, u8::from(acct.device_id) as u32);
    put_u32_be(&mut buf, u32::from(acct.pre_key_id));
    put_bytes(&mut buf, &acct.pre_key_pub.serialize());
    put_u32_be(&mut buf, u32::from(acct.signed_pre_key_id));
    put_bytes(&mut buf, &acct.signed_pre_key_pub.serialize());
    put_bytes(&mut buf, &acct.signed_pre_key_sig);
    put_u32_be(&mut buf, u32::from(acct.kyber_pre_key_id));
    put_bytes(&mut buf, &acct.kyber_pre_key_pub.serialize());
    put_bytes(&mut buf, &acct.kyber_pre_key_sig);
    put_bytes(&mut buf, &acct.identity_pair.identity_key().serialize());
    copy_out(&buf, out_buf, max_len, out_len)
}

/// Establish a real PQXDH (Curve25519 + ML-KEM-1024) session with `peer_id`
/// using their serialized PreKeyBundle.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_establish_pqxdh(
    ctx: *mut c_void,
    peer_id_ptr: *const u8,
    peer_id_len: usize,
    peer_device_id: u32,
    bundle_ptr: *const u8,
    bundle_len: usize,
    ts_secs: u64,
) -> i32 {
    if ctx.is_null()
        || peer_id_ptr.is_null()
        || peer_id_len == 0
        || bundle_ptr.is_null()
        || bundle_len < 32
    {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: pointers are caller-owned and non-null.
    let acct = unsafe { &mut *(ctx as *mut SignalAccount) };
    let Ok(peer_id) = core::str::from_utf8(unsafe { slice::from_raw_parts(peer_id_ptr, peer_id_len) }) else {
        return STATUS_INVALID_ARG;
    };
    let Ok(peer_dev) = DeviceId::new(peer_device_id.clamp(1, 127) as u8) else {
        return STATUS_INVALID_ARG;
    };
    let raw = unsafe { slice::from_raw_parts(bundle_ptr, bundle_len) };
    if &raw[0..4] != b"SPQB" {
        return STATUS_INVALID_ARG;
    }
    let mut pos = 4usize;
    let Some(reg_id) = read_u32_be(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(dev_u32) = read_u32_be(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Ok(bundle_dev) = DeviceId::new(dev_u32.clamp(1, 127) as u8) else { return STATUS_INVALID_ARG };
    let Some(pk_id) = read_u32_be(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(pk_bytes) = read_bytes(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(spk_id) = read_u32_be(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(spk_bytes) = read_bytes(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(spk_sig) = read_bytes(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(kpk_id) = read_u32_be(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(kpk_bytes) = read_bytes(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(kpk_sig) = read_bytes(raw, &mut pos) else { return STATUS_INVALID_ARG };
    let Some(ik_bytes) = read_bytes(raw, &mut pos) else { return STATUS_INVALID_ARG };

    let Ok(pk_pub) = PublicKey::deserialize(pk_bytes) else { return STATUS_CRYPTO_ERROR };
    let Ok(spk_pub) = PublicKey::deserialize(spk_bytes) else { return STATUS_CRYPTO_ERROR };
    let Ok(kpk_pub) = kem::PublicKey::deserialize(kpk_bytes) else { return STATUS_CRYPTO_ERROR };
    let Ok(ik_pub) = IdentityKey::decode(ik_bytes) else { return STATUS_CRYPTO_ERROR };

    let Ok(bundle) = PreKeyBundle::new(
        reg_id,
        bundle_dev,
        Some((pk_id.into(), pk_pub)),
        spk_id.into(),
        spk_pub,
        spk_sig.to_vec(),
        kpk_id.into(),
        kpk_pub,
        kpk_sig.to_vec(),
        ik_pub,
    ) else {
        return STATUS_CRYPTO_ERROR;
    };

    let peer_addr = ProtocolAddress::new(peer_id.to_owned(), peer_dev);
    let res = block_on_ready(process_prekey_bundle(
        &peer_addr,
        &acct.local_addr,
        &mut acct.store.session_store,
        &mut acct.store.identity_store,
        &bundle,
        sys_time(ts_secs),
        &mut acct.rng,
    ));
    if res.is_ok() { STATUS_OK } else { STATUS_CRYPTO_ERROR }
}

/// Encrypt a message with the active Signal PQXDH / Double Ratchet session.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_encrypt(
    ctx: *mut c_void,
    peer_id_ptr: *const u8,
    peer_id_len: usize,
    peer_device_id: u32,
    plain_ptr: *const u8,
    plain_len: usize,
    ts_secs: u64,
    out_ct: *mut u8,
    max_ct: usize,
    out_ct_len: *mut usize,
    out_msg_type: *mut u32,
) -> i32 {
    if ctx.is_null()
        || peer_id_ptr.is_null()
        || peer_id_len == 0
        || plain_ptr.is_null()
        || out_ct.is_null()
        || out_ct_len.is_null()
        || out_msg_type.is_null()
    {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: validated pointers.
    let acct = unsafe { &mut *(ctx as *mut SignalAccount) };
    let Ok(peer_id) = core::str::from_utf8(unsafe { slice::from_raw_parts(peer_id_ptr, peer_id_len) }) else {
        return STATUS_INVALID_ARG;
    };
    let Ok(peer_dev) = DeviceId::new(peer_device_id.clamp(1, 127) as u8) else {
        return STATUS_INVALID_ARG;
    };
    let plain = unsafe { slice::from_raw_parts(plain_ptr, plain_len) };
    let peer_addr = ProtocolAddress::new(peer_id.to_owned(), peer_dev);

    let Ok(ct) = block_on_ready(message_encrypt(
        plain,
        &peer_addr,
        &acct.local_addr,
        &mut acct.store.session_store,
        &mut acct.store.identity_store,
        sys_time(ts_secs),
        &mut acct.rng,
    )) else {
        return STATUS_CRYPTO_ERROR;
    };

    let msg_t = match ct.message_type() {
        CiphertextMessageType::PreKey => MSG_TYPE_PREKEY,
        _ => MSG_TYPE_SIGNAL,
    };
    // SAFETY: out_msg_type checked non-null.
    unsafe { *out_msg_type = msg_t };
    copy_out(ct.serialize(), out_ct, max_ct, out_ct_len)
}

/// Decrypt an incoming Signal PreKeySignalMessage (PQXDH) or SignalMessage (Double Ratchet).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_decrypt(
    ctx: *mut c_void,
    peer_id_ptr: *const u8,
    peer_id_len: usize,
    peer_device_id: u32,
    msg_type: u32,
    ct_ptr: *const u8,
    ct_len: usize,
    out_plain: *mut u8,
    max_plain: usize,
    out_plain_len: *mut usize,
) -> i32 {
    if ctx.is_null()
        || peer_id_ptr.is_null()
        || peer_id_len == 0
        || ct_ptr.is_null()
        || ct_len == 0
        || out_plain.is_null()
        || out_plain_len.is_null()
    {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: validated pointers.
    let acct = unsafe { &mut *(ctx as *mut SignalAccount) };
    let Ok(peer_id) = core::str::from_utf8(unsafe { slice::from_raw_parts(peer_id_ptr, peer_id_len) }) else {
        return STATUS_INVALID_ARG;
    };
    let Ok(peer_dev) = DeviceId::new(peer_device_id.clamp(1, 127) as u8) else {
        return STATUS_INVALID_ARG;
    };
    let ct_bytes = unsafe { slice::from_raw_parts(ct_ptr, ct_len) };
    let peer_addr = ProtocolAddress::new(peer_id.to_owned(), peer_dev);

    let msg = if msg_type == MSG_TYPE_PREKEY {
        let Ok(pk) = PreKeySignalMessage::try_from(ct_bytes) else {
            return STATUS_CRYPTO_ERROR;
        };
        CiphertextMessage::PreKeySignalMessage(pk)
    } else {
        let Ok(sm) = SignalMessage::try_from(ct_bytes) else {
            return STATUS_CRYPTO_ERROR;
        };
        CiphertextMessage::SignalMessage(sm)
    };

    let Ok(plain) = block_on_ready(message_decrypt(
        &msg,
        &peer_addr,
        &acct.local_addr,
        &mut acct.store.session_store,
        &mut acct.store.identity_store,
        &mut acct.store.pre_key_store,
        &acct.store.signed_pre_key_store,
        &mut acct.store.kyber_pre_key_store,
        &mut acct.rng,
    )) else {
        return STATUS_AUTH_FAILED;
    };
    copy_out(&plain, out_plain, max_plain, out_plain_len)
}

/// Compute the official 60-digit Signal Safety Number (`Fingerprint::new(2, 5200, ...)`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_safety_number(
    ctx: *const c_void,
    peer_id_ptr: *const u8,
    peer_id_len: usize,
    peer_ik_ptr: *const u8,
    peer_ik_len: usize,
    out_str: *mut u8,
    max_len: usize,
    out_len: *mut usize,
) -> i32 {
    if ctx.is_null()
        || peer_id_ptr.is_null()
        || peer_id_len == 0
        || peer_ik_ptr.is_null()
        || peer_ik_len < 32
        || out_str.is_null()
        || out_len.is_null()
    {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: validated pointers.
    let acct = unsafe { &*(ctx as *const SignalAccount) };
    let peer_id_bytes = unsafe { slice::from_raw_parts(peer_id_ptr, peer_id_len) };
    let peer_ik_bytes = unsafe { slice::from_raw_parts(peer_ik_ptr, peer_ik_len) };
    let Ok(peer_ik) = IdentityKey::decode(peer_ik_bytes) else {
        return STATUS_CRYPTO_ERROR;
    };
    let Ok(fp) = Fingerprint::new(
        2,
        5200,
        acct.local_id.as_bytes(),
        acct.identity_pair.identity_key(),
        peer_id_bytes,
        &peer_ik,
    ) else {
        return STATUS_CRYPTO_ERROR;
    };
    let Ok(digits) = fp.display_string() else {
        return STATUS_CRYPTO_ERROR;
    };
    copy_out(digits.as_bytes(), out_str, max_len, out_len)
}

/// Emit the Linked-Device provisioning URI (`sgnl://linkdevice?uuid=...&pub_key=...`).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_link_uri(
    ctx: *const c_void,
    out_uri: *mut u8,
    max_len: usize,
    out_len: *mut usize,
) -> i32 {
    if ctx.is_null() || out_uri.is_null() || out_len.is_null() {
        return STATUS_INVALID_ARG;
    }
    // SAFETY: ctx is a live SignalAccount.
    let acct = unsafe { &*(ctx as *const SignalAccount) };
    let uri = format!(
        "sgnl://linkdevice?uuid={}&pub_key={}",
        acct.link_uuid,
        base64url_encode(&acct.link_pub_key)
    );
    copy_out(uri.as_bytes(), out_uri, max_len, out_len)
}

/// Seal a local vault payload with FIPS-approved AES-256-GCM (ciphertext || 16-byte tag).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_vault_seal(
    key32: *const u8,
    nonce12: *const u8,
    aad_ptr: *const u8,
    aad_len: usize,
    plain_ptr: *const u8,
    plain_len: usize,
    out_buf: *mut u8,
    max_out: usize,
    out_len: *mut usize,
) -> i32 {
    if key32.is_null() || nonce12.is_null() || out_buf.is_null() || out_len.is_null() {
        return STATUS_INVALID_ARG;
    }
    let total = plain_len + Aes256GcmEncryption::TAG_SIZE;
    // SAFETY: out_len checked non-null.
    unsafe { *out_len = total };
    if total > max_out {
        return STATUS_BUFFER_TOO_SMALL;
    }
    // SAFETY: validated pointers and lengths.
    let key = unsafe { slice::from_raw_parts(key32, 32) };
    let nonce = unsafe { slice::from_raw_parts(nonce12, 12) };
    let aad = if aad_ptr.is_null() || aad_len == 0 {
        &[][..]
    } else {
        unsafe { slice::from_raw_parts(aad_ptr, aad_len) }
    };
    let plain = if plain_ptr.is_null() || plain_len == 0 {
        &[][..]
    } else {
        unsafe { slice::from_raw_parts(plain_ptr, plain_len) }
    };
    let dst = unsafe { slice::from_raw_parts_mut(out_buf, total) };
    dst[..plain_len].copy_from_slice(plain);

    let Ok(mut enc) = Aes256GcmEncryption::new(key, nonce, aad) else {
        return STATUS_CRYPTO_ERROR;
    };
    enc.encrypt(&mut dst[..plain_len]);
    let tag = enc.compute_tag();
    dst[plain_len..total].copy_from_slice(&tag);
    STATUS_OK
}

/// Open and authenticate an AES-256-GCM sealed vault payload (fails closed on tamper).
#[unsafe(no_mangle)]
pub unsafe extern "C" fn cubit_signal_vault_open(
    key32: *const u8,
    nonce12: *const u8,
    aad_ptr: *const u8,
    aad_len: usize,
    ct_tag_ptr: *const u8,
    ct_tag_len: usize,
    out_plain: *mut u8,
    max_out: usize,
    out_len: *mut usize,
) -> i32 {
    if key32.is_null()
        || nonce12.is_null()
        || ct_tag_ptr.is_null()
        || ct_tag_len < Aes256GcmDecryption::TAG_SIZE
        || out_plain.is_null()
        || out_len.is_null()
    {
        return STATUS_INVALID_ARG;
    }
    let plain_len = ct_tag_len - Aes256GcmDecryption::TAG_SIZE;
    // SAFETY: out_len checked non-null.
    unsafe { *out_len = plain_len };
    if plain_len > max_out {
        return STATUS_BUFFER_TOO_SMALL;
    }
    // SAFETY: validated pointers and lengths.
    let key = unsafe { slice::from_raw_parts(key32, 32) };
    let nonce = unsafe { slice::from_raw_parts(nonce12, 12) };
    let aad = if aad_ptr.is_null() || aad_len == 0 {
        &[][..]
    } else {
        unsafe { slice::from_raw_parts(aad_ptr, aad_len) }
    };
    let ct_tag = unsafe { slice::from_raw_parts(ct_tag_ptr, ct_tag_len) };
    let dst = unsafe { slice::from_raw_parts_mut(out_plain, plain_len) };
    dst.copy_from_slice(&ct_tag[..plain_len]);

    let Ok(mut dec) = Aes256GcmDecryption::new(key, nonce, aad) else {
        return STATUS_CRYPTO_ERROR;
    };
    dec.decrypt(dst);
    if dec.verify_tag(&ct_tag[plain_len..]).is_ok() {
        STATUS_OK
    } else {
        // Zero output on authentication failure so tampered bytes never leak.
        dst.fill(0);
        STATUS_AUTH_FAILED
    }
}

// ---------------------------------------------------------------------------
// Unit tests: real PQXDH (ML-KEM-1024) + Double Ratchet + 60-digit Safety Numbers + AES-256-GCM
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pqxdh_double_ratchet_and_safety_numbers_roundtrip() {
        let alice_id = b"+12065550101";
        let bob_id = b"+12065550102";
        let now = 1_797_467_000u64;

        // SAFETY: valid slices for account creation.
        let alice = unsafe { cubit_signal_account_open(alice_id.as_ptr(), alice_id.len(), 1, now) };
        let bob = unsafe { cubit_signal_account_open(bob_id.as_ptr(), bob_id.len(), 1, now) };
        assert!(!alice.is_null() && !bob.is_null());

        // Export Bob's PQXDH (Curve25519 + ML-KEM-1024) PreKeyBundle
        let mut bundle = vec![0u8; 4096];
        let mut bundle_len = 0usize;
        // SAFETY: valid buffers.
        assert_eq!(
            unsafe { cubit_signal_export_prekey_bundle(bob, bundle.as_mut_ptr(), bundle.len(), &mut bundle_len) },
            STATUS_OK
        );
        assert!(bundle_len > 1600, "PQXDH bundle must carry 1568-byte ML-KEM-1024 key");

        // Alice establishes PQXDH session with Bob
        // SAFETY: valid account and bundle.
        assert_eq!(
            unsafe {
                cubit_signal_establish_pqxdh(
                    alice,
                    bob_id.as_ptr(),
                    bob_id.len(),
                    1,
                    bundle.as_ptr(),
                    bundle_len,
                    now,
                )
            },
            STATUS_OK
        );

        // Turn 1: Alice -> Bob (PreKeySignalMessage with ML-KEM-1024 encapsulation)
        let msg1 = b"Hello from CuBit Signal over real libsignal PQXDH (ML-KEM-1024)!";
        let mut ct1 = vec![0u8; 8192];
        let mut ct1_len = 0usize;
        let mut ct1_type = 0u32;
        assert_eq!(
            unsafe {
                cubit_signal_encrypt(
                    alice,
                    bob_id.as_ptr(),
                    bob_id.len(),
                    1,
                    msg1.as_ptr(),
                    msg1.len(),
                    now,
                    ct1.as_mut_ptr(),
                    ct1.len(),
                    &mut ct1_len,
                    &mut ct1_type,
                )
            },
            STATUS_OK
        );
        assert_eq!(ct1_type, MSG_TYPE_PREKEY);

        let mut pt1 = vec![0u8; 1024];
        let mut pt1_len = 0usize;
        assert_eq!(
            unsafe {
                cubit_signal_decrypt(
                    bob,
                    alice_id.as_ptr(),
                    alice_id.len(),
                    1,
                    ct1_type,
                    ct1.as_ptr(),
                    ct1_len,
                    pt1.as_mut_ptr(),
                    pt1.len(),
                    &mut pt1_len,
                )
            },
            STATUS_OK
        );
        assert_eq!(&pt1[..pt1_len], msg1);

        // Turn 2: Bob -> Alice (Double Ratchet SignalMessage)
        let msg2 = b"Ratchet reply verified! Zero Electron, 100% native.";
        let mut ct2 = vec![0u8; 4096];
        let mut ct2_len = 0usize;
        let mut ct2_type = 0u32;
        assert_eq!(
            unsafe {
                cubit_signal_encrypt(
                    bob,
                    alice_id.as_ptr(),
                    alice_id.len(),
                    1,
                    msg2.as_ptr(),
                    msg2.len(),
                    now + 2,
                    ct2.as_mut_ptr(),
                    ct2.len(),
                    &mut ct2_len,
                    &mut ct2_type,
                )
            },
            STATUS_OK
        );
        assert_eq!(ct2_type, MSG_TYPE_SIGNAL);

        let mut pt2 = vec![0u8; 1024];
        let mut pt2_len = 0usize;
        assert_eq!(
            unsafe {
                cubit_signal_decrypt(
                    alice,
                    bob_id.as_ptr(),
                    bob_id.len(),
                    1,
                    ct2_type,
                    ct2.as_ptr(),
                    ct2_len,
                    pt2.as_mut_ptr(),
                    pt2.len(),
                    &mut pt2_len,
                )
            },
            STATUS_OK
        );
        assert_eq!(&pt2[..pt2_len], msg2);

        // Safety Number symmetry: Alice's fingerprint for Bob == Bob's fingerprint for Alice!
        let mut alice_ik = [0u8; 64];
        let mut alice_ik_len = 0usize;
        let mut bob_ik = [0u8; 64];
        let mut bob_ik_len = 0usize;
        assert_eq!(
            unsafe { cubit_signal_identity_key(alice, alice_ik.as_mut_ptr(), alice_ik.len(), &mut alice_ik_len) },
            STATUS_OK
        );
        assert_eq!(
            unsafe { cubit_signal_identity_key(bob, bob_ik.as_mut_ptr(), bob_ik.len(), &mut bob_ik_len) },
            STATUS_OK
        );

        let mut fp_a = [0u8; 96];
        let mut fp_a_len = 0usize;
        let mut fp_b = [0u8; 96];
        let mut fp_b_len = 0usize;
        assert_eq!(
            unsafe {
                cubit_signal_safety_number(
                    alice,
                    bob_id.as_ptr(),
                    bob_id.len(),
                    bob_ik.as_ptr(),
                    bob_ik_len,
                    fp_a.as_mut_ptr(),
                    fp_a.len(),
                    &mut fp_a_len,
                )
            },
            STATUS_OK
        );
        assert_eq!(
            unsafe {
                cubit_signal_safety_number(
                    bob,
                    alice_id.as_ptr(),
                    alice_id.len(),
                    alice_ik.as_ptr(),
                    alice_ik_len,
                    fp_b.as_mut_ptr(),
                    fp_b.len(),
                    &mut fp_b_len,
                )
            },
            STATUS_OK
        );
        assert_eq!(fp_a_len, 60);
        assert_eq!(&fp_a[..fp_a_len], &fp_b[..fp_b_len]);

        // Linked-Device provisioning URI check
        let mut uri = [0u8; 256];
        let mut uri_len = 0usize;
        assert_eq!(
            unsafe { cubit_signal_link_uri(alice, uri.as_mut_ptr(), uri.len(), &mut uri_len) },
            STATUS_OK
        );
        let uri_s = core::str::from_utf8(&uri[..uri_len]).expect("valid utf8 uri");
        assert!(uri_s.starts_with("sgnl://linkdevice?uuid=") && uri_s.contains("&pub_key="));

        // AES-256-GCM vault seal/open + tamper rejection
        let key = [0x42u8; 32];
        let nonce = [0x24u8; 12];
        let aad = b"com.cubit-os.signal.vault.v1";
        let secret = b"Sealed session state + message archive";
        let mut sealed = [0u8; 128];
        let mut sealed_len = 0usize;
        assert_eq!(
            unsafe {
                cubit_signal_vault_seal(
                    key.as_ptr(),
                    nonce.as_ptr(),
                    aad.as_ptr(),
                    aad.len(),
                    secret.as_ptr(),
                    secret.len(),
                    sealed.as_mut_ptr(),
                    sealed.len(),
                    &mut sealed_len,
                )
            },
            STATUS_OK
        );
        let mut opened = [0u8; 128];
        let mut opened_len = 0usize;
        assert_eq!(
            unsafe {
                cubit_signal_vault_open(
                    key.as_ptr(),
                    nonce.as_ptr(),
                    aad.as_ptr(),
                    aad.len(),
                    sealed.as_ptr(),
                    sealed_len,
                    opened.as_mut_ptr(),
                    opened.len(),
                    &mut opened_len,
                )
            },
            STATUS_OK
        );
        assert_eq!(&opened[..opened_len], secret);

        // Flip 1 bit -> must fail closed with STATUS_AUTH_FAILED and zero output!
        sealed[5] ^= 0x01;
        assert_eq!(
            unsafe {
                cubit_signal_vault_open(
                    key.as_ptr(),
                    nonce.as_ptr(),
                    aad.as_ptr(),
                    aad.len(),
                    sealed.as_ptr(),
                    sealed_len,
                    opened.as_mut_ptr(),
                    opened.len(),
                    &mut opened_len,
                )
            },
            STATUS_AUTH_FAILED
        );
        assert!(opened[..secret.len()].iter().all(|&b| b == 0));

        unsafe {
            cubit_signal_account_close(alice);
            cubit_signal_account_close(bob);
        }
    }
}
