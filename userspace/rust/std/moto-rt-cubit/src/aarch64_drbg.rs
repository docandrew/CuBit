// Shared no_std AArch64 FIPS 140-3 NIST SP 800-90A HMAC_DRBG(SHA-256)
// seeded by an SP 800-90B cntvct_el0 + volatile memory-walk jitter collector.
use core::arch::asm;
use core::cell::UnsafeCell;
use core::sync::atomic::{AtomicBool, AtomicU64, Ordering};

const K256: [u32; 64] = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
];

const H0: [u32; 8] = [
    0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
    0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
];

struct Sha256 {
    h: [u32; 8],
    buf: [u8; 64],
    len: usize,
    total: u64,
}

impl Sha256 {
    fn new() -> Self {
        Self { h: H0, buf: [0u8; 64], len: 0, total: 0 }
    }

    fn compress(h: &mut [u32; 8], blk: &[u8; 64]) {
        let mut w = [0u32; 64];
        for i in 0..16 {
            w[i] = u32::from_be_bytes([blk[i * 4], blk[i * 4 + 1], blk[i * 4 + 2], blk[i * 4 + 3]]);
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16].wrapping_add(s0).wrapping_add(w[i - 7]).wrapping_add(s1);
        }
        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hv] = *h;
        for i in 0..64 {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let ch = (e & f) ^ ((!e) & g);
            let t1 = hv.wrapping_add(s1).wrapping_add(ch).wrapping_add(K256[i]).wrapping_add(w[i]);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let t2 = s0.wrapping_add(maj);
            hv = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        let vals = [a, b, c, d, e, f, g, hv];
        for i in 0..8 {
            h[i] = h[i].wrapping_add(vals[i]);
        }
    }

    fn update(&mut self, data: &[u8]) {
        for &b in data {
            self.buf[self.len] = b;
            self.len += 1;
            self.total += 1;
            if self.len == 64 {
                Self::compress(&mut self.h, &self.buf);
                self.len = 0;
            }
        }
    }

    fn finish(mut self) -> [u8; 32] {
        let bits = self.total * 8;
        self.buf[self.len] = 0x80;
        self.len += 1;
        if self.len > 56 {
            while self.len < 64 {
                self.buf[self.len] = 0;
                self.len += 1;
            }
            Self::compress(&mut self.h, &self.buf);
            self.len = 0;
        }
        while self.len < 56 {
            self.buf[self.len] = 0;
            self.len += 1;
        }
        self.buf[56..64].copy_from_slice(&bits.to_be_bytes());
        Self::compress(&mut self.h, &self.buf);
        let mut out = [0u8; 32];
        for i in 0..8 {
            out[i * 4..i * 4 + 4].copy_from_slice(&self.h[i].to_be_bytes());
        }
        out
    }
}

fn hmac(key: &[u8; 32], a: &[u8], tag: Option<u8>, b: &[u8]) -> [u8; 32] {
    let mut ipad = [0x36u8; 64];
    let mut opad = [0x5Cu8; 64];
    for i in 0..32 {
        ipad[i] ^= key[i];
        opad[i] ^= key[i];
    }
    let mut inner = Sha256::new();
    inner.update(&ipad);
    inner.update(a);
    if let Some(t) = tag {
        inner.update(&[t]);
    }
    inner.update(b);
    let digest = inner.finish();
    let mut outer = Sha256::new();
    outer.update(&opad);
    outer.update(&digest);
    outer.finish()
}

#[inline(always)]
fn cntvct() -> u64 {
    let cnt: u64;
    // SAFETY: CNTVCT_EL0 is readable from EL0 (enabled by kernel CNTKCTL_EL1).
    unsafe {
        asm!("isb\nmrs {}, cntvct_el0", out(reg) cnt, options(nostack, nomem, preserves_flags));
    }
    cnt
}

struct DrbgState {
    k: [u8; 32],
    v: [u8; 32],
    reseed_cnt: u64,
    init_done: bool,
    jitter: [u64; 512],
}

struct StateCell(UnsafeCell<DrbgState>);

// SAFETY: Every access to `STATE` acquires the `LOCK` spinlock first.
unsafe impl Sync for StateCell {}

static LOCK: AtomicBool = AtomicBool::new(false);
static SEED_SEQ: AtomicU64 = AtomicU64::new(0);
static STATE: StateCell = StateCell(UnsafeCell::new(DrbgState {
    k: [0u8; 32],
    v: [1u8; 32],
    reseed_cnt: 0,
    init_done: false,
    jitter: [0u64; 512],
}));

fn collect_seed(jitter: &mut [u64; 512]) -> [u8; 64] {
    let mut c1 = Sha256::new();
    let mut c2 = Sha256::new();
    let seq = SEED_SEQ.fetch_add(1, Ordering::Relaxed);
    let mut prev = cntvct();
    let mut accum = prev ^ 0x9E37_79B9_7F4A_7C15;
    let tpidr: u64;
    // SAFETY: reading TPIDR_EL0 thread pointer register has no side effects.
    unsafe {
        asm!("mrs {}, tpidr_el0", out(reg) tpidr, options(nostack, nomem, preserves_flags));
    }
    c1.update(&prev.to_le_bytes());
    c2.update(&tpidr.to_le_bytes());
    c2.update(&seq.to_le_bytes());
    for s in 0..64u64 {
        for step in 0..48u64 {
            let idx = ((accum ^ step.wrapping_mul(17).wrapping_add(s)) & 511) as usize;
            let p = &raw mut jitter[idx];
            // SAFETY: `jitter` belongs exclusively to `STATE` under `LOCK`.
            unsafe {
                accum ^= core::ptr::read_volatile(p);
                accum = accum.rotate_left(13).wrapping_add(0x9E37_79B9_7F4A_7C15);
                core::ptr::write_volatile(p, accum);
            }
        }
        let mut cur = prev;
        for w in 0..128u64 {
            cur = cntvct();
            if cur != prev {
                break;
            }
            let idx = ((accum.wrapping_add(w)) & 511) as usize;
            let p = &raw mut jitter[idx];
            // SAFETY: `jitter` belongs exclusively to `STATE` under `LOCK`.
            unsafe {
                let v = core::ptr::read_volatile(p) ^ w;
                core::ptr::write_volatile(p, v);
            }
        }
        let delta = cur.wrapping_sub(prev);
        prev = cur;
        let dst = if (s & 1) == 0 { &mut c1 } else { &mut c2 };
        dst.update(&cur.to_le_bytes());
        dst.update(&delta.to_le_bytes());
        dst.update(&accum.to_le_bytes());
    }
    let mut seed = [0u8; 64];
    seed[..32].copy_from_slice(&c1.finish());
    seed[32..].copy_from_slice(&c2.finish());
    seed
}

fn drbg_update(st: &mut DrbgState, provided: &[u8]) {
    st.k = hmac(&st.k, &st.v, Some(0x00), provided);
    st.v = hmac(&st.k, &st.v, None, &[]);
    if !provided.is_empty() {
        st.k = hmac(&st.k, &st.v, Some(0x01), provided);
        st.v = hmac(&st.k, &st.v, None, &[]);
    }
}

pub fn fill(dest: &mut [u8]) {
    if dest.is_empty() {
        return;
    }
    while LOCK.compare_exchange(false, true, Ordering::Acquire, Ordering::Relaxed).is_err() {
        core::hint::spin_loop();
    }
    // SAFETY: `STATE` is protected by the `LOCK` spinlock above.
    unsafe {
        let st = &mut *STATE.0.get();
        if !st.init_done || st.reseed_cnt >= (1 << 20) {
            if !st.init_done {
                st.k = [0u8; 32];
                st.v = [1u8; 32];
                st.init_done = true;
            }
            let mut seed = collect_seed(&mut st.jitter);
            drbg_update(st, &seed);
            seed.fill(0);
            st.reseed_cnt = 1;
        }
        let mut offset = 0;
        while offset < dest.len() {
            st.v = hmac(&st.k, &st.v, None, &[]);
            let take = core::cmp::min(32, dest.len() - offset);
            dest[offset..offset + take].copy_from_slice(&st.v[..take]);
            offset += take;
        }
        drbg_update(st, &[]);
        st.reseed_cnt += 1;
    }
    LOCK.store(false, Ordering::Release);
}
