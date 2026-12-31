// SPDX-License-Identifier: GPL-2.0-only
//! Isolated CuBit bcachefs volume-backend service (`bcachefs.svc`).
//!
//! Registers role `84` (`bcachefs-backend`) via `procmgr`'s notification
//! capability, then serves `CuBit.Volume_Backend_Protocol` (`0x0501..0x0512`)
//! over `self-recv` for `filesystem.svc` using persistent zero-copy
//! `BlockRingClient` I/O and `bcachefs-kernel` userspace VFS APIs.

mod vfs_ops;

use cubit::startup::Table;
use cubit_block_ring::VfsBackendServer;

include!(concat!(env!("CUBIT_BINDINGS_DIR"), "/bindings.rs"));

/// Catalog service/notification role for `bcachefs-backend`
/// (`userspace/ccl/catalogs/native-runtime-services.ccl`).
const BCACHEFS_BACKEND_ROLE: u64 = 84;

fn main() {
    let _ = cubit::logstore::ensure_open();
    bcachefs_kernel::os::module::cubit_module_init();

    let table = Table::from_start().expect("bcachefs.svc: startup table missing");
    let self_proc = table
        .self_process()
        .expect("bcachefs.svc: self-process missing");
    let self_recv = table.self_recv().expect("bcachefs.svc: self-recv missing");

    if let Err(err) = table.register_role("registration", BCACHEFS_BACKEND_ROLE) {
        println!("bcachefs.svc: register_role failed: {err:?}");
        cubit::logstore::flush();
        cubit::exit(1);
    }

    println!("bcachefs.svc: registered bcachefs-backend role={BCACHEFS_BACKEND_ROLE}");
    cubit::logstore::flush();

    let mut handler = vfs_ops::BcachefsVfsState::new(self_proc);
    VfsBackendServer::run(self_recv, self_proc, &mut handler);
    cubit::logstore::flush();
}
