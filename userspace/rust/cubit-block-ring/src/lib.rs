// SPDX-License-Identifier: MIT OR Apache-2.0
//! Pure-Rust zero-copy `BlockRingClient` and `CuBit.Volume_Backend_Protocol`
//! server framework built solely on typed wrappers from `cubit`.

pub mod protocol;
pub mod ring;
pub mod server;

pub use protocol::*;
pub use ring::{
    BlockError, BlockRingClient, DEFAULT_DATA_PAGES, DeviceDescription, FEATURE_FLUSH,
    FEATURE_FUA, FEATURE_READ_ONLY, FEATURE_REMOVABLE, FEATURE_SCATTER_GATHER, FEATURE_VOLATILE,
    FEATURE_VOLATILE_CACHE, MAX_DATA_PAGES, OP_CLOSE_RING, OP_DESCRIBE_DEVICE, OP_OPEN_RING,
    describe_device,
};
pub use server::{
    FlushMode, MountReply, MountRequest, ReadDirReply, RebindRequest, SYSTEM_DOMAIN_ID,
    VfsBackendHandler, VfsBackendServer, WriteReply,
};
