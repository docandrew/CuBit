------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Linux AArch64 system-call numbers the libc's Ada implements: musl calls
--  __cubit_syscall with these (arch/aarch64/bits/syscall.h.in). Legacy
--  x86-64-only numbers (open, stat, poll, etc.) carry unique negative
--  sentinels so Dispatch compiles unchanged.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces.C;

package CuBit.Linux_System_Calls with Pure, SPARK_Mode is

   use type Interfaces.C.long;
   subtype Number is Interfaces.C.long;

   SYS_read                : constant Number := 63;
   SYS_write               : constant Number := 64;
   SYS_open                : constant Number := -1;
   SYS_close               : constant Number := 57;
   SYS_stat                : constant Number := -2;
   SYS_fstat               : constant Number := 80;
   SYS_lstat               : constant Number := -3;
   SYS_poll                : constant Number := -4;
   SYS_lseek               : constant Number := 62;
   SYS_mmap                : constant Number := 222;
   SYS_mprotect            : constant Number := 226;
   SYS_munmap              : constant Number := 215;
   SYS_brk                 : constant Number := 214;
   SYS_rt_sigaction        : constant Number := 134;
   SYS_rt_sigprocmask      : constant Number := 135;
   SYS_ioctl               : constant Number := 29;
   SYS_pread64             : constant Number := 67;
   SYS_pwrite64            : constant Number := 68;
   SYS_readv               : constant Number := 65;
   SYS_writev              : constant Number := 66;
   SYS_access              : constant Number := -5;
   SYS_pipe                : constant Number := -6;
   SYS_select              : constant Number := -7;
   SYS_sched_yield         : constant Number := 124;
   SYS_mremap              : constant Number := 216;
   SYS_madvise             : constant Number := 233;
   SYS_dup                 : constant Number := 23;
   SYS_dup2                : constant Number := -8;
   SYS_nanosleep           : constant Number := 101;
   SYS_getpid              : constant Number := 172;
   SYS_socket              : constant Number := 198;
   SYS_connect             : constant Number := 203;
   SYS_accept              : constant Number := 202;
   SYS_sendto              : constant Number := 206;
   SYS_recvfrom            : constant Number := 207;
   SYS_sendmsg             : constant Number := 211;
   SYS_recvmsg             : constant Number := 212;
   SYS_shutdown            : constant Number := 210;
   SYS_bind                : constant Number := 200;
   SYS_listen              : constant Number := 201;
   SYS_getsockname         : constant Number := 204;
   SYS_getpeername         : constant Number := 205;
   SYS_socketpair          : constant Number := 199;
   SYS_setsockopt          : constant Number := 208;
   SYS_getsockopt          : constant Number := 209;
   SYS_exit                : constant Number := 93;
   SYS_kill                : constant Number := 129;
   SYS_uname               : constant Number := 160;
   SYS_fcntl               : constant Number := 25;
   SYS_flock               : constant Number := 32;
   SYS_fsync               : constant Number := 82;
   SYS_fdatasync           : constant Number := 83;
   SYS_truncate            : constant Number := 45;
   SYS_ftruncate           : constant Number := 46;
   SYS_getcwd              : constant Number := 17;
   SYS_chdir               : constant Number := 49;
   SYS_fchdir              : constant Number := 50;
   SYS_rename              : constant Number := -9;
   SYS_mkdir               : constant Number := -10;
   SYS_rmdir               : constant Number := -11;
   SYS_unlink              : constant Number := -12;
   SYS_readlink            : constant Number := -13;
   SYS_getuid              : constant Number := 174;
   SYS_getgid              : constant Number := 176;
   SYS_geteuid             : constant Number := 175;
   SYS_getegid             : constant Number := 177;
   SYS_sigaltstack         : constant Number := 132;
   SYS_prctl               : constant Number := 167;
   SYS_gettid              : constant Number := 178;
   SYS_sysinfo             : constant Number := 179;
   SYS_tkill               : constant Number := 130;
   SYS_futex               : constant Number := 98;
   SYS_sched_setaffinity   : constant Number := 122;
   SYS_sched_getaffinity   : constant Number := 123;
   SYS_getdents64          : constant Number := 61;
   SYS_set_tid_address     : constant Number := 96;
   SYS_clock_gettime       : constant Number := 113;
   SYS_clock_getres        : constant Number := 114;
   SYS_clock_nanosleep     : constant Number := 115;
   SYS_exit_group          : constant Number := 94;
   SYS_tgkill              : constant Number := 131;
   SYS_openat              : constant Number := 56;
   SYS_mkdirat             : constant Number := 34;
   SYS_newfstatat          : constant Number := 79;
   SYS_unlinkat            : constant Number := 35;
   SYS_renameat            : constant Number := 38;
   SYS_readlinkat          : constant Number := 78;
   SYS_faccessat           : constant Number := 48;
   SYS_pselect6            : constant Number := 72;
   SYS_ppoll               : constant Number := 73;
   SYS_set_robust_list     : constant Number := 99;
   SYS_accept4             : constant Number := 242;
   SYS_dup3                : constant Number := 24;
   SYS_pipe2               : constant Number := 59;
   SYS_recvmmsg            : constant Number := 243;
   SYS_prlimit64           : constant Number := 261;
   SYS_sendmmsg            : constant Number := 269;
   SYS_renameat2           : constant Number := 276;
   SYS_getrandom           : constant Number := 278;
   SYS_membarrier          : constant Number := 283;
   SYS_pwritev2            : constant Number := 287;
   SYS_faccessat2          : constant Number := 439;

end CuBit.Linux_System_Calls;
