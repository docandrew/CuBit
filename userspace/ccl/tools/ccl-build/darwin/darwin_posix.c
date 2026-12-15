/* SPDX-License-Identifier: GPL-3.0-or-later */

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <sys/file.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

int cubit_darwin_link(const char *existing, const char *new_name, int *out_errno) {
    if (link(existing, new_name) == 0) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_link_new(const char *existing, const char *new_name, int *out_placed, int *out_errno) {
    if (link(existing, new_name) == 0) {
        *out_placed = 1;
        return 0;
    }
    if (errno == EEXIST) {
        *out_placed = 0;
        return 0;
    }
    *out_placed = 0;
    *out_errno = errno;
    return -1;
}

int cubit_darwin_symlink(const char *target, const char *new_name, int *out_errno) {
    if (symlink(target, new_name) == 0) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

long cubit_darwin_readlink(const char *name, char *buf, size_t size, int *out_errno) {
    ssize_t n = readlink(name, buf, size);
    if (n < 0) {
        *out_errno = errno;
        return -1;
    }
    return (long)n;
}

int cubit_darwin_chmod(const char *name, unsigned int mode, int *out_errno) {
    if (chmod(name, (mode_t)mode) == 0) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_set_times(const char *name, long seconds, int *out_errno) {
    struct timespec times[2];
    times[0].tv_sec = (time_t)seconds;
    times[0].tv_nsec = 0;
    times[1].tv_sec = (time_t)seconds;
    times[1].tv_nsec = 0;
    if (utimensat(AT_FDCWD, name, times, AT_SYMLINK_NOFOLLOW) == 0) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_rename_new(const char *from, const char *to, int *out_placed, int *out_errno) {
    if (renamex_np(from, to, RENAME_EXCL) == 0) {
        *out_placed = 1;
        return 0;
    }
    if (errno == EEXIST) {
        *out_placed = 0;
        return 0;
    }
    *out_placed = 0;
    *out_errno = errno;
    return -1;
}

int cubit_darwin_rename_replace(const char *from, const char *to, int *out_errno) {
    if (rename(from, to) == 0) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_rename_if_present(const char *from, const char *to, int *out_moved, int *out_errno) {
    if (rename(from, to) == 0) {
        *out_moved = 1;
        return 0;
    }
    if (errno == ENOENT) {
        *out_moved = 0;
        return 0;
    }
    *out_moved = 0;
    *out_errno = errno;
    return -1;
}

int cubit_darwin_mkdir_new(const char *name, unsigned int mode, int *out_created, int *out_errno) {
    if (mkdir(name, (mode_t)mode) == 0) {
        *out_created = 1;
        return 0;
    }
    if (errno == EEXIST) {
        *out_created = 0;
        return 0;
    }
    *out_created = 0;
    *out_errno = errno;
    return -1;
}

int cubit_darwin_unlink_if_present(const char *name, int *out_errno) {
    if (unlink(name) == 0 || errno == ENOENT) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_rmdir_if_present(const char *name, int *out_errno) {
    if (rmdir(name) == 0 || errno == ENOENT) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_sync_path(const char *name, int *out_errno) {
    int fd = open(name, O_RDONLY);
    if (fd < 0) {
        *out_errno = errno;
        return -1;
    }
    if (fsync(fd) != 0) {
        int saved = errno;
        (void)close(fd);
        *out_errno = saved;
        return -2;
    }
    if (close(fd) != 0) {
        *out_errno = errno;
        return -3;
    }
    return 0;
}

int cubit_darwin_process_alive(int pid) {
    if (kill((pid_t)pid, 0) == 0) {
        return 1;
    }
    return errno == EPERM ? 1 : 0;
}

int cubit_darwin_open_lock(const char *name, unsigned int mode, int *out_errno) {
    int fd = open(name, O_RDWR | O_CREAT | O_CLOEXEC, (mode_t)mode);
    if (fd < 0) {
        *out_errno = errno;
        return -1;
    }
    return fd;
}

int cubit_darwin_flock(int fd, int exclusive, int wait, int *out_errno) {
    int op = (exclusive ? LOCK_EX : LOCK_SH) | (wait ? 0 : LOCK_NB);
    int rc;
    do {
        rc = flock(fd, op);
    } while (rc != 0 && errno == EINTR);
    if (rc == 0) {
        return 0;
    }
    if (!wait && errno == EWOULDBLOCK) {
        return 1;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_same_file(int fd, const char *name) {
    struct stat opened, named;
    if (fstat(fd, &opened) != 0) {
        return 0;
    }
    if (stat(name, &named) != 0) {
        return 0;
    }
    return (opened.st_dev == named.st_dev && opened.st_ino == named.st_ino) ? 1 : 0;
}

int cubit_darwin_close(int fd, int *out_errno) {
    if (close(fd) == 0) {
        return 0;
    }
    *out_errno = errno;
    return -1;
}

int cubit_darwin_open_stdout(const char *name, unsigned int mode) {
    return open(name, O_WRONLY | O_CREAT | O_EXCL | O_TRUNC, (mode_t)mode);
}

int cubit_darwin_wait4(int pid, int *out_exit_status, uint64_t *out_cpu_us, int *out_errno) {
    int status = 0;
    struct rusage ru;
    pid_t rc;
    do {
        rc = wait4((pid_t)pid, &status, 0, &ru);
    } while (rc < 0 && errno == EINTR);
    if (rc <= 0) {
        *out_errno = errno;
        return -1;
    }
    if (WIFEXITED(status)) {
        *out_exit_status = WEXITSTATUS(status);
    } else {
        *out_exit_status = -1;
    }
    *out_cpu_us = ((uint64_t)ru.ru_utime.tv_sec + (uint64_t)ru.ru_stime.tv_sec) * 1000000ULL
                + (uint64_t)ru.ru_utime.tv_usec + (uint64_t)ru.ru_stime.tv_usec;
    return (int)rc;
}
