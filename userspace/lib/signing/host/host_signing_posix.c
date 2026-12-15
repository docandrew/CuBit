/* SPDX-License-Identifier: GPL-3.0-or-later */

#include <fcntl.h>
#include <sys/stat.h>

int cubit_host_open_exclusive(const char *path, unsigned int mode) {
    return open(path, O_WRONLY | O_CREAT | O_EXCL, (mode_t)mode);
}

int cubit_host_mkdir(const char *path, unsigned int mode) {
    return mkdir(path, (mode_t)mode);
}
