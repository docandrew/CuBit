#
# CuBit OS - shared start code
# Copyright (C) 2026 Jon Andrew
#
# crt0.o is the start code every Ada service and Rust program links (with
# link.ld). C programs use the CuBit libc (userspace/libc) instead; the
# headers here only declare CuBit's C interfaces.
#

ARCH ?= x86_64

ifeq ($(ARCH),aarch64)
ifneq ($(strip $(CUBIT_AARCH64_GNAT)),)
AS      = $(CUBIT_AARCH64_GNAT)/bin/aarch64-unknown-linux-musl-gcc $(if $(strip $(CUBIT_AARCH64_BINUTILS)),-B$(CUBIT_AARCH64_BINUTILS)/bin/)
else
AS      = aarch64-unknown-linux-musl-gcc
endif
BUILDDIR = build-aarch64
CRT_SRC  = crt0_aarch64.S
START_DEP = ../runtime/start/cubit_start_aarch64.S
else
ifneq ($(strip $(CUBIT_GNAT)),)
AS      = $(CUBIT_GNAT)/bin/x86_64-unknown-linux-musl-gcc $(if $(strip $(CUBIT_BINUTILS)),-B$(CUBIT_BINUTILS)/bin/)
else
AS      = gcc
endif
BUILDDIR = build
CRT_SRC  = crt0.S
START_DEP = ../runtime/start/cubit_start.S
endif

ASFLAGS = -ffreestanding -nostdlib
CRT_OBJ = $(BUILDDIR)/crt0.o

.PHONY: all clean

all: $(CRT_OBJ)

$(BUILDDIR):
	mkdir -p $(BUILDDIR)

$(CRT_OBJ): $(CRT_SRC) $(START_DEP) | $(BUILDDIR)
	$(AS) $(ASFLAGS) -Wa,-I../runtime/start -c $< -o $@

clean:
	rm -rf $(BUILDDIR)
