# CuBit Pure Ada/SPARK UEFI Bootloader (cubit-boot) Makefile
# Built with CuBit's self-hosted GNAT 15.3 (x86_64 or aarch64 musl)
# + ld + yasm/as + SPARK-proved tools/elf2pe (zero mingw32 dependency).

ARCH ?= x86_64

HOST_OS := $(shell uname -s)
ifeq ($(HOST_OS),Darwin)
ALR :=
else ifeq ($(CUBIT_NO_ALIRE),1)
ALR :=
else
ALR := cd ../kernel && alr exec --
endif
GPRBUILD_LIBEXEC := $(dir $(shell $(ALR) which gprbuild))../libexec/gprbuild

ifeq ($(ARCH),x86_64)
BOOT_GNAT := $(CUBIT_GNAT)
BOOT_BINUTILS := $(CUBIT_BINUTILS)
BOOT_CGPR := $(abspath ../userspace/toolchain/gnat-15.cgpr)
BOOT_RUNTIME := $(abspath runtime)
BUILD_DIR := build
EFI_OUT := build/BOOTX64.EFI
ELF_OUT := build/cubit_boot.elf
LINKER_LD := linker.ld
CRT0_OBJ := build/efi_crt0.o
HANDOFF_OBJ := build/handoff.o
GPR_EXTRA_X := -XCUBIT_GNAT=$(CUBIT_GNAT) -XCUBIT_BINUTILS=$(CUBIT_BINUTILS)
else ifeq ($(ARCH),aarch64)
BOOT_GNAT := $(CUBIT_AARCH64_GNAT)
BOOT_BINUTILS := $(CUBIT_AARCH64_BINUTILS)
BOOT_CGPR := $(abspath ../userspace/toolchain/gnat-15-aarch64.cgpr)
BOOT_RUNTIME := $(abspath runtime-aarch64)
BUILD_DIR := build-aarch64
EFI_OUT := build-aarch64/BOOTAA64.EFI
ELF_OUT := build-aarch64/cubit_boot.elf
LINKER_LD := linker_aarch64.ld
CRT0_OBJ := build-aarch64/efi_crt0.o
HANDOFF_OBJ := build-aarch64/handoff.o
BOOT_AS := $(BOOT_GNAT)/bin/aarch64-unknown-linux-musl-gcc
GPR_EXTRA_X := -XCUBIT_AARCH64_GNAT=$(CUBIT_AARCH64_GNAT) -XCUBIT_AARCH64_BINUTILS=$(CUBIT_AARCH64_BINUTILS)
else
$(error Unsupported ARCH=$(ARCH); expected x86_64 or aarch64)
endif

RT_LIB := $(BOOT_RUNTIME)/adalib/libgnat-boot.a
BOOT_LD := $(BOOT_BINUTILS)/bin/ld
BOOT_GPRBUILD := $(ALR) gprbuild --config=$(BOOT_CGPR) \
	$(GPR_EXTRA_X) \
	-XCUBIT_GPRBIND=$(GPRBUILD_LIBEXEC)/gprbind -XCUBIT_GPRLIB=$(GPRBUILD_LIBEXEC)/gprlib \
	-XCUBIT_RUNTIME=$(BOOT_RUNTIME) -XCUBIT_SOURCE_ROOT=$(abspath ..) \
	-XBOOT_ARCH=$(ARCH)

ELF2PE := ../tools/elf2pe/build/elf2pe

.PHONY: all clean elf2pe runtime

all: $(EFI_OUT)

elf2pe: $(ELF2PE)

runtime: $(RT_LIB)

$(ELF2PE): ../tools/elf2pe/elf2pe.gpr ../tools/elf2pe/*.ads ../tools/elf2pe/*.adb
	($(ALR) gprbuild -p -q -P $(abspath ../tools/elf2pe/elf2pe.gpr))

$(RT_LIB): boot_runtime.gpr $(wildcard ../kernel/runtime/gnat/*.ad?)
	@test -n "$(BOOT_GNAT)" -a -n "$(BOOT_BINUTILS)" || \
	  { echo "cubit-boot: run inside nix develop (toolchain env missing for ARCH=$(ARCH))" >&2; exit 1; }
	@mkdir -p $(BOOT_RUNTIME)/adalib $(BUILD_DIR)/rt
	($(BOOT_GPRBUILD) -p -P $(abspath boot_runtime.gpr))

build/efi_crt0.o: src/efi_crt0.asm
	@mkdir -p build
	yasm --arch=x86 -felf64 src/efi_crt0.asm -o build/efi_crt0.o

build/handoff.o: src/handoff.asm
	@mkdir -p build
	yasm --arch=x86 -felf64 src/handoff.asm -o build/handoff.o

build-aarch64/efi_crt0.o: src/arch/aarch64/efi_crt0.S
	@mkdir -p build-aarch64
	$(BOOT_AS) -c -x assembler-with-cpp -mgeneral-regs-only -fPIC src/arch/aarch64/efi_crt0.S -o build-aarch64/efi_crt0.o

build-aarch64/handoff.o: src/arch/aarch64/handoff.S
	@mkdir -p build-aarch64
	$(BOOT_AS) -c -x assembler-with-cpp -mgeneral-regs-only -fPIC src/arch/aarch64/handoff.S -o build-aarch64/handoff.o

$(ELF_OUT): $(RT_LIB) $(CRT0_OBJ) $(HANDOFF_OBJ) cubit_boot.gpr gnat.adc $(LINKER_LD) $(wildcard src/*.ad? src/arch/$(ARCH)/*.ad? ../shared/boot/*.ad?)
	@mkdir -p $(BUILD_DIR)/obj
	($(BOOT_GPRBUILD) -p -b -c -P $(abspath cubit_boot.gpr))
	$(BOOT_LD) -shared -Bsymbolic --no-undefined -z noexecstack -z max-page-size=0x1000 -T $(LINKER_LD) \
		-o $(ELF_OUT) $(CRT0_OBJ) $(HANDOFF_OBJ) $(BUILD_DIR)/obj/*.o $(RT_LIB)

$(EFI_OUT): $(ELF_OUT) $(ELF2PE)
	$(ELF2PE) $(ELF_OUT) $(EFI_OUT)
	@ls -lh $(ELF_OUT) $(EFI_OUT)

clean:
	rm -rf build build-aarch64 runtime/adalib runtime-aarch64/adalib ../tools/elf2pe/build
