# CuBit Pure Ada/SPARK UEFI Bootloader (cubit-boot) Makefile
# Built with CuBit's existing self-hosted GNAT 15.3 (x86_64-unknown-linux-musl)
# + ld + yasm + SPARK-proved tools/elf2pe (zero mingw32 dependency).

HOST_OS := $(shell uname -s)
ifeq ($(HOST_OS),Darwin)
ALR :=
else ifeq ($(CUBIT_NO_ALIRE),1)
ALR :=
else
ALR := cd ../kernel && alr exec --
endif
GPRBUILD_LIBEXEC := $(dir $(shell $(ALR) which gprbuild))../libexec/gprbuild
BOOT_LD := $(CUBIT_BINUTILS)/bin/ld
BOOT_GPRBUILD := $(ALR) gprbuild --config=$(abspath ../userspace/toolchain/gnat-15.cgpr) \
	-XCUBIT_GNAT=$(CUBIT_GNAT) -XCUBIT_BINUTILS=$(CUBIT_BINUTILS) \
	-XCUBIT_GPRBIND=$(GPRBUILD_LIBEXEC)/gprbind -XCUBIT_GPRLIB=$(GPRBUILD_LIBEXEC)/gprlib \
	-XCUBIT_RUNTIME=$(abspath runtime) -XCUBIT_SOURCE_ROOT=$(abspath ..)

ELF2PE := ../tools/elf2pe/build/elf2pe
EFI_OUT := build/BOOTX64.EFI
ELF_OUT := build/cubit_boot.elf

.PHONY: all clean elf2pe runtime

all: $(EFI_OUT)

elf2pe: $(ELF2PE)

$(ELF2PE): ../tools/elf2pe/elf2pe.gpr ../tools/elf2pe/*.ads ../tools/elf2pe/*.adb
	($(ALR) gprbuild -p -q -P $(abspath ../tools/elf2pe/elf2pe.gpr))

runtime/adalib/libgnat-boot.a: boot_runtime.gpr $(wildcard ../kernel/runtime/gnat/*.ad?)
	@test -n "$(CUBIT_GNAT)" -a -n "$(CUBIT_BINUTILS)" || \
	  { echo "cubit-boot: run inside nix develop (CUBIT_GNAT/CUBIT_BINUTILS missing)" >&2; exit 1; }
	@mkdir -p runtime/adalib build/rt
	($(BOOT_GPRBUILD) -p -P $(abspath boot_runtime.gpr))

build/efi_crt0.o: src/efi_crt0.asm
	@mkdir -p build
	yasm --arch=x86 -felf64 src/efi_crt0.asm -o build/efi_crt0.o

build/handoff.o: src/handoff.asm
	@mkdir -p build
	yasm --arch=x86 -felf64 src/handoff.asm -o build/handoff.o

$(ELF_OUT): runtime/adalib/libgnat-boot.a build/efi_crt0.o build/handoff.o cubit_boot.gpr gnat.adc linker.ld $(wildcard src/*.ad? ../shared/boot/*.ad?)
	@mkdir -p build/obj
	($(BOOT_GPRBUILD) -p -b -c -P $(abspath cubit_boot.gpr))
	$(BOOT_LD) -shared -Bsymbolic --no-undefined -z noexecstack -z max-page-size=0x1000 -T linker.ld \
		-o $(ELF_OUT) build/efi_crt0.o build/handoff.o build/obj/*.o runtime/adalib/libgnat-boot.a

$(EFI_OUT): $(ELF_OUT) $(ELF2PE)
	$(ELF2PE) $(ELF_OUT) $(EFI_OUT)
	@ls -lh $(ELF_OUT) $(EFI_OUT)

clean:
	rm -rf build runtime/adalib ../tools/elf2pe/build
