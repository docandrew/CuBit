{
  description = "CuBitOS development and QEMU environment";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  inputs.rust-overlay = {
    url = "github:oxalica/rust-overlay";
    inputs.nixpkgs.follows = "nixpkgs";
  };
  inputs.doomgeneric = {
    url = "github:ozkl/doomgeneric/dcb7a8dbc7a16ce3dda29382ac9aae9d77d21284";
    flake = false;
  };
  inputs.stb = {
    url = "github:nothings/stb/f58f558c120e9b32c217290b80bad1a0729fbb2c";
    flake = false;
  };
  inputs.sameboy = {
    url = "github:LIJI32/SameBoy/213a12ce93d66b105a113debd9396306066a7cfc";
    flake = false;
  };
  # Pinned CBOR source for hosted evaluation and the native userspace control
  # app's bounded wire codec. Never linked into the kernel.
  inputs.cbor_ada = {
    url = "github:b-erdem/cbor_ada/ce9897cdd80dea21112c59b80a5c42f2921f59f0";
    flake = false;
  };
  # SPARKTLS and its SPARK dependencies, compiled in place for CuBit's
  # userspace runtime by userspace/lib/tls/sparktls_cubit.gpr. To build
  # against local checkouts, use e.g.
  #   nix develop --override-input sparktls path:../sparktls
  inputs.sparktls = {
    url = "github:docandrew/sparktls/1e8b4c64d6f520009667ccf0f968e7726cada0ac";
    flake = false;
  };
  inputs.sparktlscrypto = {
    url = "github:docandrew/sparktlscrypto/e0ca4e9ed98fe953f0c65ba10a8e10a24a828f2f";
    flake = false;
  };
  inputs.sparkx509 = {
    url = "github:docandrew/sparkx509/24013bc33c88f9028e806216c7a397a7e60f1e6b";
    flake = false;
  };
  inputs.sparkentropy = {
    url = "github:docandrew/sparkentropy/d92938ebf6cde3074dacc89a1da50a208f57af20";
    flake = false;
  };
  inputs.sparkmlkem = {
    url = "github:docandrew/sparkmlkem/d9a8f03f16ac24921fbb22d975d7ba891c39aac0";
    flake = false;
  };
  inputs.sparkfido2 = {
    url = "github:docandrew/sparkfido2/1a06fcd6f73d0b57222555f34ec3693f52569a11";
    flake = false;
  };
  inputs.sparknacl = {
    url = "github:rod-chapman/SPARKNaCl/49e3bddf092561ce2b74c134a35acff91a2da9a4";
    flake = false;
  };
  inputs.libkeccak = {
    url = "github:damaki/libkeccak/f33be1c8120196d90f600b14d669b11d16149bf9";
    flake = false;
  };

  outputs = { self, nixpkgs, rust-overlay, doomgeneric, stb, cbor_ada, sameboy,
              sparktls, sparktlscrypto, sparkx509, sparkentropy, sparkmlkem,
              sparkfido2, sparknacl, libkeccak }:
    let
      supportedSystems = [ "x86_64-linux" ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
    in {
      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs {
            inherit system;
            overlays = [ rust-overlay.overlays.default ];
          };
          # The overlay revision in flake.lock pins this stable toolchain and
          # its prebuilt freestanding core/alloc. No rustup or Linux libc in
          # native CuBit executables; host tools still use the Linux target.
          cubitRust = pkgs.rust-bin.stable.latest.default.override {
            targets = [ "x86_64-unknown-none" ];
            # Native std/Turso bring-up builds the pinned library sources;
            # existing no_std apps continue using prebuilt core/alloc.
            extensions = [ "rust-src" ];
          };
          # One directory of the pinned SPARK crates for sparktls_cubit.gpr.
          sparkCrates = pkgs.linkFarm "cubit-spark-crates" [
            { name = "sparktls"; path = sparktls; }
            { name = "sparktlscrypto"; path = sparktlscrypto; }
            { name = "sparkx509"; path = sparkx509; }
            { name = "sparkentropy"; path = sparkentropy; }
            { name = "sparkmlkem"; path = sparkmlkem; }
            { name = "sparkfido2"; path = sparkfido2; }
            { name = "sparknacl"; path = sparknacl; }
            { name = "libkeccak"; path = libkeccak; }
          ];
          # tls.svc's trust store: Mozilla's root set without eMudhra's emSign
          # roots. Eight eMudhra intermediate CA keys were weakly generated
          # and recovered (2026-10-17). Mozilla dropped emSign ECC Root CA - G3
          # in NSS 3.131.1; our pin predates that, and eMudhra is leaving
          # public TLS, so its other roots go too.
          # tests/tls-roots/check.sh keeps them out.
          cubitCaCerts = pkgs.cacert.override {
            blacklist = [
              "emSign Root CA - G1"
              "emSign ECC Root CA - G3"
              "emSign Root CA - C1"
              "emSign ECC Root CA - C3"
            ];
          };
          # One offline crates directory: the workspace's crates and the
          # toolchain's own library dependencies, so -Zbuild-std (the font
          # engine's hard-float core/alloc, std on CuBit) builds offline from
          # pinned sources too. A crate in both is the same name and version.
          cubitRustVendorWorkspace = pkgs.rustPlatform.importCargoLock {
            lockFile = ./userspace/rust/Cargo.lock;
          };
          cubitRustVendorSysroot = pkgs.rustPlatform.importCargoLock {
            lockFile = "${cubitRust}/lib/rustlib/src/rust/library/Cargo.lock";
          };
          cubitRustVendor = pkgs.runCommand "cubit-rust-vendor" { } ''
            mkdir -p $out
            for crate in ${cubitRustVendorWorkspace}/* ${cubitRustVendorSysroot}/*; do
              name=$(basename "$crate")
              [ -e "$out/$name" ] || ln -s "$crate" "$out/$name"
            done
          '';
          # Freestanding math library: no Linux TLS canary or fortified libc
          # dependency. Native CuBit supplies process isolation/ELF runtime.
          sameboyMath = pkgs.openlibm.overrideAttrs (previous: {
            hardeningDisable = (previous.hardeningDisable or []) ++
              [ "stackprotector" "fortify" ];
            postInstall = (previous.postInstall or "") + ''
              mkdir -p $out/share/licenses/openlibm
              cp LICENSE.md $out/share/licenses/openlibm/
              # Preserve the individual BSD/ISC copyright notices too.
              find src amd64 bsdsrc -type f \( -name '*.c' -o -name '*.h' -o -name '*.S' \) \
                -exec cp --parents {} $out/share/licenses/openlibm/ \;
            '';
          });
        in {
          default = pkgs.mkShell {
            packages = with pkgs; [
              alire
              # The test PKI (tests/tls/make-pki.sh) needs OpenSSL >= 3.4
              # (x509 -not_before/-not_after); pin it here, not the host's.
              openssl
              binutils
              cvc5
              cpio
              cubitRust
              e2fsprogs
              expat
              freedoom
              gperf
              # Host tools required by the default Vulkan Desktop build.
              glslang
              spirv-tools
              gnat15
              gnatprove
              gnumake
              mtools # UEFI FAT32 ESP image for cubit-boot
              ibm-plex
              jemalloc
              jq
              mimalloc
              gperftools
              libjpeg_turbo
              libpng
              librsvg
              nodejs
              sameboyMath
              perl
              pkg-config
              python3Packages.pillow
              python3Packages.mpmath # the calculator's independent reference (tests/calculator)
              qemu
              rgbds
              SDL2
              xorriso
              yasm
              zlib
              z3
            ];

            shellHook = ''
              export CUBIT_RUST_VENDOR="${cubitRustVendor}"
              # Hosted allocator references only, never native CuBit linkage.
              export CUBIT_BENCH_MIMALLOC="${pkgs.mimalloc}/lib/libmimalloc.so"
              export CUBIT_BENCH_JEMALLOC="${pkgs.jemalloc}/lib/libjemalloc.so"
              export CUBIT_BENCH_TCMALLOC="${pkgs.gperftools}/lib/libtcmalloc.so"
              export PYTHONTZPATH="${pkgs.tzdata}/share/zoneinfo"
              export DOOMGENERIC_SRC="${doomgeneric}"
              export DOOM_WAD="${pkgs.freedoom}/share/games/doom/freedoom1.wad"
              export STB_SRC="${stb}"
              export SAMEBOY_SRC="${sameboy}"
              export SAMEBOY_LIBM="${sameboyMath}/lib/libopenlibm.a"
              export SAMEBOY_LIBM_NOTICES="${sameboyMath}/share/licenses/openlibm"
              export CBOR_ADA_SRC="${cbor_ada}"
              export CUBIT_SPARK_CRATES="${sparkCrates}/"
              # Native CuBit Ada: GCC/GNAT 15.3, the compiler that also runs
              # on CuBit (userspace/toolchain/gnat-15.cgpr, docs/ccl-build.md).
              export CUBIT_GNAT="${pkgs.pkgsCross.musl64.buildPackages.gnat15.cc}"
              export CUBIT_BINUTILS="${pkgs.binutils-unwrapped}"
              # tls.svc's trust store (cubitCaCerts, tools/pem_bundle_to_der.py).
              export CUBIT_CA_BUNDLE="${cubitCaCerts}/etc/ssl/certs/ca-bundle.crt"
              # Lexicon sources (tools/build_lexicon.py, docs/lexicon.md):
              # WordNet 3.0 (Princeton licence) and SCOWL (permissive).
              export CUBIT_WORDNET_DICT="${pkgs.wordnet}/dict"
              export CUBIT_SCOWL_DICT="${pkgs.scowl}/share/dict"
              export IBM_PLEX_SANS_FONT="${pkgs.ibm-plex}/share/fonts/truetype/IBMPlexSans-Regular.ttf"
              export IBM_PLEX_MONO_FONT="${pkgs.ibm-plex}/share/fonts/truetype/IBMPlexMono-Regular.ttf"
              export IBM_PLEX_SANS_SEMIBOLD_FONT="${pkgs.ibm-plex}/share/fonts/truetype/IBMPlexSans-SemiBold.ttf"
              # Hosted developer tools built through Alire/GPRBuild do not
              # automatically consume Nix's compiler and linker flags.
              export C_INCLUDE_PATH="${pkgs.SDL2.dev}/include''${C_INCLUDE_PATH:+:$C_INCLUDE_PATH}"
              export LIBRARY_PATH="${pkgs.SDL2}/lib''${LIBRARY_PATH:+:$LIBRARY_PATH}"
              export LD_LIBRARY_PATH="${pkgs.SDL2}/lib''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
              # NixOS has no /usr/lib, so Alire's prebuilt GNAT (gnat_native,
              # pinned in kernel/alire.toml) finds no C library to link with
              # ("cannot find Scrt1.o", "-lc"). Point it at Nix's glibc: start
              # files and libraries from glibc.out, the empty librt/libpthread/
              # libdl stubs from glibc.static, headers from glibc.dev. Only on
              # NixOS: elsewhere the host's glibc links and loads the programs.
              # The programs run through nix-ld, as Alire's toolchain does.
              if [ -e /etc/NIXOS ]; then
                export LIBRARY_PATH="${pkgs.glibc.out}/lib:${pkgs.glibc.static}/lib''${LIBRARY_PATH:+:$LIBRARY_PATH}"
                export C_INCLUDE_PATH="''${C_INCLUDE_PATH:+$C_INCLUDE_PATH:}${pkgs.glibc.dev}/include"
              fi
              echo "CuBit development shell"
              echo "  Build:  make -C kernel world"
              echo "  Test:   tests/headless/run.sh --test desktop-display"
              echo "  Run:    make -C kernel run-desktop"
            '';
          };
        });
    };
}
