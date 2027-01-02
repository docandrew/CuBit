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
  # CVIF v1 vector icon engine, codec, badges, and stock icon packs
  # (github.com/cubit-os/cvif). To build against a local checkout, use:
  #   nix develop --override-input cvif path:../cvif
  inputs.cvif = {
    url = "github:cubit-os/cvif/f64364af25655b7f3187aebc0562231293d73d26";
    flake = false;
  };
  # CuBit Control Language core library and SPARK-verified VM
  # (github.com/cubit-os/ccl). To build against a local checkout, use:
  #   nix develop --override-input ccl path:../ccl
  inputs.ccl = {
    url = "github:cubit-os/ccl/f8bc746be57f80a8b854179261f0f9ead33d0c97";
    flake = false;
  };
  # SPARKTLS and its SPARK dependencies, compiled in place for CuBit's
  # userspace runtime by userspace/lib/tls/sparktls_cubit.gpr. To build
  # against local checkouts, use e.g.
  #   nix develop --override-input sparktls path:../sparktls
  inputs.sparktls = {
    url = "github:docandrew/sparktls/1422b9efa8a43b2e60e18c035ca1b9740d07fe8c";
    flake = false;
  };
  inputs.sparktlscrypto = {
    url = "github:docandrew/sparktlscrypto/ebedc359d38490431839d0010090e6b5f0daa4de";
    flake = false;
  };
  inputs.sparkx509 = {
    url = "github:docandrew/sparkx509/b12974fb66cd4c69ceca4f1d040ec4a4fc1d269c";
    flake = false;
  };
  inputs.sparkentropy = {
    url = "github:docandrew/sparkentropy/3b6bc3587919429f7c0f4a9ce485cc85c5cdaf2e";
    flake = false;
  };
  inputs.sparkmlkem = {
    url = "github:docandrew/sparkmlkem/de70142b35ccedb30d7cbc2e9bd9b831319a299f";
    flake = false;
  };
  inputs.sparkmldsa = {
    url = "github:docandrew/sparkmldsa/49b69d33676fb87c4fd6172201ce895411d8c0b7";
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

  outputs = { self, nixpkgs, rust-overlay, doomgeneric, stb, cbor_ada, cvif, ccl, sameboy,
              sparktls, sparktlscrypto, sparkx509, sparkentropy, sparkmlkem,
              sparkmldsa, sparkfido2, sparknacl, libkeccak }:
    let
      supportedSystems = [ "x86_64-linux" "aarch64-darwin" ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
    in {
      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs {
            inherit system;
            overlays = [ rust-overlay.overlays.default ];
          };
          isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
          # The overlay revision in flake.lock pins this stable toolchain and
          # its prebuilt freestanding core/alloc. No rustup or Linux libc in
          # native CuBit executables; host tools still use the Linux target.
          cubitRust = pkgs.rust-bin.stable.latest.default.override {
            targets = [ "x86_64-unknown-none" "aarch64-unknown-none" ];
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
            { name = "sparkmldsa"; path = sparkmldsa; }
            { name = "sparkfido2"; path = sparkfido2; }
            { name = "sparknacl"; path = sparknacl; }
            { name = "libkeccak"; path = libkeccak; }
          ];
          # Companion directory placing stock.cvif and more-info.cvif beside
          # their Ada External_Initialization bodies (GNAT resolves relative to
          # the source file's directory).
          cvifEmbed = pkgs.runCommand "cubit-cvif-embed" { } ''
            mkdir -p $out
            ln -s ${cvif}/icons/packs/stock.cvif $out/stock.cvif
            ln -s ${cvif}/icons/cvif/symbols/more-info.cvif $out/more-info.cvif
            cat > $out/cvif_stock_data.adb <<'EOF'
            pragma Ada_2022;
            pragma Extensions_Allowed (All_Extensions);
            package body CVIF_Stock_Data is
               Resource : constant String with External_Initialization => "stock.cvif";
               pragma Compile_Time_Error
                 (String'Component_Size /= 8 or CVIF.Codec.Byte_Array'Component_Size /= 8
                  or CVIF.Codec.Byte_Array'Alignment /= 1,
                  "CVIF needs byte-addressable storage");
               Storage : aliased constant CVIF.Codec.Byte_Array (0 .. Resource'Length - 1)
                 with Import, Address => Resource'Address;
               Ref : constant not null Pack_Access := Storage'Unrestricted_Access;
               function Bytes return not null Pack_Access is (Ref);
            end CVIF_Stock_Data;
            EOF
            cat > $out/cvif_more_info_data.adb <<'EOF'
            pragma Ada_2022;
            pragma Extensions_Allowed (All_Extensions);
            package body CVIF_More_Info_Data is
               Resource : constant String with External_Initialization => "more-info.cvif";
               pragma Compile_Time_Error
                 (String'Component_Size /= 8 or CVIF.Codec.Byte_Array'Component_Size /= 8
                  or CVIF.Codec.Byte_Array'Alignment /= 1,
                  "CVIF needs byte-addressable storage");
               Storage : aliased constant CVIF.Codec.Byte_Array (0 .. Resource'Length - 1)
                 with Import, Address => Resource'Address;
               Ref : constant not null Icon_Access := Storage'Unrestricted_Access;
               function Bytes return not null Icon_Access is (Ref);
            end CVIF_More_Info_Data;
            EOF
          '';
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
            outputHashes = {
              "libsignal-core-0.1.0" = "sha256-27bfxFAxE1PvnS7aJgaAYwEYL1jLdpoLWbRfX/iktCc=";
              "spqr-1.5.3" = "sha256-7uLf2e8ImUZ0z2nzA+JYmoeODtOYyhuHtRHQAb2/FsA=";
            };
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
          sameboyMath =
            if isDarwin then
              pkgs.pkgsCross.musl64.openlibm.overrideAttrs (previous: {
                hardeningDisable = (previous.hardeningDisable or []) ++
                  [ "stackprotector" "fortify" ];
                nativeBuildInputs = (previous.nativeBuildInputs or []) ++
                  [ pkgs.coreutils ];
                makeFlags = (previous.makeFlags or []) ++ [
                  "OS=Linux"
                  "AR=${pkgs.pkgsCross.musl64.stdenv.cc.targetPrefix}ar"
                ];
                postInstall = (previous.postInstall or "") + ''
                  mkdir -p $out/share/licenses/openlibm
                  cp LICENSE.md $out/share/licenses/openlibm/
                  # Preserve the individual BSD/ISC copyright notices too.
                  find src amd64 bsdsrc -type f \( -name '*.c' -o -name '*.h' -o -name '*.S' \) \
                    -exec cp --parents {} $out/share/licenses/openlibm/ \;
                '';
              })
            else
              pkgs.openlibm.overrideAttrs (previous: {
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
          sameboyMathAarch64 =
            pkgs.pkgsCross.aarch64-multiplatform-musl.openlibm.overrideAttrs (previous: {
              hardeningDisable = (previous.hardeningDisable or []) ++
                [ "stackprotector" "fortify" ];
              nativeBuildInputs = (previous.nativeBuildInputs or []) ++
                [ pkgs.coreutils ];
              makeFlags = (previous.makeFlags or []) ++ [
                "OS=Linux"
                "AR=${pkgs.pkgsCross.aarch64-multiplatform-musl.stdenv.cc.targetPrefix}ar"
              ];
              postInstall = (previous.postInstall or "") + ''
                mkdir -p $out/share/licenses/openlibm
                cp LICENSE.md $out/share/licenses/openlibm/
                # Preserve the individual BSD/ISC copyright notices too.
                find src aarch64 bsdsrc -type f \( -name '*.c' -o -name '*.h' -o -name '*.S' \) \
                  -exec cp --parents {} $out/share/licenses/openlibm/ \;
              '';
            });
          # Native CuBit Ada: GCC/GNAT 15.3 cross-compiler targeting musl64.
          # On Darwin, nixpkgs' gnat15 gen_il-main crashes with CONSTRAINT_ERROR
          # on macOS 27.2, so bootstrap cross-gnat15 with darwinGnat wrapped for
          # the Nix sandbox (Apple SDK 15 sysroot, cctools bintools, and zlib).
          darwinGnatSandbox = pkgs.runCommand "gnat-darwin-sandbox" { } ''
            mkdir -p $out/bin
            for tool in ${darwinGnat}/bin/*; do
              name=$(basename "$tool")
              case "$name" in
                gcc|g++|c++|aarch64-apple-darwin*-gcc|aarch64-apple-darwin*-g++|aarch64-apple-darwin*-c++)
                  cat > "$out/bin/$name" <<EOF
            #!${pkgs.bash}/bin/bash
            TOOL="$tool"
            SDK="${pkgs.apple-sdk_15}/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"
            BINTOOLS="${pkgs.stdenv.cc.bintools}/bin"
            ZLIB_INC="${pkgs.zlib.dev}/include"
            ZLIB_LIB="${pkgs.zlib.out}/lib"
            EOF
                  cat >> "$out/bin/$name" <<'WRAP'
            link=1
            for a in "$@"; do
              case "$a" in
                -c|-S|-E|-M|-MM) link=0 ;;
              esac
            done
            extra=()
            if [ "$link" = 1 ]; then
              extra=(-L"$ZLIB_LIB" -Wl,-rpath,"$ZLIB_LIB")
            fi
            exec "$TOOL" --sysroot="$SDK" -mmacosx-version-min=15.0 -B"$BINTOOLS" -isystem "$ZLIB_INC" "''${extra[@]}" "$@"
            WRAP
                  chmod +x "$out/bin/$name"
                  ;;
                *)
                  ln -s "$tool" "$out/bin/$name"
                  ;;
              esac
            done
          '';
          wrapDarwinCrossGnat = pkg:
            if isDarwin then
              pkg.overrideAttrs (previous: {
                hardeningDisable = [ "all" ];
                preConfigure = (previous.preConfigure or "") + ''
                  export PATH="${darwinGnatSandbox}/bin:$PATH"
                  export CC="${darwinGnatSandbox}/bin/gcc"
                  export CXX="${darwinGnatSandbox}/bin/g++"
                  export CC_FOR_BUILD="${darwinGnatSandbox}/bin/gcc"
                  export CXX_FOR_BUILD="${darwinGnatSandbox}/bin/g++"
                  export GNATMAKE="${darwinGnatSandbox}/bin/gnatmake"
                  export GNATBIND="${darwinGnatSandbox}/bin/gnatbind"
                '';
              })
            else
              pkg;
          cubitGnat =
            wrapDarwinCrossGnat pkgs.pkgsCross.musl64.buildPackages.gnat15.cc;
          cubitAarch64Gnat =
            wrapDarwinCrossGnat
              pkgs.pkgsCross.aarch64-multiplatform-musl.buildPackages.gnat15.cc;
          # Cross binutils for CUBIT_BINUTILS: unprefixed ELF tools on Darwin
          # (kept out of PATH so Apple cctools handles host Mach-O builds).
          cubitBinutils =
            if isDarwin then
              pkgs.runCommand "cubit-binutils" { } ''
                mkdir -p $out/bin
                for tool in ${pkgs.pkgsCross.musl64.buildPackages.binutils-unwrapped}/bin/x86_64-unknown-linux-musl-*; do
                  base=$(basename "$tool")
                  short=''${base#x86_64-unknown-linux-musl-}
                  ln -s "$tool" "$out/bin/$short"
                  ln -s "$tool" "$out/bin/$base"
                done
              ''
            else
              pkgs.binutils-unwrapped;
          # Cross binutils for CUBIT_AARCH64_BINUTILS: unprefixed and prefixed
          # AArch64 ELF tools on both Linux and Darwin (kept out of PATH).
          cubitAarch64Binutils =
            pkgs.runCommand "cubit-aarch64-binutils" { } ''
              mkdir -p $out/bin
              for tool in ${pkgs.pkgsCross.aarch64-multiplatform-musl.buildPackages.binutils-unwrapped}/bin/aarch64-unknown-linux-musl-*; do
                base=$(basename "$tool")
                short=''${base#aarch64-unknown-linux-musl-}
                ln -s "$tool" "$out/bin/$short"
                ln -s "$tool" "$out/bin/$base"
              done
            '';
          # Upstream GNAT-FSF-builds binaries for aarch64-darwin (nixpkgs'
          # gprbuild/alire/gnatprove are broken on Darwin, and gprbuild's
          # canonical target is aarch64-darwin rather than nixpkgs' arm64-apple-darwin).
          darwinGprbuild = pkgs.stdenv.mkDerivation {
            pname = "gprbuild";
            version = "26.0.0-1";
            src = pkgs.fetchurl {
              url = "https://github.com/alire-project/GNAT-FSF-builds/releases/download/gprbuild-26.0.0-1/gprbuild-aarch64-darwin-26.0.0-1.tar.gz";
              sha256 = "6bf7d80c8a9702d851c5b992d7c72a07a9dbf13e8de9947b80927ea2667b6be8";
            };
            dontConfigure = true;
            dontBuild = true;
            dontFixup = true;
            installPhase = ''
              mkdir -p $out
              cp -R bin libexec share $out/
            '';
          };
          darwinGnat = pkgs.stdenv.mkDerivation {
            pname = "gnat-darwin";
            version = "15.3.0-1";
            src = pkgs.fetchurl {
              url = "https://github.com/alire-project/GNAT-FSF-builds/releases/download/gnat-15.3.0-1/gnat-aarch64-darwin-15.3.0-1.tar.gz";
              sha256 = "36dc731443de2b8fb00aa0a40edcb06369c6e677912ad3f045f98e1121276627";
            };
            dontConfigure = true;
            dontBuild = true;
            dontFixup = true;
            installPhase = ''
              mkdir -p $out
              cp -R * $out/
            '';
          };
        in {
          default = pkgs.mkShell {
            packages = with pkgs; (if isDarwin then [
              darwinGnat
              darwinGprbuild
              # The test PKI (tests/tls/make-pki.sh) needs OpenSSL >= 3.4
              # (x509 -not_before/-not_after); pin it here, not the host's.
              openssl
              coreutils
              gnused
              gnugrep
              findutils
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
            ] else [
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
              protobuf
              python3Packages.pillow
              python3Packages.mpmath # the calculator's independent reference (tests/calculator)
              qemu
              rgbds
              SDL2
              xorriso
              yasm
              zlib
              z3
            ]);

            shellHook = ''
              export CUBIT_RUST_VENDOR="${cubitRustVendor}"
              # Hosted allocator references only, never native CuBit linkage.
              export CUBIT_BENCH_MIMALLOC="${pkgs.mimalloc}/lib/libmimalloc${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
              export CUBIT_BENCH_JEMALLOC="${pkgs.jemalloc}/lib/libjemalloc${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
              export CUBIT_BENCH_TCMALLOC="${pkgs.gperftools}/lib/libtcmalloc${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}"
              export PYTHONTZPATH="${pkgs.tzdata}/share/zoneinfo"
              export DOOMGENERIC_SRC="${doomgeneric}"
              export DOOM_WAD="${pkgs.freedoom}/share/games/doom/freedoom1.wad"
              export STB_SRC="${stb}"
              export SAMEBOY_SRC="${sameboy}"
              export SAMEBOY_LIBM="${sameboyMath}/lib/libopenlibm.a"
              export SAMEBOY_LIBM_NOTICES="${sameboyMath}/share/licenses/openlibm"
              export SAMEBOY_AARCH64_LIBM="${sameboyMathAarch64}/lib/libopenlibm.a"
              export CBOR_ADA_SRC="${cbor_ada}"
              export CVIF_SRC="${cvif}"
              export CVIF_EMBED_DIR="${cvifEmbed}"
              export CCL_SRC="${ccl}/src"
              export CUBIT_SPARK_CRATES="${sparkCrates}/"
              # Native CuBit Ada: GCC/GNAT 15.3, the compiler that also runs
              # on CuBit (userspace/toolchain/gnat-15.cgpr, docs/ccl-build.md).
              export CUBIT_GNAT="${cubitGnat}"
              export CUBIT_BINUTILS="${cubitBinutils}"
              export CUBIT_AARCH64_GNAT="${cubitAarch64Gnat}"
              export CUBIT_AARCH64_BINUTILS="${cubitAarch64Binutils}"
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
              export LD_LIBRARY_PATH="${pkgs.SDL2}/lib''${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"${pkgs.lib.optionalString (!isDarwin) ''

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
              fi''}
              echo "CuBit development shell"
              echo "  Build:  make -C kernel world"
              echo "  Test:   tests/headless/run.sh --test desktop-display"
              echo "  Run:    make -C kernel run-desktop"
            '' + pkgs.lib.optionalString isDarwin ''
              export CUBIT_NO_ALIRE=1
              export MACOSX_DEPLOYMENT_TARGET="15.0"
              export SDKROOT="${pkgs.apple-sdk_15}/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"
              export DYLD_LIBRARY_PATH="${pkgs.SDL2}/lib''${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH}"
              echo "  Note:   gnatprove (SPARK proofs) is Linux-only on this platform"
            '';
          };
        });
    };
}
