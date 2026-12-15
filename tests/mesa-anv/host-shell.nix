# Host-side build baseline/generator shell only; not the CuBit target/runtime environment.
{ nixpkgs ? (builtins.getFlake (toString ../..)).inputs.nixpkgs }:
let
  pkgs = import nixpkgs { system = builtins.currentSystem; };
  shlibExt = pkgs.stdenv.hostPlatform.extensions.sharedLibrary;
  clangLib =
    if pkgs.stdenv.hostPlatform.isDarwin then
      "${pkgs.llvmPackages.libclang.lib}/lib/libclang-cpp${shlibExt}"
    else
      "${pkgs.llvmPackages.libclang.lib}/lib/libclang-cpp${shlibExt}.${pkgs.lib.versions.majorMinor pkgs.llvmPackages.libclang.version}";
  clangLink = pkgs.linkFarm "mesa-host-clang-link" [{
    name = "lib/libclang-cpp${shlibExt}";
    path = clangLib;
  }];
  # On Darwin, clang -print-search-dirs ignores LIBRARY_PATH, so Meson's
  # find_library('clang-cpp', dirs: llvm_libdir) only checks llvm_libdir.
  # Combine llvm.lib and libclang.lib and expose it via llvm-config --libdir.
  darwinClangLibDir = pkgs.symlinkJoin {
    name = "mesa-host-darwin-llvm-clang-lib";
    paths = [ pkgs.llvmPackages.llvm.lib pkgs.llvmPackages.libclang.lib ];
  };
  darwinLlvmConfig = pkgs.writeShellScriptBin "llvm-config" ''
    if [ "''${1:-}" = "--libdir" ] && [ "$#" -eq 1 ]; then
      echo "${darwinClangLibDir}/lib"
    else
      exec "${pkgs.llvmPackages.llvm.dev}/bin/llvm-config" "$@"
    fi
  '';
in pkgs.mkShell {
  LDFLAGS = "-L${clangLink}/lib";
  LIBRARY_PATH = "${clangLink}/lib";
  packages = with pkgs; (lib.optionals stdenv.hostPlatform.isDarwin [
    stdenv.cc
    darwinLlvmConfig
  ]) ++ [
    meson ninja pkg-config bison flex glslang
    (python3.withPackages (p: [ p.mako p.pyyaml p.packaging p.ply ]))
    expat zlib zstd
    llvmPackages.llvm llvmPackages.libclang llvmPackages.libclang.lib
    spirv-llvm-translator spirv-tools
  ] ++ lib.optionals stdenv.hostPlatform.isLinux [
    gcc
    libdrm
  ];
}
