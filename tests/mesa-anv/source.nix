# Source-audit baseline, not a CuBit Mesa build or a production version choice.
builtins.fetchTarball {
  url = "https://archive.mesa3d.org/mesa-26.3.3.tar.xz";
  sha256 = "sha256-RM7Va2Y6+VseO6kyV25clarqGbwvU4iqVPb7TQzLHzE=";
}
