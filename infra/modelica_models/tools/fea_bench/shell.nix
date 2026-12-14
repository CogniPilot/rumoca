# SPDX-License-Identifier: Apache-2.0
let
  # Match the Rumoca repository's locked Nixpkgs revision.
  nixpkgs = builtins.fetchTarball {
    url = "https://codeload.github.com/NixOS/nixpkgs/tar.gz/0ad6f47ea4fe188f4bc8f0380f93ae8523337c6c";
    sha256 = "sha256-0xIy4dVLqq47rA+mRy0hXDfjhQd4E5PoIns/RmB7nR4=";
  };
  pkgs = import nixpkgs { system = "x86_64-linux"; };
  julia = pkgs.julia-bin.overrideAttrs (_: {
    version = "1.13.1";
    src = pkgs.fetchurl {
      url = "https://julialang-s3.julialang.org/bin/linux/x64/1.13/julia-1.13.1-linux-x86_64.tar.gz";
      hash = "sha256-Dy4YyN6mCiyHEdCJzZYS96jfOUuJ5SCAlv5YZ2R+CQg=";
    };
    # The benchmark smoke run exercises the packaged runtime on the pinned deck.
    postPatch = "";
    doInstallCheck = false;
  });
in
assert builtins.currentSystem == "x86_64-linux";
pkgs.mkShellNoCC {
  packages = [
    julia
    pkgs.cacert
    pkgs.git
    pkgs.python3
    pkgs.util-linux
  ];
}
