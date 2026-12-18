# SPDX-License-Identifier: Apache-2.0
let
  # Match the Rumoca repository's locked Nixpkgs revision.
  nixpkgs = builtins.fetchTarball {
    url = "https://codeload.github.com/NixOS/nixpkgs/tar.gz/0ad6f47ea4fe188f4bc8f0380f93ae8523337c6c";
    sha256 = "sha256-0xIy4dVLqq47rA+mRy0hXDfjhQd4E5PoIns/RmB7nR4=";
  };
  pkgs = import nixpkgs { system = "x86_64-linux"; };
in
assert builtins.currentSystem == "x86_64-linux";
pkgs.mkShell {
  packages = [
    pkgs.cacert
    pkgs.gcc
    pkgs.git
    pkgs.python3
    pkgs.rustup
    pkgs.util-linux
  ];
}
