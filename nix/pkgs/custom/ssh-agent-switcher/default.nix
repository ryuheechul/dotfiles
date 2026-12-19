# based on the example code from the link below
# https://github.com/NixOS/nixpkgs/blob/2387396258eb6ff2c436a6a1a5ba5bd05c6862d3/pkgs/tools/nix/nixpkgs-fmt/default.nix

# more info on rust + nix can be found at
# https://github.com/NixOS/nixpkgs/blob/master/doc/languages-frameworks/rust.section.md

{ pkgs }:

with pkgs;
rustPlatform.buildRustPackage rec {
  # https://github.com/jmmv/ssh-agent-switcher/
  pname = "ssh-agent-switcher";
  version = "ssh-agent-switcher-1.0.3";
  src = fetchFromGitHub {
    owner = "jmmv";
    repo = pname;
    rev = version;

    hash = "sha256-vxms3W6svVzTHrYunajHInVeH7OTo8mgGT1z4YpXyGA=";
  };
  cargoHash = "sha256-gmeqX/vp3RrYYRsroZn9GpY9whA62c3Kx6KZidvXEn4=";
}
