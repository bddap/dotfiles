{ pkgs, bddap, flip-link, elf2uf2-rs, ... }:
let
  src = bddap.sources.ledmatrix-firmware;
  rustPkgs = pkgs.extend (import bddap.sources.rust-overlay);
  toolchain = rustPkgs.rust-bin.fromRustupToolchainFile "${src}/rust-toolchain.toml";
  craneLib = bddap.craneLib.overrideToolchain toolchain;
in craneLib.buildPackage {
  pname = "ledmatrix-firmware";
  version = builtins.substring 0 7 src.rev;
  inherit src;
  cargoArtifacts = null;
  cargoExtraArgs = "--locked -p ledmatrix --target thumbv6m-none-eabi";
  nativeBuildInputs = [ flip-link elf2uf2-rs ];
  doCheck = false;
  installPhaseCommand = ''
    mkdir -p $out
    elf2uf2-rs target/thumbv6m-none-eabi/release/ledmatrix $out/ledmatrix.uf2
  '';
}
