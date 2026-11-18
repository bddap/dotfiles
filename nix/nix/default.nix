let
  sources = import ./sources.nix;
  overlay = final: prev: {
    bddap = {
      sources = sources;
      nixpkgs-unstable = import sources.nixpkgs-unstable { config.allowUnfree = true; };
      craneLib = import sources.crane { pkgs = final; };
      refac = import ./refac.nix final;
      shitty-nixpath = final.writeTextFile {
        name = "shitty-nixpath";
        text =
          "nixpkgs=${sources.nixpkgs}:home-manager=${final.home-manager.src}";
      };
      claude-code = import ./claude-code.nix final;
      codex = import ./codex.nix final;
      dictate = final.callPackage ./dictate { };
      tts-read = import ./tts-read final;
      glacritty = final.callPackage ./glacritty.nix { };
      ledmatrix-firmware = final.callPackage ./ledmatrix/firmware.nix { };
      ledmatrix = final.callPackage ./ledmatrix { };
      inherit (import ./zellij.nix final) zellij zellij-spiral;
    };
  };
  pkgs = import sources.nixpkgs { overlays = [ overlay ]; config.allowUnfree = true; };
in { ... }: pkgs
