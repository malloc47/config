{
  config,
  lib,
  pkgs,
  pkgs-unstable,
  ...
}:
let
  cfg = config.programs.dev-toolchain;
  inherit (pkgs.stdenv.hostPlatform) isLinux;
in
{
  imports = [
    ./emacs-stylix.nix
    ./repo-clone.nix
  ];

  options.programs.dev-toolchain = {
    enable = lib.mkEnableOption "personal multi-language dev toolchain (clojure, scala, python, go, rust, node, nix, …)";
  };

  config = lib.mkIf cfg.enable {
    programs.emacs-stylix.enable = true;
    services.repo-clone.enable = true;

    home.packages =
      with pkgs;
      [
        (aspellWithDicts (
          dicts: with dicts; [
            en
          ]
        ))
        cargo
        clj-kondo
        cljfmt
        clojure
        ffmpeg
        gcc
        gh
        glow
        # pertmux  # disabled 2026-09-29 — from-source Rust build; see note below
        pre-commit
        gnumake
        go-task
        graphviz
        leiningen
        nixfmt
        nixos-generators
        mermaid-cli
        nodejs
        pandoc
        protobuf
        pyright
        (python3.withPackages (
          ps: with ps; [
            virtualenv
            wheel
            setuptools
            numpy
            pandas
          ]
        ))
        sbt
        sqlite
        # workmux / pertmux / worktrunk: disabled 2026-09-29 — expensive
        # from-source Rust builds (LTO, opt-level=3) that OOM attila (16GB, no
        # swap) when their parallel rustc jobs collide with other processes on
        # the box. worktrunk also overrides to the unstable rustPlatform, so it
        # is not cache-substitutable and rebuilds on every deploy. Re-enable
        # once substitutable from a cache or attila has swap/more RAM.
        # workmux
        # worktrunk's MSRV outpaces the pinned nixpkgs rustc, so build it with
        # the newer toolchain from nixpkgs-unstable.
        # (worktrunk.override { inherit (pkgs-unstable) rustPlatform; })
        wordnet
      ]
      ++ lib.optionals (lib.elem pkgs.stdenv.hostPlatform.system pkgs.claude-history.meta.platforms) [
        claude-history
      ]
      ++ lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
        clipaste
      ];

    programs.java.enable = true;

    home.file.".lein" = {
      source = ../.lein;
      recursive = true;
    };
    home.file.".clojure" = {
      source = ../.clojure;
      recursive = true;
    };
    home.file.".sbt" = {
      source = ../.sbt;
      recursive = true;
    };
  };
}
