{
  description = "sdl3 — high-level, idiomatic Haskell bindings to SDL3";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    hix.url = "git+https://git.tryp.io/tek/hix?ref=main";
    hix.inputs.nixpkgs.follows = "nixpkgs";
  };

  # hix' generated Nix build cannot link the generated bindings in this
  # environment: SDL3's propagated closure contributes 474 `--extra-lib-dirs`
  # flags to one gcc invocation, which exceeds the kernel's argument limit.
  # `cabal build` inside the dev shell does link, so the demo app runs that
  # instead of duplicating a build path that cannot work here.
  outputs = {hix, ...}: let
    demoApp = system: let
      pkgs = hix.inputs.nixpkgs.legacyPackages.${system};
    in {
      type = "app";
      program = "${pkgs.writeShellScriptBin "sdl3-demo" ''
        exec ${pkgs.nix}/bin/nix develop --command cabal run -v0 sdl3 -- "$@"
      ''}/bin/sdl3-demo";
    };
    project = hix {
    base = ./.;
    name = "sdl3";

    # SDL3 requires GHC 9.12 or newer.
    compiler = "ghc912";
    ghcVersions = ["ghc912"];
    compat.enable = false;
    ifd = false;
    systems = ["x86_64-linux"];

    cabal = {
      license = "BSD-3-Clause";
      author = "sdl3 contributors";
      copyrightYear = "2026";
      language = "GHC2021";
      ghc-options = ["-Wall"];
      dependencies = ["base"];
      meta = {
        synopsis = "High-level, idiomatic Haskell bindings to SDL3";
        category = "Graphics";
        homepage = "https://github.com/sdl3-hs/sdl3";
        bug-reports = "https://github.com/sdl3-hs/sdl3/issues";
        extra-source-files = ["README.md" "CHANGELOG.md"];
      };
    };

    # `fin` and `vec` declare test-only bounds that the GHC 9.12 package set
    # does not satisfy, so configuring them stops with a missing-dependency
    # error. Their test suites are not run here.
    overrides = {jailbreak, ...}: {
      fin = jailbreak;
      vec = jailbreak;
    };

    packages.sdl3 = {
      src = ./.;

      # SDL3 itself plus the pkg-config machinery that reports it.
      buildInputs = p: [p.sdl3 p.pkg-config];

      library = {
        enable = true;
        source-dirs = "src";
        dependencies = [
          "sdl3-bindgen-sys"
          "bytestring"
          "text"
          "deepseq"
        ];
        default-extensions = [
          "BlockArguments"
          "DataKinds"
          "DeriveAnyClass"
          "DeriveGeneric"
          "DerivingStrategies"
          "GeneralisedNewtypeDeriving"
          "ImportQualifiedPost"
          "LambdaCase"
          "NamedFieldPuns"
          "OverloadedStrings"
          "RecordWildCards"
          "ScopedTypeVariables"
          "TupleSections"
          "TypeApplications"
        ];
      };

      executable = {
        enable = true;
        source-dirs = "example";
        dependencies = ["sdl3" "optparse-applicative"];
        default-extensions = [
          "BlockArguments"
          "DerivingStrategies"
          "LambdaCase"
          "NamedFieldPuns"
          "OverloadedStrings"
          "RecordWildCards"
        ];
      };

      test = {
        enable = true;
        source-dirs = "test";
        dependencies = ["sdl3" "HUnit"];
        default-extensions = [
          "BlockArguments"
          "ImportQualifiedPost"
          "LambdaCase"
          "NamedFieldPuns"
          "OverloadedStrings"
          "RecordWildCards"
        ];
      };
    };

    # The dev shell carries the toolchain and SDL3's dependency closure, but
    # does not put local package dependencies into the GHC package db: that
    # would make hix build `sdl3-bindgen-sys` through Nix, and nixpkgs'
    # 0.0.0.2 does not compile with GHC 9.12. `cabal build` inside the shell
    # takes 0.0.1.0 from Hackage instead, which is the supported path (see
    # README).
    envs.dev.localDeps = false;
    # Haskell Language Server is a multi-gigabyte closure; fetch it on demand
    # with `nix run .#hls` instead of carrying it in every shell.
    envs.dev.hls.enable = false;

    # It also carries everything named by sdl3.pc's `Requires.private` graph:
    # cabal resolves it transitively while configuring sdl3-bindgen-sys, which
    # declares `pkgconfig-depends: sdl3`.
    envs.dev.buildInputs = p: with p; [
      pkg-config
      alsa-lib
      jack2
      pipewire
      libpulseaudio
      xorgproto
      libX11
      libXext
      libXcursor
      libXi
      libXfixes
      libXrandr
      libXScrnSaver
      libXtst
      libdrm
      libgbm
      wayland
      libdecor
      libxkbcommon
      libusb1
      libglvnd
      vulkan-headers
      vulkan-loader
      libxcb
      libxdmcp
      libXau
      libXrender
      libffi
      wayland-protocols
    ];

    # `pkg-config`'s setup hook does not run inside a hix shell, so the search
    # path for sdl3.pc and the libraries its `Requires.private` names is
    # computed here and exported directly. nixpkgs' pkg-config wrapper
    # replaces PKG_CONFIG_PATH with a target-suffixed variable, so both are set.
    envs.dev.env = let
      p = hix.inputs.nixpkgs.legacyPackages.x86_64-linux;
      inputs = with p; [
        sdl3 alsa-lib jack2 pipewire libpulseaudio xorgproto libX11 libXext
        libXcursor libXi libXfixes libXrandr libXScrnSaver libXtst libdrm
        libgbm wayland libdecor libxkbcommon libusb1 libglvnd vulkan-headers
        vulkan-loader libxcb libxdmcp libXau libXrender libffi wayland-protocols
      ];
      path = p.lib.makeSearchPathOutput "dev" "lib/pkgconfig" inputs;
    in {
      PKG_CONFIG_PATH = path;
      PKG_CONFIG_PATH_x86_64_unknown_linux_gnu = path;
    };
  };
  in project // {
    # `nix run` executes the demo through the dev shell, because the Nix build
    # of the generated bindings cannot link here (see the comment above).
    apps = builtins.mapAttrs
      (system: apps: apps // {sdl3 = demoApp system;})
      project.apps;
  };
}
