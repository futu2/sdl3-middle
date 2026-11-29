{
  description = "sdl3 — high-level, idiomatic Haskell bindings to SDL3";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    hix.url = "git+https://git.tryp.io/tek/hix?ref=main";
    hix.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs = {hix, ...}: let
    lib = hix.inputs.nixpkgs.lib;
  in hix {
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

    # Build corrections for the generated bindings. README, "A note on the
    # bindings version", explains each one.
    overrides = {jailbreak, noshared, disable, overrideAttrs, ...}: {
      # `fin` and `vec` declare test-only bounds that the GHC 9.12 package set
      # does not satisfy, so configuring them stops with a missing-dependency
      # error. Their test suites are not run here.
      fin = jailbreak;
      vec = jailbreak;

      # nixpkgs ships bindings 0.0.0.2, which do not compile with GHC 9.12: its
      # `SDL3.Sys.Bindgen.Runtime.CEnum` facade re-exports names the vendored
      # runtime does not define. 0.0.1.0 on Hackage does compile, so its source
      # replaces the nixpkgs one.
      #
      # That release is ~292 generated modules: a shared-library link passes
      # every object file and include directory to gcc at once, exceeding the
      # kernel's argument limit, so `noshared` keeps it static. Its ABI
      # assertions were baked against SDL 3.4.18, while nixpkgs ships 3.4.20,
      # which added fields to a few event structs; the assertions are a
      # compile-time tripwire, not a requirement, and this library only reads
      # fields present since SDL 3.2.
      sdl3-bindgen-sys =
        noshared (disable "abi-assertions" (overrideAttrs (old: {
          version = "0.0.1.0";
          src = hix.inputs.nixpkgs.legacyPackages.x86_64-linux.fetchurl {
            url = "https://hackage.haskell.org/package/sdl3-bindgen-sys-0.0.1.0/sdl3-bindgen-sys-0.0.1.0.tar.gz";
            sha256 = "sha256-IFXywepYO0pPeYZdG0SiT7COAltHo+4yBNHr57eMNEQ=";
          };
        })));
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
    # deliberately builds no local package into the GHC package db: hix would
    # build `sdl3-bindgen-sys` through Nix, and nixpkgs' 0.0.0.2 does not
    # compile with GHC 9.12. cabal builds 0.0.1.0 from Hackage instead, so
    # `cabal build` inside the shell is the supported path (see README).
    envs.dev.packages = [];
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
}
