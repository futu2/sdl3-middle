{
  description = "sdl3 — high-level, idiomatic Haskell bindings to SDL3";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    hix.url = "git+https://git.tryp.io/tek/hix?ref=main";
    hix.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs = {hix, ...}: hix {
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

    # `fin` and `vec`, two dependencies of the generated bindings, declare
    # test-only bounds that the GHC 9.12 package set does not satisfy, so
    # configuring them stops with a missing-dependency error. Breaking those
    # bounds is safe here: their test suites are not run.
    overrides = {jailbreak, noshared, disable, ...}: {
      fin = jailbreak;
      vec = jailbreak;
      # The bindings are 292 generated modules; a shared-library link passes
      # every object file and every include dir to gcc at once, which exceeds
      # the kernel argument limit.
      sdl3-bindgen-sys = noshared (disable "abi-assertions");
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

    # The dev shell has to carry everything named by sdl3.pc's
    # `Requires.private` graph: cabal resolves that transitively while
    # configuring sdl3-bindgen-sys, which declares `pkgconfig-depends: sdl3`.
    envs.dev = {
      buildInputs = p: with p; [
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
    };
  };
}
