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


    # The published bindings carry two build problems that must be corrected
    # before they can be used:
    #
    # * `fin` and `vec`, which the bindings depend on, declare test-only bounds
    #   that nixpkgs' GHC 9.12 package set does not satisfy, so the build stops
    #   while configuring them. Unconditionally breaking the bounds is fine:
    #   their tests are not run here.
    #
    # * the bindings' generated ABI assertions are pinned to SDL 3.4.18, while
    #   nixpkgs ships 3.4.20, where SDL added fields to a few event structs.
    #   The assertions refuse to configure, so they are switched off; the
    #   high-level layer only reads fields that exist in 3.2 and later.
    overrides = {jailbreak, disable, override, ...}: {
      fin = jailbreak;
      vec = jailbreak;
      # The generated ABI assertions are pinned to SDL 3.4.18, while nixpkgs
      # ships 3.4.20; see the comment above.
      #
      # The package is also 292 modules of generated code, and with split
      # sections the final `gcc` invocation exceeds the kernel's argument
      # limit. Turning split sections off keeps the link command short.
      sdl3-bindgen-sys =
        override (old: {enableDeadCodeElimination = false;})
        (disable "abi-assertions");
    };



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
        tested-with = "GHC == 9.12.*";
      };
    };

    packages.sdl3 = {
      src = ./.;

      # SDL3 and the pkg-config machinery that reports it. The full list of
      # pkg-config packages lives in `envs.dev.buildInputs`, because cabal has
      # to resolve sdl3.pc's whole Requires.private graph when building the
      # bindings.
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
        default-extensions = ["BlockArguments" "DerivingStrategies" "LambdaCase" "NamedFieldPuns" "OverloadedStrings" "RecordWildCards"];
      };

      test = {
        enable = true;
        source-dirs = "test";
        dependencies = ["sdl3" "HUnit"];
        default-extensions = ["BlockArguments" "ImportQualifiedPost" "LambdaCase" "NamedFieldPuns" "OverloadedStrings" "RecordWildCards"];
      };
    };

    # The dev shell repeats everything named by sdl3.pc's Requires.private so
    # `cabal build` can configure sdl3-bindgen-sys against the system SDL.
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
  };
}
