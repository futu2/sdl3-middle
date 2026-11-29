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

    # SDL3 needs GHC 9.12 or newer.
    compiler = "ghc912";
    ghcVersions = ["ghc912"];
    compat.enable = false;
    systems = ["x86_64-linux"];
    ifd = false;

    cabal = {
      license = "BSD-3-Clause";
      author = "sdl3 contributors";
      copyrightYear = "2026";
      language = "GHC2021";
      ghc-options = ["-Wall"];
      dependencies = ["base"];
    };

    packages.sdl3 = {
      src = ./.;

      # SDL3 and the pkg-config machinery that reports it. The full list of
      # pkg-config packages appears in `envs.dev.buildInputs` below, because
      # cabal has to resolve sdl3.pc's whole Requires.private graph.
      buildInputs = p: [p.sdl3 p.pkg-config];

      library = {
        enable = true;
        dependencies = [
          "sdl3-bindgen-sys"
          "bytestring"
          "text"
          "deepseq"
        ];
      };

      executable = {
        enable = true;
        source-dirs = "example";
        dependencies = ["sdl3" "optparse-applicative"];
      };

      test = {
        enable = true;
        source-dirs = "test";
        dependencies = ["sdl3" "HUnit"];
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
