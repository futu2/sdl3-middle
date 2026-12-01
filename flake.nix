{
  description = "sdl3-middle — middle-level, idiomatic Haskell bindings to SDL3";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    hix.url = "git+https://git.tryp.io/tek/hix?ref=main";
    hix.inputs.nixpkgs.follows = "nixpkgs";
  };

  # The generated bindings nixpkgs ships (0.0.0.2) do not compile with GHC
  # 9.12, and 0.0.1.0 — which does — cannot be linked when SDL3 arrives as a
  # normal Haskell dependency: nixpkgs turns every input's transitive closure
  # into `--extra-lib-dirs` flags, and SDL3's closure is ~470 of them, which
  # overflows the kernel's argument limit for a single gcc invocation.
  #
  # Both problems are fixed by the `bindings` derivation below: the source is pinned to
  # 0.0.1.0 and the `sdl3` argument is substituted with `sdl3Link`, a wrapper
  # carrying only the shared object and a minimal .pc file. Substituting the
  # argument keeps the closure out of the flag expansion.
  outputs = {hix, ...}: let
    systems = ["x86_64-linux"];
    forAllSystems = f:
      builtins.listToAttrs (map (system: {name = system; value = f system;}) systems);

    nixpkgsFor = system: hix.inputs.nixpkgs.legacyPackages.${system};

    # SDL3 for linking only: the .so, the headers and a .pc without
    # `Requires.private`, so pkg-config does not pull the audio/X11/Wayland
    # closure into every command line.
    sdl3Link = pkgs: pkgs.runCommand "sdl3-link" {} (
      ''
        mkdir -p $out/lib $out/include
        ln -s ${pkgs.sdl3}/lib/libSDL3.so $out/lib/libSDL3.so
        ln -s ${pkgs.sdl3}/lib/libSDL3.so.0 $out/lib/libSDL3.so.0
        ln -s ${pkgs.sdl3.dev}/include/SDL3 $out/include/SDL3
        mkdir -p $out/lib/pkgconfig
      ''
      + ''
        cat > $out/lib/pkgconfig/sdl3.pc <<EOF
        prefix=$out
        libdir=$out/lib
        includedir=$out/include

        Name: sdl3
        Description: SDL3
        Version: ${pkgs.sdl3.version}
        Libs: -L$out/lib -lSDL3
        Cflags: -I$out/include
        EOF
      ''
    );

    # The bindings, built from the Hackage release that compiles with GHC 9.12.
    bindings = pkgs: let
      hl = pkgs.haskell.lib;
      c = pkgs.haskell.lib.compose;
      # `fin` and `vec` declare test-only bounds the GHC 9.12 set does not
      # satisfy; their test suites are not run here.
      packages = pkgs.haskell.packages.ghc912.override {
        overrides = self: super: {
          fin = hl.doJailbreak super.fin;
          vec = hl.doJailbreak super.vec;
        };
      };
      src = pkgs.fetchurl {
        url = "https://hackage.haskell.org/package/sdl3-bindgen-sys-0.0.1.0/sdl3-bindgen-sys-0.0.1.0.tar.gz";
        sha256 = "sha256-IFXywepYO0pPeYZdG0SiT7COAltHo+4yBNHr57eMNEQ=";
      };
      unpacked = pkgs.runCommand "sdl3-bindgen-sys-src" {} ''
        mkdir -p $out
        tar xzf ${src} -C $out --strip-components=1
      '';
      # Substituting the `sdl3` argument (rather than overriding buildInputs)
      # is what keeps the closure out of the --extra-lib-dirs expansion.
      base = packages.callCabal2nix "sdl3-bindgen-sys" unpacked {sdl3 = sdl3Link pkgs;};
    in
      c.disableCabalFlag "abi-assertions" (c.disableCabalFlag "optimize" base);

    project = hix {
      base = ./.;
      name = "sdl3-middle";

      # SDL3 requires GHC 9.12 or newer.
      compiler = "ghc912";
      ghcVersions = ["ghc912"];
      compat.enable = false;
      ifd = false;
      inherit systems;

      cabal = {
        license = "BSD-3-Clause";
        author = "sdl3 contributors";
        copyrightYear = "2026";
        language = "GHC2021";
        ghc-options = ["-Wall"];
        dependencies = ["base"];
        meta = {
          synopsis = "Middle-level, idiomatic Haskell bindings to SDL3";
          category = "Graphics";
          homepage = "https://github.com/futu2/sdl3-middle";
          bug-reports = "https://github.com/futu2/sdl3-middle/issues";
          license-file = "LICENSE";
          extra-source-files = ["README.md" "CHANGELOG.md" "example/shaders/*.comp" "example/shaders/*.vert" "example/assets/README.md" "docs/example-audit.md" "tools/example-audit/run.py" "tools/example-audit/probe.c" "tools/example-audit/png-compat.h"];
          data-files = ["example/assets/*.png" "example/assets/*.wav" "example/assets/*.pcm" "example/assets/SDL-LICENSE.txt"];
        };
      };

      packages.sdl3-middle = {
        src = ./.;

        # SDL3 for the runtime and for pkg-config's view of the system.
        buildInputs = p: [p.sdl3 p.pkg-config];

        library = {
          enable = true;
          source-dirs = "src";
          dependencies = [
            "sdl3-bindgen-sys"
            "async"
            "bytestring"
            "text"
            "time"
            "deepseq"
            "mtl"
            "containers"
          ];
          default-extensions = [
            "BlockArguments"
            "DuplicateRecordFields"
            "NoFieldSelectors"
            "OverloadedRecordDot"
            "DataKinds"
            "DeriveAnyClass"
            "DeriveGeneric"
            "DerivingStrategies"
            "GeneralisedNewtypeDeriving"
            "ImportQualifiedPost"
            "LambdaCase"
            "NamedFieldPuns"
            "OverloadedStrings"
            "PatternSynonyms"
            "RecordWildCards"
            "ScopedTypeVariables"
            "TupleSections"
            "TypeApplications"
          ];
        };

        executable = {
          enable = true;
          source-dirs = "example";
          dependencies = ["sdl3-middle" "sdl3-bindgen-sys" "text" "time" "containers" "bytestring" "directory"];
          default-extensions = [
            "BlockArguments"
            "DerivingStrategies"
            "DuplicateRecordFields"
            "LambdaCase"
            "NamedFieldPuns"
            "NoFieldSelectors"
            "OverloadedRecordDot"
            "OverloadedStrings"
            "RecordWildCards"
          ];
        };

        test = {
          enable = true;
          source-dirs = "test";
          dependencies = ["sdl3-middle" "sdl3-bindgen-sys" "HUnit" "directory" "bytestring"];
          default-extensions = [
            "BlockArguments"
            "DuplicateRecordFields"
            "ImportQualifiedPost"
            "LambdaCase"
            "NamedFieldPuns"
            "NoFieldSelectors"
            "OverloadedRecordDot"
            "OverloadedStrings"
            "RecordWildCards"
          ];
        };
      };

      # Replace the nixpkgs bindings with the pinned, linkable one.
      overrides = {jailbreak, ...}: let
        pkgs = nixpkgsFor "x86_64-linux";
      in {
        fin = jailbreak;
        vec = jailbreak;
        sdl3-bindgen-sys = bindings pkgs;
      };

      envs.dev = {
        localDeps = false;

        # Haskell Language Server is a multi-gigabyte closure; fetch it on
        # demand with `nix run .#hls` instead of carrying it in every shell.
        hls.enable = false;

        # pkg-config's setup hook does not run inside a hix shell, and cabal
        # needs sdl3.pc's `Requires.private` graph while configuring the
        # bindings, so the search path is set explicitly.
        buildInputs = p: with p; [
          pkg-config
          alsa-lib jack2 pipewire libpulseaudio xorgproto
          libX11 libXext libXcursor libXi libXfixes libXrandr
          libXScrnSaver libXtst libdrm libgbm wayland libdecor
          libxkbcommon libusb1 libglvnd vulkan-headers vulkan-loader
          libxcb libxdmcp libXau libXrender libffi wayland-protocols
        ];

        env = let
          p = nixpkgsFor "x86_64-linux";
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
    };
  in
    project
    // {
      # Also expose the pieces the overrides use, so they can be inspected
      # and reused:
      #   nix build .#bindings  — the pinned sdl3-bindgen-sys
      #   nix build .#sdl3Link  — the link-only SDL3 wrapper
      bindings = bindings (nixpkgsFor "x86_64-linux");
      sdl3Link = sdl3Link (nixpkgsFor "x86_64-linux");
    };
}
