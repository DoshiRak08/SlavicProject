{
  description = "Slavic Bullet Hell - Haskell development environment";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };

      haskellPackages = pkgs.haskellPackages.override {
        overrides = hself: hsuper: {
          sdl2-mixer = with pkgs.haskell.lib;
            pkgs.lib.pipe hsuper.sdl2-mixer [
              (p: overrideCabal p (old: old // {
                __onlyPropagateKnownPkgConfigModules = true;
              }))
              (p: addSetupDepends p [
                pkgs.pkg-config
                pkgs.SDL2
                pkgs.SDL2_mixer
                pkgs.libsndfile
                pkgs.libpulseaudio
                pkgs.alsa-lib
                pkgs.libjack2
              ])
            ];
        };
      };

      haskellEnv = haskellPackages.ghcWithPackages (p: [
        p.gloss
        p.sdl2
        p.sdl2-mixer
      ]);
    in
    {
      devShells.${system}.default = pkgs.mkShell {
        packages = with pkgs; [
          git
          cabal-install
          haskellEnv
          SDL2
          SDL2_mixer
          zlib
        ];

        shellHook = ''
          echo "Slavic Bullet Hell development environment"
          echo "GHC: $(ghc --numeric-version)"
          echo "Cabal: $(cabal --numeric-version)"
          echo "Gloss: подключена"
        '';
      };
    };
}
