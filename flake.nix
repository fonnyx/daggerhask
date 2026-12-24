{
  description = "An early-90s style first-person RPG with a software renderer, in Haskell";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "aarch64-darwin" "x86_64-darwin" "aarch64-linux" "x86_64-linux" ];
      forAll = f: nixpkgs.lib.genAttrs systems (s: f nixpkgs.legacyPackages.${s});

      # Only real sources go into the build, so editing docs does not trigger it.
      srcFor = pkgs: pkgs.lib.fileset.toSource {
        root = ./.;
        fileset = pkgs.lib.fileset.unions [ ./daggerhask.cabal ./app ./src ./test (pkgs.lib.fileset.fileFilter (f: f.hasExt "tga") ./art) ];
      };
      packageFor = pkgs:
        pkgs.haskellPackages.callCabal2nix "daggerhask" (srcFor pkgs) { };
    in
    {
      packages = forAll (pkgs: rec {
        daggerhask = pkgs.haskell.lib.justStaticExecutables (packageFor pkgs);
        default = daggerhask;
      });

      apps = forAll (pkgs: {
        default = {
          type = "app";
          program = "${self.packages.${pkgs.stdenv.hostPlatform.system}.default}/bin/daggerhask";
          meta.description = "Play the game";
        };
      });

      # Building the package runs its test suite.
      checks = self.packages;

      devShells = forAll (pkgs: {
        default = pkgs.haskellPackages.shellFor {
          packages = _: [ (packageFor pkgs) ];
          nativeBuildInputs = [
            pkgs.cabal-install
            pkgs.haskellPackages.haskell-language-server
            pkgs.haskellPackages.ghcid
            pkgs.pkg-config
          ];
        };
      });
    };
}
