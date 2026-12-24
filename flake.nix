{
  description =
    "CSMT UTxO, Cardano UTxO tracking via compact sparse merkle trees";
  nixConfig = {
    extra-substituters = [ "https://cache.iog.io" ];
    extra-trusted-public-keys =
      [ "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ=" ];
  };
  inputs = {
    haskellNix.url = "github:input-output-hk/haskell.nix";
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    mkdocs.url = "github:paolino/dev-assets?dir=mkdocs";
    asciinema.url = "github:paolino/dev-assets?dir=asciinema";
    # the commit is in flake.lock; Dependabot moves it, with the workflow's pin
    dev-assets.url = "github:paolino/dev-assets";
    cardano-cli.url = "github:IntersectMBO/cardano-cli";
    cardano-node.url = "github:IntersectMBO/cardano-node/10.7.1";
    iohkNix = {
      url = "github:input-output-hk/iohk-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    CHaP = {
      url = "github:intersectmbo/cardano-haskell-packages?ref=repo";
      flake = false;
    };
  };

  outputs = inputs@{ self, nixpkgs, flake-parts, haskellNix, mkdocs, asciinema
    , cardano-cli, cardano-node, iohkNix, CHaP, ... }:
    let
      version = self.dirtyShortRev or self.shortRev;
      parts = flake-parts.lib.mkFlake { inherit inputs; } {
        systems = [ "x86_64-linux" "aarch64-darwin" ];
        perSystem = { system, ... }:
          let
            pkgs = import nixpkgs {
              overlays = [
                iohkNix.overlays.crypto
                haskellNix.overlay
                iohkNix.overlays.haskell-nix-crypto
                iohkNix.overlays.cardano-lib
              ];
              inherit system;
            };
            project = import ./nix/project.nix {
              indexState = "2026-04-17T00:00:00Z";
              inherit CHaP;
              inherit pkgs;
              cardano-cli = cardano-cli.packages.${system};
              cardano-node-pkgs = cardano-node.packages.${system};
              mkdocs = mkdocs.packages.${system};
              asciinema = asciinema.packages.${system};
            };

            docker-image = pkgs.callPackage ./nix/docker-image.nix {
              inherit version;
              inherit project;
            };

            docker-image-profiled = pkgs.dockerTools.buildImage {
              name = "ghcr.io/paolino/cardano-utxo-csmt/cardano-utxo-csmt";
              tag = "${version}-profiled";
              config = { EntryPoint = [ "cardano-utxo" ]; };
              copyToRoot = pkgs.buildEnv {
                name = "image-root";
                paths = [ project.packages.cardano-utxo-profiled ];
              };
            };

            # the AppImage, DEB and RPM of paolino/dev-assets; the DEB and the
            # RPM install under /opt/cardano-utxo, writable by root alone
            linux = pkgs.lib.optionalAttrs (system == "x86_64-linux") (let
              cabalVersion = let
                line = builtins.head
                  (builtins.filter (pkgs.lib.hasPrefix "version:")
                    (pkgs.lib.splitString "\n"
                      (builtins.readFile ./cardano-utxo-csmt.cabal)));
              in builtins.head
              (builtins.match "version:[[:space:]]*([0-9.]+).*" line);
              artifacts = artifactVersion:
                inputs.dev-assets.lib.mkLinuxArtifacts {
                  inherit pkgs system artifactVersion;
                  inherit (inputs.dev-assets.inputs) bundlers;
                  version = cabalVersion;
                  executableName = "cardano-utxo";
                  glibcPackage = project.packages.cardano-utxo;
                };
              smoke = inputs.dev-assets.lib.mkLinuxArtifactSmoke {
                inherit pkgs system;
                artifacts = [ "appimage" "deb" "rpm" ];
              };
            in {
              packages = {
                linux-release-artifacts = artifacts cabalVersion;
                linux-dev-release-artifacts =
                  artifacts "${cabalVersion}-${version}";
              };
              apps.linux-artifact-smoke = {
                type = "app";
                program = "${smoke}/bin/linux-artifact-smoke";
              };
            });

          in rec {
            packages = {
              inherit (project.packages)
                bench unit-tests database-tests integration-tests e2e-tests
                cardano-utxo cardano-utxo-swagger cardano-utxo-profiled
                bench-profiled embed-smoke-test;
              inherit docker-image docker-image-profiled;
              default = packages.cardano-utxo;
            } // (linux.packages or { });
            apps = linux.apps or { };
            inherit (project) devShells;
          };
      };
    in {
      inherit (parts) packages devShells apps;
      inherit version;
    };

}
