{
  description = "ARTMC: abstract regular tree model checking";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
  };

  outputs =
    inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];

      perSystem =
        { pkgs, self', ... }:
        let
          # Timbuk's lexer uses stream parsers, which need camlp4; camlp4 stops at OCaml 4.14.
          ocamlPackages = pkgs.ocaml-ng.ocamlPackages_4_14;
          buildTools = [
            ocamlPackages.ocaml
            ocamlPackages.camlp4
            pkgs.gnumake
          ];
        in
        {
          packages.artmc = pkgs.stdenv.mkDerivation {
            pname = "artmc";
            version = "0-unstable-2015-05-26";
            src = ./.;

            nativeBuildInputs = buildTools;

            buildPhase = ''
              runHook preBuild
              make tools
              runHook postBuild
            '';

            doCheck = true;
            checkPhase = ''
              runHook preCheck
              ARTMC_RUN=$PWD/artmc-run bash tests/check.sh
              runHook postCheck
            '';

            installPhase = ''
              runHook preInstall
              install -D --mode=755 --target-directory=$out/bin artmc-run artmc-dump-program
              runHook postInstall
            '';

            meta = {
              description = "Abstract regular tree model checking of structure-preserving tree transducers";
              homepage = "https://github.com/VeriFIT/artmc";
              license = with pkgs.lib.licenses; [
                mit
                lgpl2Only
              ];
              mainProgram = "artmc-run";
            };
          };

          packages.default = self'.packages.artmc;

          devShells.default = pkgs.mkShell { packages = buildTools; };
        };
    };
}
