{
  description = "Antithesis OCaml SDK";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixpkgs-unstable/nixexprs.tar.zst";
    flake-compat.url = "https://flakehub.com/f/edolstra/flake-compat/1.tar.gz";
    flake-parts.url = "github:hercules-ci/flake-parts";
    flake-parts.inputs.nixpkgs-lib.follows = "nixpkgs";
  };

  outputs =
    { flake-parts, ... }@inputs:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      perSystem =
        {
          pkgs,
          config,
          lib,
          ...
        }:
        let
          ocaml = pkgs.ocaml-ng.ocamlPackages_5_5;
          common = {
            pname = "antithesis";
            version = "dev";
            outputs = [ "out" ];
            src = lib.fileset.toSource {
              root = ./.;
              fileset = lib.fileset.unions [
                ./dune-project
                ./antithesis.opam
                ./antithesis.opam.template
                ./ppx_antithesis.opam
                ./ppx_antithesis.opam.template
                ./src
                ./format
                ./ppx
                ./test
                ./README.md
                ./LICENSE
              ];
            };
          };
          workspace = ocaml.buildDunePackage (
            common
            // {
              pname = "antithesis-sdk-ocaml";
              dunePackages = [
                "antithesis"
                "ppx_antithesis"
              ];
              propagatedBuildInputs = with ocaml; [
                ppxlib
                yojson
                ppx_yojson_conv_lib
                jsonaf
                sexplib0
              ];
            }
          );
          testDeps = with ocaml; [
            ppx_expect
            ppx_sexp_conv
            ppx_yojson_conv
            core
            ppx_jane
            ppx_jsonaf_conv
          ];

          minimal = pkgs.ocaml-ng.ocamlPackages_5_1.buildDunePackage common;

          test = workspace.overrideAttrs (old: {
            buildInputs = (old.buildInputs or [ ]) ++ testDeps;
            doCheck = true;
            checkPhase = "dune runtest -j $NIX_BUILD_CORES";
          });
          doc = workspace.overrideAttrs (old: {
            nativeBuildInputs = old.nativeBuildInputs ++ [ ocaml.odoc ];
            buildPhase = "dune build -j $NIX_BUILD_CORES @doc";
            installPhase = "cp -r _build/default/_doc/_html $out";
          });
        in
        {
          packages = {
            default = workspace;
            inherit doc;
          };

          checks = {
            inherit minimal test;
          }
          // lib.mapAttrs' (k: lib.nameValuePair "package.${k}") config.packages
          // lib.mapAttrs' (k: lib.nameValuePair "devShells.${k}") config.devShells;

          devShells.default = pkgs.mkShell {
            inputsFrom = [ config.packages.default ];
            packages = [
              pkgs.nixfmt
              pkgs.opam
            ]
            ++ testDeps
            ++ (with ocaml; [
              ocaml-lsp
              ocamlformat_0_29_0
              odoc
            ]);
          };
        };
    };
}
