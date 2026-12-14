{
  description = "Antithesis OCaml SDK";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixpkgs-unstable/nixexprs.tar.zst";
    flake-compat.url = "https://flakehub.com/f/edolstra/flake-compat/1.tar.gz";
    flakelight.url = "github:nix-community/flakelight";
    flakelight.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    { flakelight, ... }@inputs:
    flakelight ./. {
      inherit inputs;
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      pname = "antithesis-sdk-ocaml";
      flakelight.builtinFormatters = false;

      withOverlays = [
        (
          final: prev:
          let
            ocaml = final.ocaml-ng.ocamlPackages_5_5;
            common = {
              pname = "antithesis";
              version = "dev";
              outputs = [ "out" ];
              src = final.lib.fileset.toSource {
                root = ./.;
                fileset = final.lib.fileset.unions [
                  ./dune-project
                  ./antithesis.opam
                  ./ppx_antithesis.opam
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
          in
          {
            antithesisBuilds = {
              inherit workspace testDeps;
              minimal = final.ocaml-ng.ocamlPackages_5_1.buildDunePackage common;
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
            };
          }
        )
      ];

      packages = {
        default = pkgs: pkgs.antithesisBuilds.workspace;
        doc = pkgs: pkgs.antithesisBuilds.doc;
      };

      checks = pkgs: {
        inherit (pkgs.antithesisBuilds) minimal test;
      };

      devShell.packages =
        pkgs:
        [
          pkgs.nixfmt
          pkgs.opam
        ]
        ++ pkgs.antithesisBuilds.testDeps
        ++ (with pkgs.ocaml-ng.ocamlPackages_5_5; [
          ocaml-lsp
          ocamlformat_0_29_0
          odoc
        ]);
    };
}
