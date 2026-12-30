{
  description = "Frontend for T3 Code agent threads";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    keg = {
      url = "github:conao3/keg.el";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    elsmith = {
      url = "github:conao3/rust-elsmith";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    t3wire = {
      url = "github:conao3/rust-t3wire";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-parts.follows = "flake-parts";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    vow = {
      url = "github:conao3/vow.el";
      flake = false;
    };
  };

  outputs =
    inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];

      imports = [ inputs.treefmt-nix.flakeModule ];

      perSystem =
        { pkgs, system, ... }:
        let
          emacs = pkgs.emacs31;
          t3wire = inputs.t3wire.packages.${system}.default.overrideAttrs { doCheck = false; };
          elispSrc =
            src:
            pkgs.lib.cleanSourceWith {
              inherit src;
              filter =
                path: type:
                let
                  name = baseNameOf path;
                in
                type != "directory"
                && !pkgs.lib.hasPrefix "." name
                && !pkgs.lib.hasSuffix "-autoloads.el" name
                && (pkgs.lib.hasSuffix ".el" name || name == "LICENSE");
            };
          vow = emacs.pkgs.trivialBuild {
            pname = "vow";
            version = inputs.vow.shortRev;
            src = elispSrc inputs.vow;
          };
          pkg = emacs.pkgs.trivialBuild {
            pname = "t3-agent";
            version = "0.0.1";
            src = elispSrc ./.;
            packageRequires = [ vow ];
          };
          emacsWithPackage = emacs.pkgs.withPackages (_: [ pkg ]);
        in
        {
          checks.default = pkg;

          packages.default = pkgs.writeShellApplication {
            name = "t3-agent";
            runtimeInputs = [ t3wire ];
            text = ''exec ${emacsWithPackage}/bin/emacs -Q --eval "(progn (require 't3-agent) (t3-agent))" "$@"'';
          };

          devShells.default = pkgs.mkShell {
            packages = [
              emacs
              pkgs.gnumake
              pkgs.jq
              t3wire
              inputs.keg.packages.${system}.default
              (inputs.elsmith.packages.${system}.default.overrideAttrs { doCheck = false; })
            ];
          };

          treefmt.programs.nixfmt.enable = true;
        };
    };
}
