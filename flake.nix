{
  description = "rgoulter's Home Manager configuration";

  inputs = {
    devenv-root = {
      url = "file+file:///dev/null";
      flake = false;
    };
    devenv.url = "github:cachix/devenv";
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    flake-parts.url = "github:hercules-ci/flake-parts";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    systems.url = "github:nix-systems/default";
    treefmt-nix.url = "github:numtide/treefmt-nix";
  };

  outputs = inputs @ {
    self,
    devenv-root,
    devenv,
    flake-parts,
    home-manager,
    nixpkgs,
    systems,
    treefmt-nix,
    ...
  }:
    flake-parts.lib.mkFlake {inherit inputs;} {
      systems = import systems;

      imports = [
        devenv.flakeModule
        treefmt-nix.flakeModule
      ];

      flake = {
        homeConfigurations = {
          "richard.goulter-aarch64-macos" = import ./home/homeConfigurations/richard.goulter-aarch64-macos.nix {inherit inputs self;};
          "richardgoulter-x86_64-darwin" = import ./home/homeConfigurations/richardgoulter-x86_64-darwin.nix {inherit inputs self;};
          "rgoulter-x86_64-linux" = import ./home/homeConfigurations/rgoulter-x86_64-linux.nix {inherit inputs self;};
          "richardgoulter-x86_64-macos" = self.homeConfigurations.richardgoulter-x86_64-darwin;
        };

        lib = {
          configSymlinks = import ./home/lib/configSymlinks.nix;
        };

        homeManagerModules = {
          default = self.homeManagerModules.dotfiles;
          dotfiles = import ./home;
        };

        # Alias for flakes (e.g. my-nixos-config) that import this as a NixOS module.
        nixosModules = {
          default = self.homeManagerModules.dotfiles;
          dotfiles = import ./home;
        };
      };

      perSystem = {
        config,
        pkgs,
        system,
        ...
      }: let
        checkElispParens = pkgs.writeShellApplication {
          name = "check-elisp-parens";
          runtimeInputs = [pkgs.emacs];
          text = builtins.readFile ./scripts/check-elisp-parens.sh;
        };
      in {
        packages = {
          home-manager = home-manager.packages.${system}.default;
          default = config.treefmt.build.wrapper;
        };

        devenv.shells.default = {pkgs, ...}: {
          devenv.root = let
            devenvRootFileContent = builtins.readFile devenv-root.outPath;
          in
            if devenvRootFileContent != ""
            then devenvRootFileContent
            else builtins.toString self;

          # https://github.com/cachix/devenv/issues/528
          containers = pkgs.lib.mkForce {};

          packages = [
            # add treefmt using flake-parts per-system config
            config.treefmt.build.wrapper
            pkgs.actionlint
            pkgs.shellcheck
          ];

          git-hooks.hooks.treefmt = {
            enable = false;
            package = config.treefmt.build.wrapper;
          };

          git-hooks.hooks.emacs-lisp-parens = {
            enable = false;
            name = "emacs-lisp-parens";
            entry = pkgs.lib.getExe checkElispParens;
            files = "\\.el$";
          };

          languages = {
            nix.enable = true;
            shell.enable = true;
          };
        };

        treefmt = import ./treefmt.nix;
      };
    };
}
