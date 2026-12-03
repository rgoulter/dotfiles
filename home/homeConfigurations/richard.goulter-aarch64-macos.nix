# Home configuration for richard.goulter on aarch64-macos.
{
  inputs,
  self,
}: let
  system = "aarch64-darwin";
  pkgs = inputs.nixpkgs.legacyPackages.${system};
in
  inputs.home-manager.lib.homeManagerConfiguration {
    inherit pkgs;

    modules = [
      self.homeManagerModules.dotfiles
      {
        home = {
          username = "richard.goulter";
          homeDirectory = "/Users/richard.goulter";
          stateVersion = "22.05";
        };
        programs.home-manager.enable = true;
      }
    ];
  }
