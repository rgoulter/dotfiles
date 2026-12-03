# Home configuration for rgoulter on x86_64-linux.
{
  inputs,
  self,
}: let
  system = "x86_64-linux";
  pkgs = inputs.nixpkgs.legacyPackages.${system};
in
  inputs.home-manager.lib.homeManagerConfiguration {
    inherit pkgs;

    modules = [
      self.homeManagerModules.dotfiles
      {
        home = {
          username = "rgoulter";
          homeDirectory = "/home/rgoulter";
          stateVersion = "22.05";
        };
        programs.home-manager.enable = true;
      }
    ];
  }
