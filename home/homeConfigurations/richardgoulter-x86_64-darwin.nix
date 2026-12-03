# Home configuration for richardgoulter on x86_64-darwin.
{
  inputs,
  self,
}: let
  system = "x86_64-darwin";
  pkgs = inputs.nixpkgs.legacyPackages.${system};
in
  inputs.home-manager.lib.homeManagerConfiguration {
    inherit pkgs;

    modules = [
      self.homeManagerModules.dotfiles
      {
        home = {
          username = "richardgoulter";
          homeDirectory = "/Users/richardgoulter";
          stateVersion = "22.05";
        };
        programs.home-manager.enable = true;
      }
    ];
  }
