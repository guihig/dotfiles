# Puffin: PostgreSQL GUI client.
# https://github.com/LuizFerK/puffin
{self, ...}: {
  flake-file.inputs = {
    puffin = {
      url = "github:LuizFerK/puffin";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  flake.modules.homeManager.puffin = {pkgs, ...}: {
    home.packages = [
      self.inputs.puffin.packages.${pkgs.stdenv.hostPlatform.system}.default
    ];
  };

  flake.modules.nixos.puffin = {
    home-manager.sharedModules = [
      self.modules.homeManager.puffin
    ];
  };
}
