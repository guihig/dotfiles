# DO-NOT-EDIT. This file was auto-generated using github:denful/flake-file.
# Use `nix run .#write-flake` to regenerate it.
{
  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (inputs.import-tree ./modules);

  inputs = {
    awesome-wm-widgets = {
      url = "github:streetturtle/awesome-wm-widgets";
      flake = false;
    };
    bling = {
      url = "github:BlingCorp/bling";
      flake = false;
    };
    color = {
      url = "github:andOrlando/color";
      flake = false;
    };
    expert.url = "github:elixir-lang/expert/v0.2";
    flake-file.url = "github:denful/flake-file";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    hyprland.url = "github:hyprwm/Hyprland";
    hyprland-plugins = {
      url = "github:hyprwm/hyprland-plugins";
      inputs.hyprland.follows = "hyprland";
    };
    import-tree.url = "github:vic/import-tree";
    lain = {
      url = "github:lcpz/lain";
      flake = false;
    };
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.05";
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixos-unstable";
    ns-flake = {
      url = "github:gvolpe/niri-scratchpad";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    puffin = {
      url = "github:LuizFerK/puffin";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    rubato = {
      url = "github:andOrlando/rubato";
      flake = false;
    };
    sops-nix.url = "github:mic92/sops-nix";
    tsm-app = {
      url = "github:exceptionptr/tsm-app-linux";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };
}
