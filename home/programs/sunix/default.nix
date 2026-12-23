{ pkgs, ... }:

{
  programs.sunix = {
    enable = true;
    settings = {
      dixBinary = "${pkgs.dix}/bin/dix";
      enableBuildPlans = true;
      flakes = {
        dir = "$HOME/workspace/sxm-flake";
        home = "niri-desktop";
        nixos = "aorus";
      };
      nixpkgs = {
        input = "nix-config/nixpkgs";
        override = "tack";
        url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";
      };
      style.theme = "dux";
    };
  };
}
