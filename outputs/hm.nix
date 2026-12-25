{ extraHomeConfig ? { }, inputs, pkgs, ... }:

let
  modules' = [
    inputs.agenix.homeManagerModules.default
    inputs.dots.homeModules.default
    inputs.nix-index.homeModules.default
    (import ../home/secrets)
    { nix.registry.nixpkgs.flake = inputs.nixpkgs; }
    extraHomeConfig
  ];

  mkHome = { hidpi, mods ? [ ], mut ? false }:
    inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = modules' ++ mods ++ [
        (import ../home/dotfiles.nix { mutable = mut; })
        { hidpi.enable = hidpi; }
      ];
    };

  mkNiriHome = { hidpi, modules ? [ ], mut ? false }: mkHome {
    inherit hidpi mut;
    mods = modules ++ [
      inputs.dux.homeModules.dank-material-shell
      inputs.duxkie.homeModules.default
      inputs.dux-plugin-registry.homeModules.default
      inputs.sunix.homeModules.default
      inputs.sunix-dux-island.homeModules.default
      ../home/wm/niri
    ];
  };
in
{
  niri = mkNiriHome { hidpi = true; mut = false; };

  niri-desktop = mkNiriHome {
    hidpi = true;
    mut = true;
    modules = [
      {
        programs.ssh.settings."*" = {
          IdentityFile = "~/.ssh/id_ed25519_aorus_2027";
          IdentitiesOnly = true;
        };
      }
    ];
  };

  niri-laptop = mkNiriHome { hidpi = false; mut = true; };
}
