{ config, lib, ... }:

let
  cfg = config.programs.dank-material-shell;
in
{
  options.programs.dank-material-shell = {
    themes = lib.mkOption {
      type = lib.types.attrsOf lib.types.path;
      default = { };
      example = lib.literalExpression ''{
        catppuccin = pkgs.themes.dux-catppuccin;
      }'';
      description = ''
        Theme source directories to link under
        {file}`$XDG_CONFIG_HOME/dms/themes`. Each attribute name determines
        the theme's directory name.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    xdg.configFile = lib.mapAttrs' (name: source:
      lib.nameValuePair "dms/themes/${name}" {
        inherit source;
        recursive = true;
      }
    ) cfg.themes;
  };
}
