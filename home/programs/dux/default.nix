{ config, lib, pkgs, ... }:

{
  imports = [ ./neovim-title.nix ];

  home.packages = with pkgs; [
    amdgpu_top # required by amdGpuMonitor
    evtest # required by screenkey
    gpu-screen-recorder # required by quickCapture for gpu support
    libinput # required by screenkey
    udisks2 # required by usbManager
    wf-recorder # required by quickCapture for standard recording
  ];

  programs.sunix-dux-island.enable = true;

  # programs.dux-shell soon...
  programs.dank-material-shell = {
    enable = true;
    managePluginSettings = true;
    plugins = {
      amdGpuMonitor.enable = true;
      emojiPicker.enable = true;
      nowPlaying.src = ./plugins/now-playing;
      quickCapture.enable = true;
      screenkey = {
        enable = true;
        settings.visualizerEnabled = false;
      };
      smartTimer.enable = true;
      usbManager.enable = true;
    };
    systemd = {
      enable = true;
      restartIfChanged = true;
    };
  };

  xdg.configFile."dms/settings.json".source =
    config.dotfiles.make ./settings.json;

  # dms://theme/install/catppuccin?flavor=mocha&accent=mauve
  xdg.configFile."dms/themes/catppuccin" = {
    source = pkgs.sources.dux-catppuccin;
    recursive = true;
  };

  # USB Manager 1.2.0 still resolves helpers under dux's old config directory
  xdg.configFile."dms/plugins/usbManager".source = lib.mkForce (
    config.programs.dank-material-shell.plugins.usbManager.src.overrideAttrs (old: {
      installPhase = old.installPhase + ''
        substituteInPlace "$out/USBManagerService.qml" \
          --replace-fail '.config/DankMaterialShell/plugins' '.config/dms/plugins'
      '';
    })
  );
}
