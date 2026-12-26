{ config, pkgs, ... }:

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
      duxkie = {
        enable = true;
        src = "${config.services.duxkie.pluginPackage}/share/duxkie";
      };
      emojiPicker.enable = true;
      nowPlaying.src = ./plugins/now-playing;
      quickCapture.enable = true;
      screenkey = {
        enable = true;
        settings.visualizerEnabled = false;
      };
      smartTimer.enable = true;
    };
    systemd = {
      enable = true;
      restartIfChanged = true;
    };
    themes = {
      inherit (pkgs.dux-themes) astralJourney catppuccin;
    };
  };

  services.duxkie = {
    enable = true;
    installPlugin = false;
    settings = {
      automount = true;
      mountAtStartup = true;
      notifications = false;
    };
  };

  xdg.configFile."dms/settings.json".source =
    config.dotfiles.make ./settings.json;
}
