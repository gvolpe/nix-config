{ config, lib, pkgs, ... }:

let
  inherit (config) dotfiles;

  nerdFonts = with (pkgs.nerd-fonts); [
    jetbrains-mono
    iosevka
  ];

  nemo-ext = pkgs.nemo-with-extensions.override {
    extensions = with pkgs; [
      nemo-fileroller # compress / extract functions in context menu (included by default)
      nemo-preview # quick file preview
    ];
  };

  fontPkgs = with pkgs; [
    font-awesome # awesome fonts
    material-design-icons # fonts with glyphs
  ] ++ nerdFonts;

  audioPkgs = with pkgs; [
    glava # audio visualizer
    paprefs # pulseaudio preferences
    pasystray # pulseaudio systray
    pavucontrol # pulseaudio volume control
    pear-desktop # youtube music with mpris support
    playerctl # music player controller
    pulsemixer # pulseaudio mixer
    reaper # digital audio workstation (daw)
  ];

  videoPkgs = with pkgs.video-scripts; [
    compression # compress video
    recording # record video
    trimming # trim video
    extractFrame # extract video frame as image
  ];

  packages = with pkgs; [
    bitwarden-desktop # password manager
    brightnessctl # control laptop display brightness
    diskonaut-ng # disk space manager tui
    dix # diffing
    dnix # determinate nix binary with flake schemas support
    latchshot # screenshots
    loupe # image viewer
    grim # screenshots
    grimblast # screenshot program from hyprland
    handy # speech to text
    hyprlax # dynamic wallpapers
    hyprlax-toggle # toggle animated wallpaper
    kooha # screencast recorder
    libnotify # notifications
    mpvpaper # video as wallpapers
    mpvpaper-toggle # toggle video wallpaper
    nemo-ext # file manager with extensions
    networkmanagerapplet # network manager systray app
    nfsm # niri fullscreen manager daemon
    nfsm-cli # niri fullscreen manager client
    niri-scratchpad # niri scratchpad support
    nix-graph # tui for nix dependency graphs
    nsticky # niri sticky windows support
    pv # pipe viewer
    satty-shot # screenshots
    skwd-wall # fancy wallpaper engine
    snitch # inspect network connections
    syncrain # matrix-like rain effects with NixOS logo
    tack # nix pins/locks management with flakes support
    waypipe # network transparency for wayland
    wl-clipboard # clipboard support
    wooz # zoom / magnifier utility
  ] ++ fontPkgs ++ audioPkgs ++ videoPkgs;

  genConfigFile = name:
    dotfiles.make ./config/${name}.kdl;

  includeConfig =
    lib.lists.forEach
      [ "animations" "binds" "edp" "hdmi" "input" "layers" "layout" "misc" "windows" "workspaces" ]
      (n: { xdg.configFile."niri/config/${n}.kdl".source = genConfigFile n; });
in
{
  fonts.fontconfig.enable = true;

  home = {
    inherit packages;
    sessionVariables = {
      ELECTRON_OZONE_PLATFORM_HINT = "auto";
      MOZ_ENABLE_WAYLAND = 1;
      NIXOS_OZONE_WL = 1;
      SHELL = "${lib.exe pkgs.fish}";
    };
    stateVersion = "23.05";
  };

  imports = includeConfig ++ [
    ./animations
    ../../shared
    ../../programs/atuin
    ../../programs/cava
    ../../programs/fuzzel
    ../../programs/gram
    ../../programs/helium
    ../../programs/jujutsu
    ../../programs/kitty
    ../../programs/sunix
    ../../programs/waybar
    ../../programs/waypaper
    ../../programs/wlogout
    ../../programs/wl-party
    ../../programs/yazi
    ../../services/swayidle
    ../../services/swaync
    ../../services/vicinae
    ./systemd.nix
  ];

  services.polkit-gnome.enable = true;

  software.defaults.enable = true;

  # e.g. for slack, etc
  xdg.configFile."electron-flags.conf".text = ''
    --enable-features=UseOzonePlatform
    --ozone-platform=wayland
  '';

  xdg.configFile."niri/config.kdl".source = dotfiles.make ./config.kdl;
  xdg.configFile."niri/config/output.kdl".text = config.hidpi.niri.output;

  xdg.portal = {
    config = {
      common = {
        default = [ "gtk" "gnome" ];
      };
      niri = {
        default = [ "gtk" "gnome" ];
      };
    };
    enable = true;
    extraPortals = with pkgs; [
      xdg-desktop-portal-gtk
      xdg-desktop-portal-gnome
    ];
    xdgOpenUsePortal = true;
  };
}
