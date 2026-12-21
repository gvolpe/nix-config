{ pkgs, ... }:

let
  customFonts = with (pkgs.nerd-fonts); [
    jetbrains-mono
    iosevka
  ];

  myfonts = pkgs.callPackage fonts/default.nix { inherit pkgs; };
in
{
  # CVE: https://discourse.nixos.org/t/newly-announced-vulnerabilities-in-cups/52771
  systemd.services.cups-browsed.enable = false;

  networking = {
    extraHosts = pkgs.sxm.hosts.extra or "";

    # Enables wireless support and openvpn via network manager.
    networkmanager = {
      enable = true;
      plugins = with pkgs; [
        networkmanager-openvpn
        networkmanager-openconnect
      ];
    };

    # The global useDHCP flag is deprecated, therefore explicitly set to false here.
    # Per-interface useDHCP will be mandatory in the future, so this generated config
    # replicates the default behaviour.
    useDHCP = false;
  };

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";

  # Select internationalisation properties.
  i18n.defaultLocale = "en_US.UTF-8";

  # Set your time zone.
  time.timeZone = "Europe/Warsaw";

  # List packages installed in system profile
  environment.systemPackages = with pkgs; [
    firejail
    vim
    wget
  ];

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  # programs.mtr.enable = true;
  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
  };

  networking.firewall = {
    enable = true;
    # allow ssh only through tailscale and from the LAN
    interfaces.tailscale0.allowedTCPPorts = [ 22 ];
    extraCommands = ''
      iptables -A nixos-fw -p tcp -s 192.168.1.0/24 --dport 22 -j nixos-fw-accept
    '';
  };

  # Enable Docker support
  virtualisation = {
    docker = {
      enable = true;
      autoPrune = {
        enable = true;
        dates = "weekly";
      };
      daemon.settings = {
        bip = "169.254.0.1/16";
      };
    };
  };

  users.extraGroups.vboxusers.members = [ "gvolpe" ];

  security.rtkit.enable = true;

  # Scanner backend (not using this for now)
  hardware.sane = {
    enable = false;
    extraBackends = with pkgs; [
      epkowa
      sane-airscan
    ];
  };

  services = {
    # Network scanners
    avahi = {
      enable = true;
      nssmdns4 = true;
    };

    # Mount MTP devices
    gvfs.enable = true;

    # Enable the OpenSSH daemon.
    openssh = {
      enable = true;
      openFirewall = false;
      allowSFTP = true;
    };

    # Yubikey smart card mode (CCID)
    pcscd.enable = true;

    udev.packages = with pkgs; [
      bazecor # Dygma Defy keyboard udev rules for non-root modifications
      yubikey-personalization # Yubikey OTP mode (udev)
    ];

    # SSH daemon.
    sshd.enable = true;

    # Enable CUPS to print documents.
    printing = {
      enable = true;
      drivers = [ pkgs.epson-escpr2 ];
    };
  };

  # Making fonts accessible to applications.
  fonts.packages = with pkgs; [
    font-awesome
    myfonts.flags-world-color
    myfonts.icomoon-feather
  ] ++ customFonts;

  programs.fish.enable = true;

  # command-not-found is channel-oriented; Home Manager uses nix-index-fork instead.
  programs.command-not-found.enable = false;

  # airdrop alt
  programs.localsend = {
    enable = true;
    openFirewall = true;
  };

  # Diff report
  system.activationScripts.diff = ''
    BLUE="\e[34m"
    CLEAR="\e[0m"

    if [[ -e /run/current-system ]]; then
      echo -e "$BLUE   $CLEAR System Diff Report $BLUE   $CLEAR"
      ${pkgs.dix}/bin/dix diff /run/current-system "$systemConfig"
      echo -e "$BLUE                $CLEAR"
    fi
  '';

  # Define a user account. Don't forget to set a password with ‘passwd’.
  users.users.gvolpe = {
    isNormalUser = true;
    initialPassword = "test";
    # wheel for 'sudo', uucp for bazecor to access ttyAMC0 (keyboard firmware updates)
    extraGroups = [ "docker" "networkmanager" "wheel" "scanner" "libvirtd" "lp" "uucp" ];
    shell = pkgs.fish;
  };

  security = {
    # Yubikey login & sudo
    pam.yubico = {
      enable = true;
      debug = false;
      mode = "challenge-response";
    };

    # Sudo custom prompt message
    sudo.configFile = ''
      Defaults lecture=always
      Defaults lecture_file=${misc/groot.txt}
    '';
  };

  # Nix daemon config
  nix = {
    # Automate garbage collection
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 7d";
    };

    # Flakes settings
    package = pkgs.nixVersions.latest;

    settings = {
      # Automate `nix store --optimise`
      auto-optimise-store = true;

      # Required by Cachix to be used as non-root user
      trusted-users = [ "root" "gvolpe" ];

      experimental-features = [ "nix-command" "flakes" "ca-derivations" ];
      warn-dirty = false;

      # Binary caches
      substituters = [
        "https://cache.nixos.org"
        "https://gvolpe-nixos.cachix.org"
      ];
      trusted-public-keys = [
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
        "gvolpe-nixos.cachix.org-1:0MPlBIMwYmrNqoEaYTox15Ds2t1+3R+6Ycj0hZWMcL0="
      ];

      # Avoid unwanted garbage collection when using nix-direnv
      keep-outputs = true;
      keep-derivations = true;
    };
  };
}
