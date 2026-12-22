{ config, lib, pkgs, ... }:

{
  home = {
    packages = [ pkgs.helium ];
    sessionVariables.BROWSER = "${lib.exe pkgs.helium}";
  };

  programs.helium-sync = {
    enable = true;
    settings = {
      configDir = "${config.xdg.configHome}/net.imput.helium";
      profile.name = "gvolpe";
      sync = {
        directory = "${config.home.homeDirectory}/workspace/helium-sync";
        enableGitOps = true;
      };
    };
  };

  xdg.mimeApps = {
    defaultApplications = {
      "application/x-extension-htm" = "helium-browser.desktop";
      "application/x-extension-html" = "helium-browser.desktop";
      "application/x-extension-shtml" = "helium-browser.desktop";
      "application/x-extension-xht" = "helium-browser.desktop";
      "application/x-extension-xhtml" = "helium-browser.desktop";
      "application/xhtml+xml" = "helium-browser.desktop";
      "text/html" = "helium-browser.desktop";
      "text/xml" = "helium-browser.desktop";
      "x-scheme-handler/chrome" = "helium-browser.desktop";
      "x-scheme-handler/http" = "helium-browser.desktop";
      "x-scheme-handler/https" = "helium-browser.desktop";
    } // # unrelated to helium, needs a refactor
    {
      "inode/directory" = "nemo.desktop";
      "x-scheme-handler/file" = "nemo.desktop";
      "x-scheme-handler/sftp" = "nemo.desktop";
      "application/pdf" = "org.pwmt.zathura-pdf-mupdf.desktop";
      "image/jpeg" = "org.gnome.Loupe.desktop";
      "image/png" = "org.gnome.Loupe.desktop";
      "x-scheme-handler/tg" = "org.telegram.desktop.desktop";
      "x-scheme-handler/tonsite" = "org.telegram.desktop.desktop";
    };

    enable = true;
  };
}
