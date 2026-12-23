{ lib, ... }:

{
  # apply after other integrations (including SUNix) select and patch the package.
  options.programs.dank-material-shell.package = lib.mkOption {
    apply = package: package.overrideAttrs (old: {
      postInstall = (old.postInstall or "") + ''
        patch --directory="$out/share/quickshell/dms" -p1 < ${./neovim-title.patch}
      '';
    });
  };
}
