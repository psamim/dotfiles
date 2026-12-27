{
  config,
  pkgs,
  lib,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";
in {
  # Don't use programs.lazygit.settings here because we want the repo's config.yml
  # as the source of truth (and HM's lazygit module also writes that same path).
  home.packages = with pkgs; [
    lazygit
    delta # used by lazygit pager config
  ];

  xdg.configFile."lazygit/config.yml" = {
    source = mkLink "lazygit/config.yml";
    force = true;
  };
}
