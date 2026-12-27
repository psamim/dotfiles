{
  config,
  pkgs,
  lib,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";
in {
  programs.yazi = {
    enable = true;
    # manage zshrc via a symlinked dotfile, so leave these off.
    enableZshIntegration = false;
    enableBashIntegration = false;
  };

  xdg.configFile."yazi" = {
    source = mkLink "yazi";
    force = true;
  };

  home.activation.installYaziPackages = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [pkgs.yazi pkgs.git pkgs.coreutils]}:$PATH"
    if command -v ya >/dev/null 2>&1 && [ -f "$HOME/.config/yazi/package.toml" ]; then
      (cd "$HOME/.config/yazi" && ya pkg install) || true
    fi
  '';
}
