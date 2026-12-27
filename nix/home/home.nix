{
  config,
  pkgs,
  lib,
  username,
  homeDirectory,
  dotfilesDir,
  ...
}: let
  # Standalone fontconfig config for Nix-built apps: on non-NixOS there is no
  # /etc/fonts/fonts.conf for Nix's fontconfig to load by default. Include
  # standard FHS host font directories as well as fonts from the HM profile.
  fontconfigFile = pkgs.makeFontsConf {
    fontDirectories = [
      "${config.home.profileDirectory}/share/fonts"
      "/usr/share/fonts"
      "/usr/local/share/fonts"
      "/usr/share/X11/fonts"
    ];
  };

  # Merge icons from every package in home.packages into one store tree.
  # hicolor-icon-theme supplies hicolor/index.theme, which desktop icon
  # loaders (notably KDE's) need to discover icons under ~/.local/share/icons.
  iconsEnv = pkgs.buildEnv {
    name = "home-icons";
    paths = [pkgs.hicolor-icon-theme] ++ config.home.packages;
    pathsToLink = ["/share/icons"];
    ignoreCollisions = true;
  };

  sourceHmVars = ''
    if [ -f "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh" ]; then
      . "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh"
    fi
  '';
in {
  imports = [
    ./modules/nvim.nix
    ./modules/ghostty.nix
    ./modules/zsh.nix
    ./modules/yazi.nix
    ./modules/tmux.nix
    ./modules/lazygit.nix
    ./modules/git.nix
    ./modules/emacs.nix
    ./modules/syncthing.nix
  ];

  home.username = username;
  home.homeDirectory = homeDirectory;

  # Bump this only when making breaking state changes.
  # See: https://nix-community.github.io/home-manager/options.xhtml#opt-home.stateVersion
  home.stateVersion = "25.11";

  programs.home-manager.enable = true;
  xdg.enable = true;

  # Fontconfig: include host font dirs and user Nix fonts.
  fonts.fontconfig.enable = true;

  # Make zsh the default shell and give all Nix apps a working fontconfig.
  home.sessionVariables = {
    SHELL = "${pkgs.zsh}/bin/zsh";
    FONTCONFIG_FILE = "${fontconfigFile}";
  };

  # Standalone Home Manager on non-NixOS doesn't source hm-session-vars.sh in
  # login shells; do it for bash (.bash_profile takes precedence over .profile)
  # and zsh so GUI apps launched from the desktop session inherit
  # FONTCONFIG_FILE and other HM session variables.
  home.file.".profile".text = sourceHmVars;
  home.file.".zprofile".text = sourceHmVars;
  home.file.".bash_profile" = {
    text = ''
      if [ -f "$HOME/.bashrc" ]; then . "$HOME/.bashrc"; fi
      if [ -f "$HOME/.nix-profile/etc/profile.d/nix.sh" ]; then
        . "$HOME/.nix-profile/etc/profile.d/nix.sh"
      elif [ -f "/nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh" ]; then
        . "/nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh"
      fi
      ${sourceHmVars}
    '';
    force = true;
  };

  home.packages = with pkgs; [
    git
    curl
    unzip
    opencode
    hledger
    bat
  ];

  # Desktop environments may only scan ~/.local/share/icons and not the Nix
  # profile's XDG data dirs, so expose package icons there.
  home.activation.exportNixIcons = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [pkgs.coreutils pkgs.findutils]}:$PATH"
    iconSrc="${iconsEnv}/share/icons/hicolor"
    if [ -d "$iconSrc" ]; then
      mkdir -p "$HOME/.local/share/icons/hicolor"
      chmod -R u+w "$HOME/.local/share/icons/hicolor"
      find "$HOME/.local/share/icons/hicolor" -xtype l -delete
      cp -rLf "$iconSrc/." "$HOME/.local/share/icons/hicolor/"
      chmod -R u+w "$HOME/.local/share/icons/hicolor"
    fi
  '';

  # Refresh fontconfig cache after Home Manager updates packages/fonts.
  home.activation.refreshFontCache = lib.hm.dag.entryAfter ["installPackages"] ''
    export PATH="${lib.makeBinPath [pkgs.fontconfig pkgs.coreutils]}:$PATH"
    export FONTCONFIG_FILE="${fontconfigFile}"
    fc-cache -f >/dev/null 2>&1 || true
  '';

  # Refresh host desktop/icon caches after linking native desktop entries and
  # exporting icons. Commands absent on a given distribution are skipped.
  home.activation.refreshHostDesktopCaches = lib.hm.dag.entryAfter ["exportNixIcons"] ''
    export PATH="${lib.makeBinPath [pkgs.coreutils]}:$PATH"
    if command -v gtk-update-icon-cache >/dev/null 2>&1; then
      gtk-update-icon-cache -f "$HOME/.local/share/icons/hicolor" >/dev/null 2>&1 || true
    fi
    if command -v update-desktop-database >/dev/null 2>&1; then
      update-desktop-database "$HOME/.local/share/applications" >/dev/null 2>&1 || true
    fi
    # KDE/Plasma-specific: refresh its service cache and notify running icon
    # loaders. This is a no-op on desktops that don't provide these commands.
    if command -v kbuildsycoca6 >/dev/null 2>&1; then
      kbuildsycoca6 --noincremental >/dev/null 2>&1 || true
    fi
    if command -v gdbus >/dev/null 2>&1 && [ -n "''${DBUS_SESSION_BUS_ADDRESS:-}" ]; then
      gdbus emit --session --object-path /KIconLoader \
        --signal org.kde.KIconLoader.iconChanged 0 >/dev/null 2>&1 || true
    fi
  '';
}
