{
  config,
  pkgs,
  lib,
  inputs,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";

  isLinux = pkgs.stdenv.hostPlatform.isLinux;
  hasNixGL = inputs ? nixgl;
  nixGLIntel =
    if hasNixGL
    then inputs.nixgl.packages.${pkgs.stdenv.hostPlatform.system}.nixGLIntel
    else null;

  # The Nix-built ghostty needs
  # a GL/EGL bridge to the host GPU. nixGLIntel provides that. Wrap so a plain
  # `ghostty` works from the shell/desktop.
  ghosttyPkg =
    if isLinux && hasNixGL
    then
      pkgs.symlinkJoin {
        name = "ghostty-nixgl";
        paths = [pkgs.ghostty];
        nativeBuildInputs = [pkgs.makeWrapper];
        postBuild = ''
          rm -f $out/bin/ghostty
          makeWrapper ${nixGLIntel}/bin/nixGLIntel $out/bin/ghostty \
            --add-flags ${lib.escapeShellArg "${pkgs.ghostty}/bin/ghostty"}
        '';
      }
    else pkgs.ghostty;
in {
  home.packages =
    [
      ghosttyPkg
    ]
    ++ lib.optionals (isLinux && hasNixGL) [
      nixGLIntel
    ]
    ++ lib.optionals isLinux [
      pkgs.nerd-fonts.iosevka
      pkgs.fontconfig
    ];

  xdg.configFile."ghostty/config".source = mkLink "ghostty/config";
  xdg.configFile."ghostty/shaders".source = mkLink "ghostty/shaders";

  # Export Ghostty to the host application menu, similar to Emacs.
  home.activation.exportGhosttyDesktop = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [pkgs.coreutils pkgs.gnused pkgs.gnugrep pkgs.findutils]}:/usr/bin:/bin:$PATH"
    if command -v distrobox-export >/dev/null 2>&1 && [ -f "${ghosttyPkg}/share/applications/com.mitchellh.ghostty.desktop" ]; then
      distrobox-export --app "${ghosttyPkg}/share/applications/com.mitchellh.ghostty.desktop" --export-label " (nix)" || true
    fi
  '';
}
