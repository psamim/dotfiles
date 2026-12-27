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

  # The Nix-built ghostty needs a GL/EGL bridge to the host GPU on non-NixOS
  # Linux distributions. nixGLIntel provides that. Wrap so a plain `ghostty`
  # works from the shell and the desktop entry.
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

  # The desktop environment does not include ~/.nix-profile/bin in PATH, so
  # invoke Ghostty by absolute store path in the native desktop entry.
  ghosttyDesktopFile = pkgs.runCommand "ghostty.desktop" {} ''
    mkdir -p $out/share/applications
    cp ${ghosttyPkg}/share/applications/com.mitchellh.ghostty.desktop $out/share/applications/com.mitchellh.ghostty.desktop
    substituteInPlace $out/share/applications/com.mitchellh.ghostty.desktop \
      --replace-fail 'Exec=ghostty' 'Exec=${ghosttyPkg}/bin/ghostty' \
      --replace-fail 'DBusActivatable=true' 'DBusActivatable=false'
  '';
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

  # Install a native desktop entry in the user application directory.
  xdg.dataFile."applications/com.mitchellh.ghostty.desktop".source = "${ghosttyDesktopFile}/share/applications/com.mitchellh.ghostty.desktop";
}
