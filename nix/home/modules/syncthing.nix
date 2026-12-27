{
  pkgs,
  ...
}: {
  # Native Home Manager systemd user service. Leaving settings empty keeps the
  # existing ~/.local/state/syncthing/config.xml and does not add the
  # config-override service.
  services.syncthing = {
    enable = true;
    guiAddress = "127.0.0.1:8384";
    overrideDevices = false;
    overrideFolders = false;
  };

  home.packages = [pkgs.syncthing];
}
