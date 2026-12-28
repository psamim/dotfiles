{
  config,
  pkgs,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";
in {
  home.packages = with pkgs; [
    kanata
  ];

  xdg.configFile."kanata" = {
    source = mkLink "kanata";
    force = true;
  };

  systemd.user.services.kanata = {
    Unit = {
      Description = "Kanata keyboard remapper";
      After = ["graphical-session.target"];
      Wants = ["graphical-session.target"];
    };
    Service = {
      Type = "simple";
      ExecStart = "${pkgs.kanata}/bin/kanata -c ${dotfilesDir}/kanata/kanata-linux.kbd";
      Restart = "on-failure";
      RestartSec = 1;
    };
    Install.WantedBy = ["default.target"];
  };
}
