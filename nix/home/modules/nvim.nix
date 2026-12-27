{
  config,
  pkgs,
  dotfilesDir,
  ...
}: let
  nvimConfig = config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/astronvim";
in {
  programs.neovim = {
    enable = true;
    defaultEditor = true;
    viAlias = true;
    vimAlias = true;
    sideloadInitLua = true;

    # AstroNvim manages its own tooling via lazy.nvim/Mason
    withRuby = false;
    withPython3 = false;
    withNodeJs = false;

    extraPackages = with pkgs; [
      git
      curl
      unzip
      gnutar
      gzip

      ripgrep
      fd

      # Treesitter compilation & native plugins
      gcc
      gnumake

      # Lua tooling (mason defaults / stylua)
      lua-language-server
      stylua

      # Nix
      nixd
      alejandra
      statix
      deadnix

      # Clipboard integration
      wl-clipboard
      xclip

      # Many LSPs/formatters expect node
      nodejs_22
    ];
  };

  xdg.configFile."nvim" = {
    source = nvimConfig;
    force = true;
  };
}
