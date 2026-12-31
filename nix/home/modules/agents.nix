{
  config,
  lib,
  pkgs,
  inputs,
  dotfilesDir,
  ...
}: let
  sbx = inputs.agent-sandbox.lib.${pkgs.stdenv.hostPlatform.system};

  opencodeSandboxed = sbx.mkSandbox {
    pkg = pkgs.opencode;
    binName = "opencode";
    outName = "opencode-sandboxed";
    allowedPackages = sbx.commonTools;
    rwDirs = [
      "$HOME/.config/opencode"
      "$HOME/.local/share/opencode"
      "$HOME/.local/state/opencode"
      "$HOME/.cache/opencode"
    ];
    roDirs = ["${dotfilesDir}/agents"];
    maskedDirs = ["$PWD/.secrets"];
    # env = {
    #   GITHUB_TOKEN = "\${GITHUB_TOKEN:-}";
    #   GIT_AUTHOR_NAME = "Samim Pezeshki";
    #   GIT_AUTHOR_EMAIL = "psamim@gmail.com";
    #   GIT_COMMITTER_NAME = "Samim Pezeshki";
    #   GIT_COMMITTER_EMAIL = "psamim@gmail.com";
    # };
    # allowedDomains = {
    #   "github.com" = "*";
    #   "api.github.com" = ["GET" "HEAD"];
    #   "raw.githubusercontent.com" = ["GET" "HEAD"];
    # };
  };

  workmuxVersion = "0.1.290";
  workmux = pkgs.stdenvNoCC.mkDerivation {
    pname = "workmux";
    version = workmuxVersion;
    src = pkgs.fetchurl {
      url = "https://github.com/raine/workmux/releases/download/v${workmuxVersion}/workmux-linux-amd64.tar.gz";
      hash = "sha256-xvw6meyJk2dO+0csPMe7NtXaardo3g2RqDiAAQARCk0=";
    };
    sourceRoot = ".";
    installPhase = ''
      runHook preInstall
      install -Dm755 workmux $out/bin/workmux
      runHook postInstall
    '';
  };
in {
  home.packages = with pkgs;
    [
      tuicr
    ]
    ++ [workmux opencodeSandboxed];

  home.file = {
    ".claude/CLAUDE.md" = {
      source = config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/agents/agents.md";
      force = true;
    };
    ".config/opencode/AGENTS.md" = {
      source = config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/agents/agents.md";
      force = true;
    };
    ".config/tuicr/config.toml" = {
      source = config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/tuicr/config.toml";
      force = true;
    };
    ".config/workmux/config.yaml" = {
      source = config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/workmux/config.yaml";
      force = true;
    };
  };

  home.activation.linkSkills = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [pkgs.coreutils]}:$PATH"
    for dir in "${dotfilesDir}"/agents/skills/*; do
      [ -d "$dir" ] || continue
      name="$(basename "$dir")"
      mkdir -p "$HOME/.claude/skills" "$HOME/.config/opencode/skills"
      ln -sfn "$dir" "$HOME/.claude/skills/$name"
      ln -sfn "$dir" "$HOME/.config/opencode/skills/$name"
    done
  '';
}
