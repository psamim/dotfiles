{
  config,
  inputs,
  lib,
  pkgs,
  dotfilesDir,
  ...
}: {
  home.packages = with pkgs; [
    opencode
    tuicr
  ] ++ [inputs.workmux.packages.${pkgs.stdenv.hostPlatform.system}.default];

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
