{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.dotfiles.copilotSandbox;
  roots = import ./lib/agentSandboxRoots.nix {inherit lib;} config.home.homeDirectory;

  # `enabled` stays unset so interactive sessions are unchanged;
  # agent-run passes --sandbox.
  sandboxPolicy = {
    allowBypass = false;
    userPolicy.filesystem.readwritePaths = roots.all;
  };
  sandboxJson = pkgs.writeText "copilot-sandbox.json" (builtins.toJSON sandboxPolicy);
  jq = lib.getExe pkgs.jq;
  install = lib.getExe' pkgs.coreutils "install";
in {
  options.dotfiles.copilotSandbox = {
    enable = lib.mkEnableOption "Copilot CLI sandbox policy in ~/.copilot/settings.json";
  };

  config = lib.mkIf cfg.enable {
    # Merge into settings.json rather than replacing it:
    # Copilot writes other keys there (/settings, /sandbox, model choice).
    # Managed keys win over interactive /sandbox changes on every switch;
    # other keys are preserved.
    # Installed as a regular file because /settings and /sandbox rewrite it,
    # which a read-only store symlink would break.
    home.activation.copilotSandboxSettings = lib.hm.dag.entryAfter ["writeBoundary"] ''
      run mkdir -p "$HOME/.copilot"
      settings="$HOME/.copilot/settings.json"
      tmp="$(mktemp)"
      if [ -s "$settings" ]; then
        ${jq} --slurpfile policy ${sandboxJson} '.sandbox = ((.sandbox // {}) * $policy[0])' "$settings" > "$tmp"
      else
        ${jq} --slurpfile policy ${sandboxJson} -n '{sandbox: $policy[0]}' > "$tmp"
      fi
      run ${install} -m 644 "$tmp" "$settings"
      rm -f "$tmp"
    '';
  };
}
