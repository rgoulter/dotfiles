{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.dotfiles.codexHeadless;
  roots = import ./lib/agentSandboxRoots.nix {inherit lib;} config.home.homeDirectory;

  profile = {
    approval_policy = "never";
    sandbox_mode = "workspace-write";
    sandbox_workspace_write = {
      writable_roots = roots.all;
      network_access = false;
    };
  };
  profileFile = (pkgs.formats.toml {}).generate "codex-headless.config.toml" profile;
in {
  options.dotfiles.codexHeadless = {
    enable = lib.mkEnableOption "Codex profile for unattended runs (codex exec --profile headless)";
  };

  config = lib.mkIf cfg.enable {
    # A separate profile file leaves the app-managed ~/.codex/config.toml alone.
    # Installed as a regular file in case Codex rejects symlinked config.
    home.activation.codexHeadlessProfile = lib.hm.dag.entryAfter ["writeBoundary"] ''
      run mkdir -p "$HOME/.codex"
      run ${lib.getExe' pkgs.coreutils "install"} -m 644 ${profileFile} "$HOME/.codex/headless.config.toml"
    '';
  };
}
