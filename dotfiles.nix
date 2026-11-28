{
  config,
  pkgs,
  lib,
  ...
}: let
  configSymlinksLib = import ./lib/configSymlinks.nix {inherit pkgs;};
  ensureClonedLib = import ./lib/ensureCloned.nix {inherit config lib pkgs;};
  agentSandboxRoots = import ./lib/agentSandboxRoots.nix {inherit lib;} config.home.homeDirectory;

  # Agent Skills (https://agentskills.io) — deploy ./agents/skills/<name>/ to
  # ~/.agents/skills/<name>/ (Grok, pi, Claude Code compat, etc.).
  # Nix flakes only see git-tracked paths: git add new skill dirs before build.
  agentSkills = import ./lib/agentSkills.nix {
    inherit lib;
    skillsDir = ./agents/skills;
  };

  # home-relative dest = git repo url
  ensureCloned = {
    ".config/emacs" = "https://github.com/plexus/chemacs2.git";
    ".config/tmux/plugins/tpm" = "https://github.com/tmux-plugins/tpm.git";
    ".local/share/vim/bundle/Vundle.vim" = "https://github.com/VundleVim/Vundle.vim.git";
  };

  # List of dotfiles where the path to link under
  # ~/.config/ matches the path in the dotfiles repo.
  # e.g. ~/.config/alacritty/alacritty.yml matches ./alacritty/alacritty.yml.
  simpleConfigFilesToLinkList = [
    "alacritty/alacritty.yml"
    "chemacs/profile"
    "chemacs/profiles.el"
    "direnv/direnvrc"
    "direnv/direnv.toml"
    "doom/config.el"
    "doom/init.el"
    "doom/lisp/agent-shell-xai-gh.el"
    "doom/lisp/ffmpeg-device.el"
    "doom/packages.el"
    "emacs-rgoulter/init.el"
    "emacs-rgoulter/straight/versions/default.el"
    "fish/coloured-manpages.fish"
    "fish/config.fish"
    # "fish/fishfile"
    # "fish/functions/fisher.fish"
    "fish/keybindings.txt"
    "ghostty/config"
    "ghostty/themes/gruvbox-dark"
    "ghostty/themes/gruvbox-light"
    "git/common.inc"
    "git/config.example"
    "git/forge.inc"
    "git/gpg.inc"
    "git/ignore"
    "helix/config.toml"
    "shell/gpg-agent.envsh"
    "shell/source-nix-daemon.sh"
    "kitty/dark-theme.auto.conf"
    "kitty/kitty.conf"
    "kitty/light-theme.auto.conf"
    "kitty/no-preference-theme.auto.conf"
    "nvim/init.vim"
    "vim/after/ftplugin/org.vim"
    "vim/gvimrc"
    "vim/vimrc"
    "powerline/themes/tmux/default.json"
    "starship.toml"
    "tmux/tmux.conf"
  ];

  # Programs without XDG config support (e.g. hg, ssh).
  simpleHomeFilesToLinkList = [
    "hgrc"
    "hgrc.d/fancy.style"
    "ssh/config"
  ];

  symlinkedConfig = configSymlinksLib.mkSymlinkedDotfilesConfig {
    inherit
      simpleConfigFilesToLinkList
      simpleHomeFilesToLinkList
      ;
    symlinkFromDir = ./.;
  };
in {
  imports = [
    ./codex.nix
    ./copilot.nix
    ./grok.nix
    ./themes.nix
  ];

  dotfiles.codexHeadless.enable = true;
  dotfiles.copilotSandbox.enable = true;
  dotfiles.grok.enable = true;
  dotfiles.themes.enable = true;

  # whisper.el: ffmpeg for mic/file capture; whisper-cpp is prebuilt (no local g++/cmake).
  # Models: `whisper-cpp-download-ggml-model base` into doom-cache-dir/whisper/models/.
  home.packages = [
    pkgs.ffmpeg
    pkgs.whisper-cpp
  ];

  home.file =
    symlinkedConfig.home.file
    // agentSkills
    // {
      ".local/bin/agent-plain".source = ./bin/agent-plain;
      ".local/bin/agent-plain".executable = true;
      ".local/bin/agent-run".source = ./bin/agent-run;
      ".local/bin/agent-run".executable = true;

      # Global instructions for each agent.
      # Muse documents no global instructions path, so it is not linked.
      ".codex/AGENTS.md".source = ./agents/WORKSTATION.md;
      ".copilot/copilot-instructions.md".source = ./agents/WORKSTATION.md;
    };

  xdg.configFile = lib.mkMerge [
    symlinkedConfig.xdg.configFile
    {
      # Managed as a real file in themes.nix so Zellij can hot-reload it.
      "zellij/config.kdl".enable = false;

      # Read by agent-run.
      "agent-sandbox/roots".text = agentSandboxRoots.rendered;
    }
  ];

  home.activation = ensureClonedLib.mkActivation {
    inherit ensureCloned;
  };
}
