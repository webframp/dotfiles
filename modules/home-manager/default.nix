# ABOUTME: Reusable home-manager modules for this flake
# ABOUTME: Import these modules in home configurations to share common settings
{
  agentSkills = import ./agent-skills.nix;
  bat = import ./bat.nix;
  claudeCode = import ./claude-code.nix;
  delta = import ./delta.nix;
  doom = import ./doom.nix;
  direnv = import ./direnv.nix;
  fzf = import ./fzf.nix;
  ghostty = import ./ghostty.nix;
  git = import ./git.nix;
  herdr = import ./herdr.nix;
  mail = import ./mail.nix;
  pi = import ./pi.nix;
  rex = import ./rex.nix;
  tmux = import ./tmux.nix;
  twitchWatcher = import ./twitch-watcher.nix;
  zsh = import ./zsh.nix;
}
