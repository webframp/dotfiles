# ABOUTME: Rex terminal multiplexer config symlink via mkOutOfStoreSymlink
# ABOUTME: Points ~/.config/rex/init.lua to the dotfiles working copy, keeping it writable
{
  config,
  lib,
  ...
}: let
  cfg = config.webframp.rex;
in {
  options.webframp.rex = {
    enable = lib.mkEnableOption "Rex init.lua symlink";
  };

  config = lib.mkIf cfg.enable {
    # Link the file only: Rex keeps other state in ~/.config/rex.
    xdg.configFile."rex/init.lua".source =
      config.lib.file.mkOutOfStoreSymlink
      "${config.home.homeDirectory}/src/webframp/dotfiles/config/rex/init.lua";
  };
}
