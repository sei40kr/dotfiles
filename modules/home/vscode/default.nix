{
  config,
  lib,
  perSystem,
  pkgs,
  ...
}:

let
  inherit (lib) mkEnableOption mkIf;

  cfg = config.modules.editors.vscode;
  lazyvim = import ./lazyvim.nix {
    inherit
      config
      lib
      perSystem
      pkgs
      ;
  };
in
{
  options.modules.editors.vscode = {
    enable = mkEnableOption "Visual Studio Code";
  };

  config = mkIf cfg.enable {
    programs.vscode = {
      enable = true;
      # Only VSCode's CLI can register new extensions in a mutable extensions
      # directory, and a host may install VSCode outside Nix (package = null).
      mutableExtensionsDir = false;
      profiles.default = lazyvim.mkProfile { };
    };
  };
}
