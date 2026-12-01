{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib) mkEnableOption mkIf;
  cfg = config.modules.dev.lang.sql;
in
{
  options.modules.dev.lang.sql = {
    enable = mkEnableOption "SQL development environment";
  };

  config = mkIf cfg.enable {
    home.packages = with pkgs; [
      litecli
      # TODO: Drop once nixpkgs relaxes mycli's pycryptodomex~=3.23.0 pin against its 3.24.1.
      (mycli.overridePythonAttrs (old: {
        pythonRelaxDeps = old.pythonRelaxDeps ++ [ "pycryptodomex" ];
      }))
      pgcli
    ];

    xdg.configFile."litecli/config".source = ./litecli-config;

    home.file.".myclirc".source = ./myclirc;

    xdg.configFile."pgcli/config".source = ./pgclirc;
  };
}
