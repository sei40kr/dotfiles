{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib) mkIf mkEnableOption;
  cfg = config.modules.shell;
  termColorschemesCfg = config.modules.term.colorschemes;
in
{
  options.modules.shell = {
    enable = mkEnableOption "Common shell configurations and tools";
  };

  config = mkIf cfg.enable {
    home.packages = with pkgs; [
      csvlens
      direnv
      dust
      fd
      eza
      hexyl
      htop
      jaq
      (mkIf pkgs.stdenv.hostPlatform.isLinux lurk)
      (mkIf pkgs.stdenv.hostPlatform.isLinux netscanner)
      pik
      prettyping
      procs
      rm-improved
      rustscan
      sd
      tealdeer
      trippy
      xcp
    ];

    services.lorri.enable = mkIf pkgs.stdenv.hostPlatform.isLinux true;

    home.shellAliases = {
      u = "cd ..";
      cat = "bat";
      du = "dust";
      la = "eza -lbhHigUmuSa --time-style=long-iso --git";
      ll = "eza -lbF --git";
      ls = "eza";
      tree = "eza -T";
      top = "htop";
      ping = "prettyping --nolegend";
      ps = "procs";
    };

    programs.bat = {
      enable = true;
      config = mkIf (termColorschemesCfg.active != null) {
        theme = termColorschemesCfg.themes.${termColorschemesCfg.active}.bat;
      };
    };

    home.sessionVariables = {
      MANPAGER = "sh -c 'col -bx | bat -l man -p'";
      MANROFFOPT = "-c";
    };
  };
}
