{
  inputs,
  perSystem,
  pkgs,
  ...
}:
{
  imports = [ inputs.self.homeModules.home-shared ];

  # Enable automatic garbage collection
  # NOTE: This will only garbage collect the user's profiles
  nix.gc = {
    automatic = true;
    dates = ''
      *-*-* 03:00:00
    '';
    options = "--delete-older-than 14d";
  };

  programs.nh = {
    enable = true;
    flake = "/etc/dotfiles";
  };

  gtk.enable = true;
  qt.enable = true;

  modules.desktop.apps.luciole.enable = true;
  modules.desktop.apps.noctalia.enable = true;

  modules.dev.lang.cc.enable = true;
  modules.dev.lang.go.enable = true;
  modules.dev.lang.java.enable = true;
  modules.dev.lang.lua.enable = true;
  modules.dev.lang.r.enable = true;
  modules.dev.lang.nix.enable = true;
  modules.dev.lang.python.enable = true;
  modules.dev.lang.quint.enable = true;
  modules.dev.lang.rust.enable = true;
  modules.dev.lang.shell.enable = true;
  modules.dev.lang.sql.enable = true;
  modules.dev.lang.web = {
    enable = true;
    bun.enable = true;
  };

  modules.dev.tools.docker = {
    enable = true;
    compose.enable = true;
  };
  modules.dev.tools.aws.enable = true;
  modules.dev.tools.rugit.enable = true;
  modules.dev.tools.jupyter.enable = true;
  modules.dev.tools.workmux.enable = true;

  modules.editors.fonts.code = {
    package = pkgs.nerd-fonts.iosevka;
    name = "Iosevka NFM";
    size = 17;
  };
  modules.editors.emacs = {
    enable = true;
    doom.enable = true;
  };
  modules.editors.helix.enable = true;
  modules.editors.lazyvim.enable = true;

  home.language.ctype = "ja_JP.UTF-8";
  modules.i18n.hazkey.enable = true;

  modules.shell.apps.fastfetch.enable = true;
  modules.shell.git = {
    enable = true;
    signing = {
      key = "6EDD4826A0A2E59D";
      format = "openpgp";
    };
  };
  modules.shell.jujutsu.enable = true;
  modules.shell.nushell.enable = true;
  modules.shell.zsh.enable = true;

  modules.term.font = {
    package = perSystem.self.julia-mono-nf;
    name = "JuliaMono Nerd Font";
    size = 18;
  };
  modules.term.colorschemes.active = "tokyo-night";
  modules.term.rex = {
    enable = true;
    remoteAccess.enable = true;
  };
  services.rex.tailscale.hostname = "torrent";

  home.packages = with pkgs; [ vlc ];

  home.stateVersion = "23.11";
}
