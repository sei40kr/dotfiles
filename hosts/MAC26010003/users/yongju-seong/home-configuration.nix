{
  config,
  inputs,
  perSystem,
  pkgs,
  ...
}:
{
  imports = [ inputs.self.homeModules.home-shared ];

  nix.gc = {
    automatic = true;
    dates = "daily";
  };

  nixpkgs.config.allowUnfree = true;

  programs.nh = {
    enable = true;
    flake = "${config.home.homeDirectory}/dotfiles";
  };

  modules.ai.agent-browser.enable = true;
  modules.ai.claude = {
    enable = true;
    cship.enable = true;
  };
  home.shellAliases.claude-private = ''CLAUDE_CONFIG_DIR="$HOME/.claude-private" claude'';
  home.file.".claude-private/settings.json".source =
    config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.claude/settings.json";

  modules.desktop.apps.tinycast = {
    enable = true;
    extensions = [ perSystem.self.raycastExtensions.pomodoro ];
  };

  programs.microsoft-edge = {
    enable = true;
    # Edge comes from Self Service+ on this host.
    package = null;
    extensions = [
      # Bitwarden Password Manager
      { id = "nngceckbapebfimnlniiiahkandclblb"; }
      # Claude in Chrome
      { id = "fcoeoabgfenejglbffodgkkbkcdhcgfn"; }
    ];
  };
  # Edge reads unforced user defaults as recommended policies, so these stay changeable in its settings.
  # programs.microsoft-edge has no policy option, so write them here.
  targets.darwin.defaults."com.microsoft.Edge" = {
    RestoreOnStartup = 4;
    RestoreOnStartupURLs = [ "https://www.google.com/" ];
    DefaultSearchProviderEnabled = true;
    DefaultSearchProviderName = "Google";
    DefaultSearchProviderKeyword = "google.com";
    DefaultSearchProviderSearchURL = "https://www.google.com/search?q={searchTerms}";
    DefaultSearchProviderSuggestURL = "https://www.google.com/complete/search?client=chrome&q={searchTerms}";
    # Send the new tab page's Bing search box to the address bar.
    NewTabPageSearchBox = "redirect";
  };

  modules.dev.lang.java.enable = true;
  modules.dev.lang.javascript.enable = true;
  modules.dev.lang.nix.enable = true;
  modules.dev.lang.shell.enable = true;
  modules.dev.lang.sql.enable = true;
  modules.dev.lang.web.enable = true;

  modules.dev.tools.aws.enable = true;
  modules.dev.tools.docker = {
    enable = true;
    compose.enable = true;
  };
  services.colima.enable = true;
  modules.dev.tools.github.enable = true;
  modules.dev.tools.rugit.enable = true;
  modules.dev.tools.k8s.enable = true;
  modules.dev.tools.terraform.enable = true;
  modules.dev.tools.workmux.enable = true;

  modules.editors.fonts = {
    code = {
      package = pkgs.nerd-fonts.iosevka;
      name = "Iosevka Nerd Font Mono";
      size = 18;
    };
    dpi = 72;
    ui = {
      name = "sans-serif";
      size = 16;
    };
  };
  modules.editors.cursor.enable = true;
  modules.editors.helix.enable = true;
  modules.editors.lazyvim.enable = true;
  modules.editors.vscode.enable = true;
  # VSCode comes from Self Service+ on this host.
  programs.vscode.package = null;

  modules.i18n.azookey.enable = true;

  modules.shell.apps.fastfetch.enable = true;

  age.secrets.work-git = {
    file = ./secrets/work-git.age;
    path = "${config.xdg.configHome}/git/work-git";
  };
  age.secrets.work-git-user = {
    file = ./secrets/work-git-user.age;
    path = "${config.xdg.configHome}/git/work-git-user";
  };
  age.secrets.ghe-git-user = {
    file = ./secrets/ghe-git-user.age;
    path = "${config.xdg.configHome}/git/ghe-git-user";
  };
  age.secrets.work-jj = {
    file = ./secrets/work-jj.age;
    path = "${config.xdg.configHome}/jj/conf.d/work.toml";
  };
  modules.shell.git = {
    enable = true;
    signing = {
      format = "ssh";
      key = "~/.ssh/id_ed25519.pub";
    };
    includes = [
      { inherit (config.age.secrets.work-git) path; }
    ];
  };

  modules.shell.jujutsu.enable = true;
  modules.shell.nushell.enable = true;
  modules.shell.zsh.enable = true;

  modules.term.font = {
    package = pkgs.nerd-fonts.iosevka;
    name = "Iosevka Nerd Font Mono";
    size = 18;
  };
  modules.term.colorschemes.active = "tokyo-night";
  modules.term.rex.enable = true;

  # Add Rancher Desktop executables to PATH
  home.sessionPath = [ "${config.home.homeDirectory}/.rd/bin" ];

  home.packages = with pkgs; [
    ghq
    google-cloud-sdk
    jq
  ];

  home.stateVersion = "25.11";
}
