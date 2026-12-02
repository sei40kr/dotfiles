{
  config,
  inputs,
  lib,
  perSystem,
  pkgs,
  ...
}:

let
  inherit (builtins) toJSON;
  inherit (lib)
    getExe
    mkEnableOption
    mkIf
    mkOption
    ;
  inherit (lib.types) attrs attrsOf;
  inherit (pkgs.stdenv.hostPlatform) isDarwin isLinux;

  termCfg = config.modules.term;
  cfg = termCfg.rex;
  inherit (termCfg.colorschemes) active;

  theme = cfg.themes.${active};

  runeTheme = with termCfg.colorschemes.colors; {
    inherit (theme) name;
    appearance = "dark";
    terminal = {
      background = bg;
      foreground = fg;
      cursor = cursor.bg;
      cursor_text = cursor.fg;
      selection_background = selection.bg;
      selection_foreground = selection.fg;
      ansi = with ansi; [
        black
        red
        green
        yellow
        blue
        magenta
        cyan
        white
        brightBlack
        brightRed
        brightGreen
        brightYellow
        brightBlue
        brightMagenta
        brightCyan
        brightWhite
      ];
    };
  };

  runeSettings = {
    updates.check = false;
    font_family = termCfg.font.name;
    font_size = termCfg.font.size;
    match_system_appearance = false;
    chrome_theme = "custom:${active}";
    terminal_theme = "follow_chrome";
    pane_density = "compact";
    interface.highlight_active_pane = true;
  };
in
{
  imports = [ inputs.rex.homeModules.default ];

  options.modules.term.rex = {
    enable = mkEnableOption "Rex";

    remoteAccess.enable = mkEnableOption "access to the Rex server from other devices over Tailscale";

    # Rex.app bundles no themes for the colorschemes, so each one defines its own.
    themes = mkOption {
      type = attrsOf attrs;
      default = { };
      internal = true;
      description = "Rex custom themes by colorscheme name, as Rex.app stores one under `Workspace.customThemes`.";
    };
  };

  config = mkIf cfg.enable {
    programs.rex = {
      enable = true;
      package = perSystem.self.rex;
      config = pkgs.replaceVars ./init.lua {
        bfs = getExe pkgs.bfs;
        # Client actions Rex Rune names differently from Rex.app.
        copyMode = if isDarwin then "pane.copy_mode.enter" else "pane.copy_mode";
        activity = if isDarwin then "client.sidebar.activity.toggle" else "client.activity";
      };
      # The guard lives in ~/.ssh/config, which only home-manager's ssh module
      # writes; without it Rex falls back to a TERM that remotes know.
      sshGuard = config.programs.ssh.enable;
    };

    home.packages = if isDarwin then [ perSystem.self.rex-app ] else [ perSystem.rex-rune.rex-rune ];

    targets.darwin.defaults."com.superlogical.rex" = mkIf isDarwin {
      # Sparkle can't replace an app in the read-only store; run packages/rex-app/update.sh instead.
      SUEnableAutomaticChecks = false;
      "Workspace.terminalFontName" = termCfg.font.name;
      "Workspace.terminalFontPointSize" = termCfg.font.size;
      "Workspace.terminalFontSmoothing" = true;
      "Workspace.appearance" = "dark";
      "Workspace.darkThemeID" = theme.id;
      "Workspace.animationStyle" = "off";
      "Workspace.paneDensity" = "compact";
      "Workspace.tabBarEdge" = "bottom";
      "Workspace.showsActivePaneBorder" = true;
      "Workspace.activePaneBorderColor" = "green";
      "Workspace.terminalOptionKeyBehavior" = "actsAsAlt";
      "rex.server.tailnet-enabled" = cfg.remoteAccess.enable;
    };

    xdg.configFile."rex-rune/themes/${active}.json" = mkIf isLinux {
      text = toJSON runeTheme;
    };

    # Rex Rune only attaches to a running server, unlike Rex.app, which starts its own.
    services.rex = {
      enable = isLinux;
      tailscale.enable = isLinux && cfg.remoteAccess.enable;
    };

    xdg.terminal-exec = mkIf isLinux {
      enable = true;
      settings.default = [ "dev.shuv.rex-rune.desktop" ];
    };

    # Rex.app reads this key as data, which targets.darwin.defaults can't write.
    home.activation.rexCustomThemes = mkIf isDarwin (
      lib.hm.dag.entryAfter [ "setDarwinDefaults" ] ''
        run /usr/bin/defaults write com.superlogical.rex Workspace.customThemes -data \
          "$(/usr/bin/xxd -p ${pkgs.writeText "rex-custom-themes.json" (toJSON [ theme ])} | tr -d '\n')"
      ''
    );
    # Rex Rune keeps hosts and window state in workspace.json too, so merge into it
    # as targets.darwin.defaults does for Rex.app.
    home.activation.rexRuneSettings = mkIf isLinux (
      lib.hm.dag.entryAfter [ "linkGeneration" ] ''
        target=${config.xdg.configHome}/rex-rune/workspace.json
        current='{}'
        if [[ -f $target ]]; then
          current=$(cat "$target")
        fi
        merged=$(echo "$current" | ${getExe pkgs.jq} -s '.[0] * .[1]' - ${pkgs.writeText "rex-rune-settings.json" (toJSON runeSettings)})
        run mkdir -p "$(dirname "$target")"
        if [[ ! -v DRY_RUN ]]; then
          echo "$merged" > "$target"
        fi
      ''
    );

    modules.ai.skillPaths = [ "${config.programs.rex.package}/share/skills/rex" ];

    # What `rex skill setup` adds to Claude Code besides the skill: a hook
    # telling each session where it runs in Rex.
    programs.claude-code.settings.hooks.SessionStart = [
      {
        hooks = [
          {
            type = "command";
            # Verbatim, so that `rex skill status` recognizes it.
            command = "/bin/sh -c 'rex __internal session-start --agent claude --feature-session-naming=false 2>/dev/null || true'";
            timeout = 5;
          }
        ];
      }
    ];
  };
}
