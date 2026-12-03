{
  config,
  lib,
  perSystem,
  pkgs,
  ...
}:

let
  inherit (lib) mkEnableOption mkIf;
  cfg = config.modules.dev.tools.workmux;

  inherit (perSystem.llm-agents-nix) workmux;
  workmuxBin = "${workmux}/bin/workmux";

  # carapace ignores ~/.config on macOS unless XDG_CONFIG_HOME is set.
  carapaceConfigDir =
    if pkgs.stdenv.hostPlatform.isDarwin then
      "${config.home.homeDirectory}/Library/Application Support/carapace"
    else
      "${config.xdg.configHome}/carapace";
in
{
  options.modules.dev.tools.workmux = {
    enable = mkEnableOption "workmux";
  };

  config = mkIf cfg.enable {
    home.packages = [ workmux ];

    home.shellAliases = {
      wm = "workmux";
    };

    programs.tmux.extraConfig = ''
      bind C-s display-popup -h 80% -w 80% -E "${workmuxBin} dashboard"
      bind C-w display-popup -h 80% -w 80% -E "${workmuxBin} dashboard --tab worktrees"
      bind C-b run-shell "${workmuxBin} sidebar"
    '';

    xdg.configFile."workmux/config.yaml" = {
      force = true;
      text = ''
        nerdfont: true
        mode: session

        panes:
          - command: <agent>
            focus: true

        files:
          copy:
            - .claude/settings.local.json
      '';
    };

    # workmux cannot generate Nushell completions, so carapace bridges them from its zsh ones.
    # TODO: Drop this bridge once raine/workmux#374 lands and the package installs Nushell
    #  completions with installShellCompletion.
    home.file = mkIf config.programs.carapace.enable {
      "${carapaceConfigDir}/specs/workmux.yaml".text = ''
        name: workmux
        parsing: disabled
        completion:
          positionalany: ["$carapace.bridge.Zsh([workmux])"]
      '';
      "${carapaceConfigDir}/bridge/zsh/.zshrc".text = ''
        fpath=(${workmux}/share/zsh/site-functions $fpath)
      '';
    };

    # workmux's open-pr leaves the PR for a human to submit in the browser,
    # while pstack opens PRs unattended.
    modules.ai.skillPaths = [
      (pkgs.runCommandLocal "workmux-skills" { } ''
        mkdir $out
        ln -s ${workmux}/share/skills/workmux/* $out/
        rm $out/open-pr
      '')
    ];

    modules.ai.permissions.allowedCommandPrefixes = [
      "workmux list"
      "workmux ls"
      "workmux open"
      "workmux dashboard"
      "workmux config"
    ];

    # Status tracking hooks (equivalent to `workmux setup --hooks`)
    programs.claude-code.settings.hooks = {
      UserPromptSubmit = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status working";
            }
          ];
        }
      ];
      Notification = [
        {
          matcher = "permission_prompt|elicitation_dialog";
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status waiting";
            }
          ];
        }
      ];
      PostToolUse = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status working";
            }
          ];
        }
      ];
      Stop = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status done";
            }
          ];
        }
      ];
    };
    programs.gemini-cli.settings.hooks = {
      BeforeAgent = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status working";
            }
          ];
        }
      ];
      Notification = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status waiting";
            }
          ];
        }
      ];
      AfterTool = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status working";
            }
          ];
        }
      ];
      AfterAgent = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status done";
            }
          ];
        }
      ];
      SessionEnd = [
        {
          hooks = [
            {
              type = "command";
              command = "${workmuxBin} set-window-status done";
            }
          ];
        }
      ];
    };
  };
}
