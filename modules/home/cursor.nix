{
  config,
  inputs,
  lib,
  perSystem,
  pkgs,
  ...
}:

let
  inherit (lib)
    escapeShellArg
    escapeShellArgs
    mkEnableOption
    mkIf
    ;

  cfg = config.modules.editors.cursor;
  lazyvim = import ./vscode/lazyvim.nix {
    inherit
      config
      lib
      perSystem
      pkgs
      ;
  };
  inherit (lazyvim) cmd group;

  localPluginsDir = "${config.home.homeDirectory}/.cursor/plugins/local";
  # pstack calls cursor-team-kit's skills.
  localPlugins = [
    "cursor-team-kit"
    "pstack"
  ];
in
{
  options.modules.editors.cursor = {
    enable = mkEnableOption "Cursor";
  };

  config = mkIf cfg.enable {
    programs.cursor = {
      enable = true;
      # The keys sidekick.nvim's LazyVim extra adds: <leader>a and <c-.>
      profiles.default = lazyvim.mkProfile {
        leader.a = group "ai" {
          a = cmd "Toggle Chat" "composer.startComposerPrompt";
          p = cmd "Inline Edit" "aipopup.action.modal.generate";
          t = cmd "Add to Chat" "aichat.newchataction";
          v = cmd "Add Selection to Chat" "aichat.newchataction";
        };
        keybindings = [
          {
            key = "ctrl+.";
            command = "composer.startComposerPrompt";
          }
        ];
      };
    };

    home.file.".cursor/rules/poteto-mode.mdc".text = ''
      ---
      description: Work every message under pstack's poteto-mode skill
      alwaysApply: true
      ---
      Before you reply or call any other tool, read pstack's poteto-mode skill unless its text is already in your context. Your skill catalog hides it, so read `${localPluginsDir}/pstack/skills/poteto-mode/SKILL.md`. Then work every message under it, whether or not the user names it again.
    '';

    # Cursor rejects a local plugin that links outside ~/.cursor/plugins/local,
    # so the plugins are copied out of the store instead of linked.
    home.activation.cursorLocalPlugins = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
      run mkdir -p $VERBOSE_ARG ${escapeShellArg localPluginsDir}
      for plugin in ${escapeShellArgs localPlugins}; do
        dest=${escapeShellArg localPluginsDir}/$plugin
        run rm -rf $VERBOSE_ARG "$dest"
        run cp -R --no-preserve=mode $VERBOSE_ARG ${inputs.cursor-plugins}/"$plugin" "$dest"
      done
    '';
  };
}
