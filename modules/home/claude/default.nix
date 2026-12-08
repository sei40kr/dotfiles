{
  config,
  inputs,
  perSystem,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib)
    flatten
    getExe
    makeBinPath
    mapAttrs
    mapAttrs'
    mapAttrsToList
    mkEnableOption
    mkIf
    mkPackageOption
    nameValuePair
    optionalAttrs
    ;
  inherit (pkgs.stdenv.hostPlatform) isDarwin;
  cfg = config.modules.ai.claude;
  aiCfg = config.modules.ai;
  workmuxCfg = config.modules.dev.tools.workmux;
  mcpCfg = aiCfg.mcpServers;

  # Each module carries its own leading separator so an empty module leaves
  # no dangling one.
  separator = "[ │ ](fg:#565F89)";
  lightGray = "#A9B1D6";
  thresholds = {
    warn_threshold = 50.0;
    warn_style = "fg:#E0AF68";
    critical_threshold = 80.0;
    critical_style = "fg:#F7768E";
  };
  # usage_limits paints its whole segment in one threshold style, so raw
  # escapes recolor everything after the percentage.
  esc = builtins.fromJSON ''"\u001b"'';
  # nf-oct-git_branch
  branchIcon = builtins.fromJSON ''""'';
  usageFormat = "{pct}%${esc}[38;2;169;177;214m ({reset})";
  # Shared by cship and the starship modules it passes through.
  cshipConfig = (pkgs.formats.toml { }).generate "cship.toml" {
    cship = {
      lines = [
        "$cship.model$cship.effort$cship.context_window.used_tokens$git_branch$custom.jj"
        # usage_limits reserves `format`, so labels and the separator live in the line.
        # shortcut: labels stay when no usage data arrives, move them into the module if cship gains per-part styles.
        "[5h: ](fg:${lightGray})$cship.usage_limits.session${separator}[7d: ](fg:${lightGray})$cship.usage_limits.weekly${separator}$cship.account"
      ];
      model.style = "fg:${lightGray}";
      effort = {
        format = " [$value]($style)";
        style = "fg:#C0CAF5";
        low_style = "fg:#E0AF68";
        medium_style = "fg:#9ECE6A";
        xhigh_style = "fg:#BB9AF7";
        max_style = "fg:#F7768E";
      };
      context_window.used_tokens = {
        format = "${separator}[$value]($style)";
        style = "fg:${lightGray}";
      }
      // thresholds;
      account = {
        # TODO: Swap ❋ for nf-cod-claude once nixpkgs ships a Nerd Fonts release with it.
        format = "❋ {tier}";
        style = "fg:#D97757";
      };
      usage_limits = {
        five_hour_format = usageFormat;
        seven_day_format = usageFormat;
        style = "fg:#9ECE6A";
      }
      // thresholds;
    };
    git_branch = {
      format = "${separator}[${branchIcon} $branch]($style)";
      style = "fg:#BB9AF7";
      # jj colocated repos keep git HEAD detached; custom.jj covers them.
      only_attached = true;
    };
    custom.jj = {
      when = "jj root --ignore-working-copy";
      command = "jj log -r 'heads(::@ & bookmarks())' --no-graph --ignore-working-copy -T 'bookmarks.map(|b| b.name()).join(\" \")'";
      format = "${separator}[${branchIcon} $output]($style)";
      style = "fg:#BB9AF7";
      require_repo = false;
      shell = [ "sh" ];
    };
  };

  # Official LSP plugins per modules.dev.lang.<name>.
  lspPlugins = {
    cc = "clangd-lsp";
    go = "gopls-lsp";
    java = "jdtls-lsp";
    javascript = "typescript-lsp";
    kotlin = "kotlin-lsp";
    lua = "lua-lsp";
    python = "pyright-lsp";
    ruby = "ruby-lsp";
    rust = "rust-analyzer-lsp";
  };

  # Claude Code has no Cursor Custom Mode, so this hook keeps poteto-mode on
  # for the rest of a session once the user starts it with /pstack:poteto-mode.
  poteto-mode = pkgs.writeShellScript "poteto-mode" ''
    input=$(cat)
    session=$(printf '%s' "$input" | ${getExe pkgs.jq} -r '.session_id // empty')
    [ -n "$session" ] || exit 0
    flag="$HOME/.claude/poteto-mode/$session"
    if printf '%s' "$input" | ${getExe pkgs.jq} -e '.prompt | test("^/(pstack:)?poteto-mode(\\s|$)")' >/dev/null; then
      mkdir -p "''${flag%/*}" && touch "$flag"
      exit 0
    fi
    [ -e "$flag" ] || exit 0
    root=$(${getExe pkgs.jq} -r '.plugins["pstack@cursor-plugins"][0].installPath // empty' \
      "$HOME/.claude/plugins/installed_plugins.json" 2>/dev/null)
    [ -n "$root" ] || exit 0
    echo "The user started poteto-mode in this session: work this message under it, whether or not they name it again. If its skill text is no longer in your context, read \`$root/skills/poteto-mode/SKILL.md\`."
  '';

  convertMcpServer =
    name:
    { transport, ... }@server:
    if transport == "stdio" then
      {
        inherit (server) command args env;
        type = "stdio";
      }
    else if transport == "sse" || transport == "http" then
      {
        inherit (server) url headers;
        type = transport;
      }
    else
      throw "Unknown transport type ${transport} for MCP server ${name}";
in
{
  options.modules.ai.claude = {
    enable = mkEnableOption "Claude Code and Claude Desktop";

    cship = {
      enable = mkEnableOption "cship";
      package = mkPackageOption perSystem.self "cship" { };
    };
  };

  config = mkIf cfg.enable {
    programs.claude-code = {
      enable = true;
      package = perSystem.llm-agents-nix.claude-code;
      # Claude Code writes TUI setting changes back to settings.json, so it must stay writable.
      mutableSettings = true;
      settings = {
        autoMemoryEnabled = false;
        # Drop Claude Code's built-in commit/PR workflow instructions from the
        # system prompt; `context` below replaces them with skill dispatch and
        # the standing rules.
        includeGitInstructions = false;
        env = {
          # Connect Claude in Chrome in every session, as --chrome does.
          CLAUDE_CODE_ENABLE_CFC = "1";
          CLAUDE_CODE_IDE_SKIP_AUTO_INSTALL = "1";
          DISABLE_AUTOUPDATER = "1";
          # DISABLE_AUTOUPDATER above also turns off the plugin auto-update
          # pass; this re-enables it for the marketplaces declared below.
          FORCE_AUTOUPDATE_PLUGINS = "1";
        };
        # Skill repos are consumed through Claude Code's plugin mechanism
        # instead of modules.ai.skillPaths: enabled plugins that aren't cached
        # yet are fetched automatically after session start, and marketplaces
        # with autoUpdate follow their repos without a rebuild.
        extraKnownMarketplaces = {
          sei40kr = {
            source = {
              source = "github";
              repo = "sei40kr/skills";
            };
            autoUpdate = true;
          };
          anthropic-agent-skills = {
            source = {
              source = "github";
              repo = "anthropics/skills";
            };
            autoUpdate = true;
          };
          yomiyasu = {
            source = {
              source = "github";
              repo = "nanaism/yomiyasu";
            };
            autoUpdate = false;
          };
          cursor-plugins = {
            source = {
              source = "github";
              repo = "cursor/plugins";
            };
            autoUpdate = true;
          };
          # cursor/plugins lists only pstack for Claude Code, so cursor-team-kit,
          # whose skills pstack calls, is declared here. A plugin without a
          # version follows the repo's commits.
          cursor-extras = {
            source = {
              source = "settings";
              name = "cursor-extras";
              plugins = [
                {
                  name = "cursor-team-kit";
                  source = {
                    source = "git-subdir";
                    url = "cursor/plugins";
                    path = "cursor-team-kit";
                  };
                }
              ];
            };
            autoUpdate = true;
          };
        };
        enabledPlugins = {
          "sei40kr-skills@sei40kr" = true;
          "document-skills@anthropic-agent-skills" = true;
          "example-skills@anthropic-agent-skills" = true;
          "claude-api@anthropic-agent-skills" = true;
          "academy-guide@anthropic-agent-skills" = false;
          "discernment-nudge@anthropic-agent-skills" = false;
          "yomiyasu@yomiyasu" = true;
          "pstack@cursor-plugins" = true;
          "cursor-team-kit@cursor-extras" = true;
        }
        // mapAttrs' (
          lang: plugin:
          nameValuePair "${plugin}@claude-plugins-official" config.modules.dev.lang.${lang}.enable
        ) lspPlugins;
        permissions = {
          allow =
            (map (cmd: "Bash(${cmd} *)") aiCfg.permissions.allowedCommandPrefixes)
            ++ (map (domain: "WebFetch(domain:${domain})") aiCfg.permissions.allowedFetchDomains)
            ++ (flatten (
              mapAttrsToList (
                name: server: map (tool: "mcp__plugin_hm_${name}__${tool}") server.allowedTools
              ) mcpCfg
            ))
            ++ [
              # A commit is a reversible, safe operation.
              "Bash(git commit:*)"
              # Only reads Claude Code transcripts.
              "Bash(claude-history agent *)"
            ];
          deny =
            (map (cmd: "Bash(${cmd} *)") aiCfg.permissions.deniedCommandPrefixes)
            ++ (flatten (
              mapAttrsToList (
                name: server: map (tool: "mcp__plugin_hm_${name}__${tool}") server.deniedTools
              ) mcpCfg
            ))
            ++ [
              # Claude Code tends to reach for `git add .` / `git add -A` and
              # end up committing files that should not be committed. Force it
              # to stage files explicitly by name.
              "Bash(git add .)"
              "Bash(git add -A)"
            ];
          # pstack's skills read each other with Read and Glob from the plugin
          # cache, outside the working directory.
          additionalDirectories = [ "~/.claude/plugins/cache/cursor-plugins/pstack" ];
        };
        hooks.UserPromptSubmit = [
          {
            hooks = [
              {
                type = "command";
                command = "${poteto-mode}";
              }
            ];
          }
        ];
        # Commit signing talks to gpg-agent and keyboxd over Unix sockets.
        # Linux seccomp cannot allow sockets by path, so allow them all.
        sandbox.network.allowAllUnixSockets = true;
        language = "japanese";
        theme = "custom:tokyo-night";
        tui = "default";
      }
      // optionalAttrs cfg.cship.enable {
        statusLine = {
          type = "command";
          command = "STARSHIP_CONFIG=${cshipConfig} STARSHIP_SHELL=unknown PATH=${makeBinPath [ pkgs.starship ]}:$PATH ${getExe cfg.cship.package} --config ${cshipConfig}";
          padding = 0;
        };
      };
      mcpServers = mapAttrs convertMcpServer mcpCfg;
      skills = "${pkgs.symlinkJoin {
        name = "claude-code-skills";
        paths = [
          aiCfg._combinedSkillsPath
          "${inputs.claude-history}/skills"
          ./skills
        ];
      }}";

      # Standing rules, written to ~/.claude/CLAUDE.md. The workflows live in
      # the sei40kr/skills plugin; this block only dispatches to them and
      # states what must hold even when no skill is running. pstack's worktree
      # agents run in the cloud, as Cursor's cloud agents did, and fall back to
      # workmux (so the operator can watch each session) for repositories the
      # cloud cannot clone, such as intranet ones.
      context = ''
        # pstack

        @~/.claude/pstack-models.md

        Run an agent a pstack skill puts in its own worktree in a Claude Code cloud session: an `Agent` call with `isolation: "remote"`.
        The cloud clones the repository from GitHub, so the brief names a base commit already on `origin`, and the agent pushes its branch for you to fetch and review.
        ${
          if workmuxCfg.enable then
            ''
              When `origin` is not on github.com, the base is not pushed, or the cloud dispatch fails, run the agent with workmux instead: `workmux add <branch> -b -P <brief-file>` from the repository root, not `isolation: "worktree"`.
              `--pr <number>` or `--base <commit>` picks the checkout.
              The brief names a report file outside the worktree.
              Wait with `workmux wait <handle>`, read the report, then run `workmux remove -f --keep-branch <handle>` unless the agent owns an open PR.
            ''
          else
            ''
              When `origin` is not on github.com, the base is not pushed, or the cloud dispatch fails, use `isolation: "worktree"` instead.
            ''
        }
        # Version control

        Use `jj` when the repository has a `.jj` directory, even next to `.git`; otherwise `git`.
        ${
          if workmuxCfg.enable then
            ''
              Make a separate checkout with `workmux add` even in a jj repository, never `jj workspace add` into a temporary or scratchpad directory; workmux makes a git worktree, so use `git` inside it.
              Only when the repository has no `.git` for workmux to use, run `jj workspace add --name <name> <repo-parent>/<repo-name>__worktrees/<name>`, where workmux looks for worktrees.
            ''
          else
            ''
              Create a jj workspace where workmux looks for worktrees, `<repo-parent>/<repo-name>__worktrees/<name>`, with `jj workspace add --name <name> <path>`, never in a temporary or scratchpad directory; add `--colocate` when the repository has `.git` and `jj workspace add --help` lists it.
            ''
        }

        Follow the `sei40kr-skills:commit` skill for commits and amends instead of improvising.

        Whether or not a skill is running:
        - Commit the changes you made with the `sei40kr-skills:commit` skill as soon as the task is done, without asking; the user reviews your work as that commit's diff. Commit only hunks you wrote this session; leave the user's uncommitted changes (in `@` for jj) untouched unless they ask.
        - End every commit message with a `Co-Authored-By: <your model name> <noreply@anthropic.com>` trailer.
        - End every pull request body with `🤖 Generated with [Claude Code](https://claude.com/claude-code)`.
        - Never run destructive commands (`reset --hard`, `checkout .`, `restore .`, `clean -f`, `branch -D`, `jj abandon`, `jj restore`), change git/jj config, or skip hooks (`--no-verify`, `--no-gpg-sign`) unless the user asks for that exact action.
        - Never run interactive commands: no `-i` flags, and pass `-m` to every command that would otherwise open an editor.
        - Never bulk-stage with `git add -A` or `git add .`; the harness denies them.
      '';
    };

    # nixpkgs' cargo setup hook makes onig_sys, zstd-sys, and libsqlite3-sys
    # link system libraries, which the upstream derivation does not provide.
    home.packages = [
      (perSystem.claude-history.default.overrideAttrs (old: {
        nativeBuildInputs = old.nativeBuildInputs ++ [ pkgs.pkg-config ];
        buildInputs = old.buildInputs ++ [
          pkgs.oniguruma
          pkgs.sqlite
          pkgs.zstd
        ];
      }))
      perSystem.llm-agents-nix.claude-desktop
    ];

    # Enable remote control by overriding the wrapper's telemetry-disabling env var
    home.sessionVariables.DISABLE_NON_ESSENTIAL_MODEL_CALLS = "";

    home.activation.claudeCodeDoctor = lib.hm.dag.entryAfter [ "claudeCodeSettings" ] ''
      invalid=$(cd ~ && ${config.programs.claude-code.finalPackage}/bin/claude doctor </dev/null 2>&1 \
        | ${pkgs.gawk}/bin/awk '/^Invalid settings$/ { p = 1 } p && /^$/ { exit } p') || true
      if [[ -n $invalid ]]; then
        warnEcho "claude doctor found invalid settings:"
        echo "$invalid" >&2
      fi
    '';

    home.file.".claude/themes/tokyo-night.json".text =
      let
        # tokyonight.nvim "night" palette, named as in tokyonight.nvim.
        c = {
          bg = "#1a1b26";
          bg_dark = "#16161e";
          bg_highlight = "#292e42";
          bg_visual = "#283457";
          fg = "#c0caf5";
          fg_dark = "#a9b1d6";
          fg_gutter = "#3b4261";
          dark5 = "#737aa2";
          blue = "#7aa2f7";
          cyan = "#7dcfff";
          magenta = "#bb9af7";
          magenta2 = "#ff007c";
          purple = "#9d7cd8";
          orange = "#ff9e64";
          yellow = "#e0af68";
          green = "#9ece6a";
          green1 = "#73daca";
          red = "#f7768e";
          # diff.delete and delta extra's minus-emph-style. Their add sides
          # blend teal green2, which reads as blue, so green is blended at the
          # same 25% and 45% instead.
          diff_add = "#3b4837";
          diff_delete = "#4a272f";
          delta_add = "#556c45";
          delta_delete = "#713137";
          # terminal.*_bright
          blue_bright = "#8db0ff";
          magenta_bright = "#c7a9ff";
          yellow_bright = "#faba4a";
          green_bright = "#9fe044";
          red_bright = "#ff899d";
        };

        # Not in tokyonight.nvim: tinted 30% toward white.
        orange_shimmer = "#ffbb92";
        purple_shimmer = "#baa3e4";

        # The built-in dark theme's brand colors.
        claude = "#d77757";
        claude_shimmer = "#eb9f7f";
      in
      builtins.toJSON {
        name = "Tokyo Night";
        base = "dark";
        overrides = {
          text = c.fg;
          inverseText = c.bg;
          inactive = c.fg_dark;
          inactiveShimmer = c.fg;
          subtle = c.dark5;

          inherit claude;
          claudeShimmer = claude_shimmer;
          clawd_body = claude;
          clawd_background = c.bg;
          briefLabelClaude = claude;
          briefLabelYou = c.blue;
          claudeBlue_FOR_SYSTEM_SPINNER = c.blue;
          claudeBlueShimmer_FOR_SYSTEM_SPINNER = c.blue_bright;

          permission = c.blue;
          permissionShimmer = c.blue_bright;
          suggestion = c.blue;
          remember = c.blue;
          professionalBlue = c.blue;
          ide = c.blue;
          background = c.cyan;
          promptBorder = c.blue;
          promptBorderShimmer = c.blue_bright;

          planMode = c.green1;
          autoAccept = c.magenta;
          autoAcceptShimmer = c.magenta_bright;
          skill = c.magenta;
          merged = c.magenta;
          effortUltra = c.magenta;
          bashBorder = c.magenta2;
          fastMode = c.orange;
          fastModeShimmer = orange_shimmer;

          success = c.green;
          error = c.red;
          warning = c.yellow;
          warningShimmer = c.yellow_bright;
          chromeYellow = c.yellow;

          diffAdded = c.diff_add;
          diffRemoved = c.diff_delete;
          diffAddedWord = c.delta_add;
          diffRemovedWord = c.delta_delete;
          # green/red1 blended into bg at 12%
          diffAddedDimmed = "#2a302e";
          diffRemovedDimmed = "#31212a";

          userMessageBackground = c.bg_highlight;
          userMessageBackgroundHover = c.fg_gutter;
          composerSidebarBackground = c.bg_dark;
          selectionBg = c.bg_visual;
          bashMessageBackgroundColor = "#31182f"; # magenta2 10%
          memoryBackgroundColor = "#242d3c"; # cyan 10%

          rate_limit_fill = c.blue;
          rate_limit_empty = c.fg_gutter;

          red_FOR_SUBAGENTS_ONLY = c.red;
          blue_FOR_SUBAGENTS_ONLY = c.blue;
          green_FOR_SUBAGENTS_ONLY = c.green;
          yellow_FOR_SUBAGENTS_ONLY = c.yellow;
          purple_FOR_SUBAGENTS_ONLY = c.purple;
          orange_FOR_SUBAGENTS_ONLY = c.orange;
          pink_FOR_SUBAGENTS_ONLY = c.magenta2;
          cyan_FOR_SUBAGENTS_ONLY = c.cyan;

          rainbow_red = c.red;
          rainbow_orange = c.orange;
          rainbow_yellow = c.yellow;
          rainbow_green = c.green;
          rainbow_blue = c.blue;
          rainbow_indigo = c.purple;
          rainbow_violet = c.magenta;
          rainbow_red_shimmer = c.red_bright;
          rainbow_orange_shimmer = orange_shimmer;
          rainbow_yellow_shimmer = c.yellow_bright;
          rainbow_green_shimmer = c.green_bright;
          rainbow_blue_shimmer = c.blue_bright;
          rainbow_indigo_shimmer = purple_shimmer;
          rainbow_violet_shimmer = c.magenta_bright;
        };
      };

    # Claude.app cannot replace itself in the read-only store.
    targets.darwin.defaults."com.anthropic.claudefordesktop" = mkIf isDarwin {
      disableAutoUpdates = true;
    };
  };
}
