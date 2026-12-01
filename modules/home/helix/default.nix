{
  config,
  inputs,
  lib,
  perSystem,
  ...
}:

let
  inherit (lib)
    concatLists
    filter
    genAttrs
    mapAttrs
    mapAttrsToList
    mkEnableOption
    mkIf
    optionalAttrs
    recursiveUpdate
    unique
    zipAttrs
    ;

  editorsCfg = config.modules.editors;
  cfg = editorsCfg.helix;
  termColorschemesCfg = config.modules.term.colorschemes;

  # Neovim filetype -> Helix language name. Filetypes Helix has no language
  # for (cuda, objc, quarto, …) are left out, since Helix rejects unknown
  # languages.
  helixLanguages = {
    bash = "bash";
    bib = "bibtex";
    c = "c";
    cpp = "cpp";
    go = "go";
    gomod = "gomod";
    gotmpl = "gotmpl";
    gowork = "gowork";
    haskell = "haskell";
    javascript = "javascript";
    javascriptreact = "jsx";
    kotlin = "kotlin";
    lean = "lean";
    lua = "lua";
    nix = "nix";
    python = "python";
    quint = "quint";
    r = "r";
    rmd = "rmarkdown";
    rust = "rust";
    sh = "bash";
    terraform = "hcl";
    terraform-vars = "tfvars";
    tex = "latex";
    typescript = "typescript";
    typescriptreact = "tsx";
    vue = "vue";
  };

  # { <helix language> = [ <server name> … ]; }
  languageServers = mapAttrs (_: unique) (
    zipAttrs (
      concatLists (
        mapAttrsToList (
          name: server:
          map (ft: { ${helixLanguages.${ft}} = name; }) (filter (ft: helixLanguages ? ${ft}) server.filetypes)
        ) editorsCfg.lspServers
      )
    )
  );

  noOps = keys: genAttrs keys (_: "no_op");

  # Helix defaults LazyVim and Vim have no counterpart for
  resetKeys = {
    normal = {
      # Surround moved to gs
      m = noOps [
        "d"
        "r"
        "s"
      ];
      # Helix's sticky view mode, where Vim's Z has only ZZ/ZQ
      Z = noOps [
        "/"
        "?"
        "b"
        "backspace"
        "c"
        "C-b"
        "C-d"
        "C-f"
        "C-u"
        "down"
        "j"
        "k"
        "m"
        "N"
        "n"
        "pagedown"
        "pageup"
        "space"
        "t"
        "up"
        "z"
      ];
      space = noOps [
        "'"
        "?"
        "A-c"
        "a"
        "C"
        "D"
        "F"
        "G"
        "h"
        "j"
        "k"
        "p"
        "P"
        "r"
        "R"
        "S"
        "y"
        "Y"
      ];
    };
    select.m = noOps [
      "d"
      "r"
      "s"
    ];
  };

  # Vim's <C-w> keys that Helix's window mode lacks
  windowBindings = {
    c = "wclose";
    n = "hsplit_new";
    W = "rotate_view_reverse";
  };

  bindings = {
    normal = {
      H = "goto_previous_buffer";
      L = "goto_next_buffer";
      K = "hover";
      # flash.nvim
      s = "goto_word";
      "C-h" = "jump_view_left";
      "C-j" = "jump_view_down";
      "C-k" = "jump_view_up";
      "C-l" = "jump_view_right";
      "C-s" = ":write";
      "C-w" = windowBindings;
      "[" = {
        b = "goto_previous_buffer";
        c = "goto_prev_class";
        h = "goto_prev_change";
        H = "goto_first_change";
      };
      "]" = {
        b = "goto_next_buffer";
        c = "goto_next_class";
        h = "goto_next_change";
        H = "goto_last_change";
      };
      g = {
        I = "goto_implementation";
        K = "signature_help";
        c.c = "toggle_comments";
        # mini.surround
        s = {
          a = "surround_add";
          d = "surround_delete";
          r = "surround_replace";
        };
      };
      # The Z node stays sticky, so after closing one of several splits,
      # <Esc> leaves it.
      Z = {
        Z = ":write-quit";
        Q = ":quit!";
      };
      space = {
        space = "file_picker";
        "," = "buffer_picker";
        "/" = "global_search";
        "`" = "goto_last_accessed_file";
        minus = "hsplit";
        "|" = "vsplit";
        e = "file_explorer";
        E = "file_explorer_in_current_directory";
        b = {
          b = "goto_last_accessed_file";
          d = ":buffer-close";
          o = ":buffer-close-others";
        };
        c = {
          a = "code_action";
          f = ":format";
          r = "rename_symbol";
        };
        # nvim-dap (LazyVim dap.core extra)
        d = {
          a = "dap_launch";
          b = "dap_toggle_breakpoint";
          B = "dap_edit_condition";
          c = "dap_continue";
          i = "dap_step_in";
          o = "dap_step_out";
          O = "dap_next";
          P = "dap_pause";
          t = "dap_terminate";
        };
        f = {
          b = "buffer_picker";
          e = "file_explorer";
          E = "file_explorer_in_current_directory";
          f = "file_picker";
          F = "file_picker_in_current_directory";
          n = ":new";
        };
        g = {
          s = "changed_file_picker";
          h.r = ":reset-diff-change";
        };
        q.q = ":quit-all";
        s = {
          C = "command_palette";
          d = "workspace_diagnostics_picker";
          D = "diagnostics_picker";
          g = "global_search";
          j = "jumplist_picker";
          R = "last_picker";
          s = "lsp_or_syntax_symbol_picker";
          S = "lsp_or_syntax_workspace_symbol_picker";
        };
        u = {
          d = ":toggle end-of-line-diagnostics hint disable";
          f = ":toggle auto-format";
          g = ":toggle indent-guides.render";
          i = ":tree-sitter-highlight-name";
          I = ":tree-sitter-subtree";
          h = ":toggle lsp.display-inlay-hints";
          L = ":toggle line-number relative absolute";
          w = ":toggle soft-wrap.enable";
        };
        w = windowBindings // {
          d = "wclose";
        };
        x = {
          x = "workspace_diagnostics_picker";
          X = "diagnostics_picker";
        };
      };
    };
    select = {
      # flash.nvim
      s = "goto_word";
      g = {
        c = "toggle_comments";
        # mini.surround
        s = {
          a = "surround_add";
          d = "surround_delete";
          r = "surround_replace";
        };
      };
      space = {
        c.f = "format_selections";
        g.h.r = ":reset-diff-change";
      };
    };
    insert = {
      j.k = "normal_mode";
      "C-k" = "signature_help";
      "C-s" = [
        "normal_mode"
        ":write"
      ];
    };
  };
in
{
  options.modules.editors.helix = {
    enable = mkEnableOption "Helix";
  };

  config = mkIf cfg.enable {
    programs.helix = {
      enable = true;
      # The fork's flake leaves the plugin system off
      package =
        (perSystem.helix.default.override {
          grammarOverlays = [
            (_: prev: {
              # TODO: Drop once the pinned Perl grammar includes
              # https://github.com/tree-sitter-perl/tree-sitter-perl/pull/220; its bsearch.c
              # collides with glibc 2.44's bsearch macro.
              perl = prev.perl.overrideAttrs {
                postPatch = ''
                  rm src/bsearch.c
                  substituteInPlace src/tsp_unicode.h \
                    --replace-fail '#include "bsearch.c"' ""
                '';
              };
            })
          ];
        }).overrideAttrs
          { cargoBuildFeatures = [ "steel" ]; };
      settings = {
        theme = termColorschemesCfg.themes.${termColorschemesCfg.active}.helix;
        editor = {
          line-number = "relative";
          cursorline = true;
          default-yank-register = "+";
          cursor-shape = {
            normal = "block";
            insert = "bar";
            select = "block";
          };
          kitty-keyboard-protocol = "disabled";
          bufferline = "multiple";
          lsp.display-inlay-hints = true;
          # LazyVim: diagnostics as virtual text at the end of every line
          end-of-line-diagnostics = "hint";
          inline-diagnostics.cursor-line = "disable";
        };
        keys = recursiveUpdate resetKeys bindings;
      };
      languages = {
        language-server = mapAttrs (
          _: server:
          {
            inherit (server) command args;
          }
          // optionalAttrs (server.initOptions != { } || server.settings != { }) {
            config = server.initOptions // server.settings;
          }
        ) editorsCfg.lspServers;
        language = mapAttrsToList (name: language-servers: {
          inherit name language-servers;
        }) languageServers;
      };
    };

    xdg.configFile."helix/helix.scm".text = ''
      (require "preview-hx/preview.scm")
      (provide preview preview-stop)
      (require "rename-file.scm")
      (provide rename-file)
      (require "sidekick-hx/sidekick.scm")
      (provide sidekick-send-file
               sidekick-send-selection
               sidekick-attach
               sidekick-detach)
    '';
    xdg.configFile."helix/init.scm".text = ''
      (require (only-in "helix/keymaps.scm" keymap))
      (require (only-in "preview-hx/preview.scm" preview))
      (require "auto-reload.scm")

      ;; Plugin commands are bound here rather than in config.toml, where the
      ;; key help labels them "Undocumented plugin command"; a Steel keymap
      ;; shows the first line of their @doc instead.

      ;; preview.hx, for the lang.markdown extra's Markdown Preview
      (keymap (global) (normal (space (c (p ":preview")))))

      (keymap (global) (normal (space (c (R ":rename-file")))))

      ;; sidekick.hx, for the ai.sidekick extra. sidekick.nvim's toggle, prompt
      ;; and focus keys have no sidekick.hx command. In normal mode the
      ;; selection covers the cursor line, so <leader>at sends that line.
      (keymap (global)
              (normal (space (a (s ":sidekick-attach")
                                (d ":sidekick-detach")
                                (f ":sidekick-send-file")
                                (t ":sidekick-send-selection"))))
              (select (space (a (t ":sidekick-send-selection")
                                (v ":sidekick-send-selection")))))
    '';
    xdg.configFile."helix/auto-reload.scm".source = ./auto-reload.scm;
    xdg.configFile."helix/rename-file.scm".source = ./rename-file.scm;
    xdg.dataFile."steel/cogs/preview-hx".source = inputs.preview-hx;
    xdg.dataFile."steel/cogs/sidekick-hx".source = inputs.sidekick-hx;
  };
}
