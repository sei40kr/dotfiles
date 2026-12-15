# A VSCode profile that mimics LazyVim, shared by VSCode and its forks.
# A fork passes the leader keys and keybindings only it can provide.
{
  config,
  lib,
  perSystem,
  pkgs,
}:

let
  inherit (builtins) floor;
  inherit (lib)
    concatLists
    concatStrings
    filter
    listToAttrs
    mapAttrsToList
    nameValuePair
    optionals
    recursiveUpdate
    ;

  editorsCfg = config.modules.editors;
  termFont = config.modules.term.font;
  toPx = pt: floor (pt * editorsCfg.fonts.dpi / 72.0);

  # VSCode has no UI font size, only a zoom over the whole window, 1.2 times
  # per level from a 13px UI font. The editor and terminal font sizes are
  # divided by the zoom, so they still render at their own sizes.
  zoom = toPx editorsCfg.fonts.ui.size / 13.0;
  unzoomed = pt: toPx pt / zoom;
  # Nix has no logarithm: sum the atanh series, which converges fast near 1.
  ln =
    x:
    let
      y = (x - 1) / (x + 1);
      go = n: power: if n > 41 then 0 else power / n + go (n + 2) (power * y * y);
    in
    2 * go 1 y;

  # A key tree maps VSCodeVim keys to commands, to keys VSCodeVim replays, or
  # to groups of further keys. VSCodeVim takes its bindings from the tree, and
  # the which-key menu its labels.
  cmd = name: command: { inherit name command; };
  after = name: keys: {
    inherit name;
    after = keys;
  };
  group = name: bindings: {
    name = "+${name}";
    inherit bindings;
  };

  nodes =
    prefix: tree:
    concatLists (
      mapAttrsToList (
        key: node:
        let
          before = prefix ++ [ key ];
        in
        [ (node // { inherit before; }) ] ++ optionals (node ? bindings) (nodes before node.bindings)
      ) tree
    );
  toVimBindings =
    tree:
    map (
      node:
      {
        inherit (node) before;
      }
      // (if node ? command then { commands = [ node.command ]; } else { inherit (node) after; })
    ) (filter (node: !(node ? bindings)) (nodes [ ] tree));
  toLabels =
    tree:
    listToAttrs (map (node: nameValuePair (concatStrings node.before) node.name) (nodes [ ] tree));

  bind =
    when:
    mapAttrsToList (
      key: command: {
        inherit key command when;
      }
    );

  normal = "editorTextFocus && vim.mode == 'Normal'";
  insert = "editorTextFocus && vim.mode == 'Insert'";
  inList = "listFocus && !inputFocus && !treeFindOpen";

  baseLeader = {
    "<space>" = cmd "Find Files" "workbench.action.quickOpen";
    "," = cmd "Editors" "workbench.action.showAllEditorsByMostRecentlyUsed";
    "-" = cmd "Split Editor Down" "workbench.action.splitEditorDown";
    "." = cmd "Untitled File" "workbench.action.files.newUntitledFile";
    "/" = cmd "Grep" "workbench.action.quickTextSearch";
    ":" = cmd "Command Palette" "workbench.action.showCommands";
    "E" = cmd "Reveal in Explorer" "workbench.files.action.showActiveFileInExplorer";
    "L" = cmd "Release Notes" "update.showCurrentReleaseNotes";
    "`" = cmd "Switch to Other Editor" "workbench.action.openPreviousRecentlyUsedEditorInGroup";
    "e" = cmd "Explorer" "workbench.view.explorer";
    "l" = cmd "Extensions" "workbench.view.extensions";
    "n" = cmd "Notification History" "notifications.showList";
    "|" = cmd "Split Editor Right" "workbench.action.splitEditorRight";
    b = group "editor" {
      b = cmd "Switch to Other Editor" "workbench.action.openPreviousRecentlyUsedEditorInGroup";
      d = cmd "Close Editor" "workbench.action.closeActiveEditor";
      j = cmd "Pick Editor" "workbench.action.showEditorsInActiveGroup";
      l = cmd "Close Editors to the Left" "workbench.action.closeEditorsToTheLeft";
      o = cmd "Close Other Editors" "workbench.action.closeOtherEditors";
      p = cmd "Pin Editor" "workbench.action.pinEditor";
      r = cmd "Close Editors to the Right" "workbench.action.closeEditorsToTheRight";
    };
    c = group "code" {
      A = cmd "Source Action" "editor.action.sourceAction";
      S = cmd "References" "references-view.findReferences";
      a = cmd "Code Action" "editor.action.quickFix";
      c = cmd "Run CodeLens" "codelens.showLensesInCurrentLine";
      d = cmd "Line Problems" "editor.action.showHover";
      f = cmd "Format" "editor.action.formatDocument";
      o = cmd "Organize Imports" "editor.action.organizeImports";
      r = cmd "Rename" "editor.action.rename";
      s = cmd "Outline" "outline.focus";
    };
    f = group "file/find" {
      B = cmd "Editors (all)" "workbench.action.showAllEditors";
      E = cmd "Reveal in Explorer" "workbench.files.action.showActiveFileInExplorer";
      F = cmd "Find Files" "workbench.action.quickOpen";
      T = cmd "Terminal" "workbench.action.terminal.toggleTerminal";
      b = cmd "Editors" "workbench.action.showAllEditorsByMostRecentlyUsed";
      c = cmd "Settings" "workbench.action.openSettings";
      e = cmd "Explorer" "workbench.view.explorer";
      f = cmd "Find Files" "workbench.action.quickOpen";
      g = cmd "Find Files" "workbench.action.quickOpen";
      n = cmd "New File" "workbench.action.files.newUntitledFile";
      p = cmd "Workspaces" "workbench.action.openRecent";
      r = cmd "Recent" "workbench.action.openRecent";
      t = cmd "Terminal" "workbench.action.terminal.toggleTerminal";
    };
    g = group "git" {
      G = cmd "Source Control" "workbench.view.scm";
      d = cmd "Git Diff" "git.openChange";
      g = cmd "Source Control" "workbench.view.scm";
      s = cmd "Git Status" "workbench.view.scm";
      h = group "changes" {
        R = cmd "Discard File Changes" "git.clean";
        S = cmd "Stage File" "git.stage";
        d = cmd "Diff This" "git.openChange";
        p = cmd "Preview Change" "editor.action.dirtydiff.next";
        r = cmd "Revert Change" "git.revertSelectedRanges";
        s = cmd "Stage Change" "git.stageSelectedRanges";
        u = cmd "Unstage Change" "git.unstageSelectedRanges";
      };
    };
    q = group "quit" {
      q = cmd "Quit All" "workbench.action.quit";
    };
    s = group "search" {
      C = cmd "Commands" "workbench.action.showCommands";
      D = cmd "Problems" "workbench.actions.view.problems";
      G = cmd "Grep" "workbench.action.quickTextSearch";
      S = cmd "Workspace Symbols" "workbench.action.showAllSymbols";
      W = cmd "Word" "workbench.action.findInFiles";
      b = cmd "Find in Editor" "actions.find";
      c = cmd "Command Palette" "workbench.action.showCommands";
      d = cmd "Problems" "workbench.actions.view.problems";
      g = cmd "Grep" "workbench.action.quickTextSearch";
      k = cmd "Keyboard Shortcuts" "workbench.action.openGlobalKeybindings";
      r = cmd "Search and Replace" "workbench.action.replaceInFiles";
      s = cmd "Symbols" "workbench.action.gotoSymbol";
      w = cmd "Word" "workbench.action.findInFiles";
    };
    u = group "ui" {
      C = cmd "Color Themes" "workbench.action.selectTheme";
      Z = cmd "Toggle Maximize Editor Group" "workbench.action.toggleMaximizeEditorGroup";
      i = cmd "Inspect Editor Tokens" "editor.action.inspectTMScopes";
      n = cmd "Dismiss All Notifications" "notifications.clearAll";
      w = cmd "Toggle Wrap" "editor.action.toggleWordWrap";
      z = cmd "Toggle Zen Mode" "workbench.action.toggleZenMode";
    };
    w = group "editor groups" {
      "=" = cmd "Equally High and Wide" "workbench.action.evenEditorWidths";
      d = cmd "Close Editor Group" "workbench.action.closeEditorsAndGroup";
      h = cmd "Go to Left View" "workbench.action.navigateLeft";
      j = cmd "Go to Lower View" "workbench.action.navigateDown";
      k = cmd "Go to Upper View" "workbench.action.navigateUp";
      l = cmd "Go to Right View" "workbench.action.navigateRight";
      m = cmd "Toggle Maximize Editor Group" "workbench.action.toggleMaximizeEditorGroup";
      o = cmd "Close Other Editor Groups" "workbench.action.closeEditorsInOtherGroups";
      s = cmd "Split Editor Down" "workbench.action.splitEditorDown";
      v = cmd "Split Editor Right" "workbench.action.splitEditorRight";
      w = cmd "Other Editor Group" "workbench.action.focusNextGroup";
    };
    x = group "problems" {
      X = cmd "Problems" "workbench.actions.view.problems";
      x = cmd "Problems" "workbench.actions.view.problems";
    };
  };

  baseNormal = {
    H = cmd "Prev Editor" "workbench.action.previousEditor";
    K = cmd "Hover" "editor.action.showHover";
    L = cmd "Next Editor" "workbench.action.nextEditor";
    "[" = group "prev" {
      "<space>" = after "Add Blank Line Above" [
        "O"
        "<Esc>"
        "j"
      ];
      B = cmd "Move Editor Left" "workbench.action.moveEditorLeftInGroup";
      "[" = cmd "Prev Reference" "editor.action.wordHighlight.prev";
      b = cmd "Prev Editor" "workbench.action.previousEditor";
      d = cmd "Prev Problem" "editor.action.marker.prev";
      e = cmd "Prev Problem" "editor.action.marker.prev";
      h = cmd "Prev Change" "workbench.action.editor.previousChange";
      w = cmd "Prev Problem" "editor.action.marker.prev";
    };
    "]" = group "next" {
      "<space>" = after "Add Blank Line Below" [
        "o"
        "<Esc>"
        "k"
      ];
      B = cmd "Move Editor Right" "workbench.action.moveEditorRightInGroup";
      "]" = cmd "Next Reference" "editor.action.wordHighlight.next";
      b = cmd "Next Editor" "workbench.action.nextEditor";
      d = cmd "Next Problem" "editor.action.marker.next";
      e = cmd "Next Problem" "editor.action.marker.next";
      h = cmd "Next Change" "workbench.action.editor.nextChange";
      w = cmd "Next Problem" "editor.action.marker.next";
    };
    g = group "goto" {
      D = cmd "Goto Declaration" "editor.action.revealDeclaration";
      I = cmd "Goto Implementation" "editor.action.goToImplementation";
      K = cmd "Signature Help" "editor.action.triggerParameterHints";
      a = group "calls" {
        i = cmd "C[a]lls Incoming" "editor.showIncomingCalls";
        o = cmd "C[a]lls Outgoing" "editor.showOutgoingCalls";
      };
      r = cmd "References" "editor.action.goToReferences";
      # mini.surround's keys, onto VSCodeVim's vim-surround
      s = group "surround" {
        a = after "Add Surrounding" [
          "y"
          "s"
        ];
        d = after "Delete Surrounding" [
          "d"
          "s"
        ];
        r = after "Replace Surrounding" [
          "c"
          "s"
        ];
      };
      y = cmd "Goto T[y]pe Definition" "editor.action.goToTypeDefinition";
    };
  };

  baseVisual = {
    # Unlike VSCodeVim's < and >, these keep the selection, as LazyVim's <gv and >gv do.
    "<" = cmd "Outdent" "editor.action.outdentLines";
    ">" = cmd "Indent" "editor.action.indentLines";
    g = group "goto" {
      s = group "surround" {
        a = after "Add Surrounding" [ "S" ];
      };
    };
  };

  # Listed after the keys they shadow: when two bindings match, the later one wins.
  baseKeybindings =
    bind "${normal} || ${inList}" {
      "ctrl+h" = "workbench.action.navigateLeft";
      "ctrl+j" = "workbench.action.navigateDown";
      "ctrl+k" = "workbench.action.navigateUp";
      "ctrl+l" = "workbench.action.navigateRight";
      "ctrl+up" = "workbench.action.increaseViewHeight";
      "ctrl+down" = "workbench.action.decreaseViewHeight";
      "ctrl+left" = "workbench.action.decreaseViewWidth";
      "ctrl+right" = "workbench.action.increaseViewWidth";
    }
    ++ bind "editorTextFocus && !editorReadonly" {
      "alt+j" = "editor.action.moveLinesDownAction";
      "alt+k" = "editor.action.moveLinesUpAction";
    }
    # nvimacs's insert-mode keys, and LazyVim's signature help on ctrl+k
    ++ bind insert {
      "ctrl+a" = "cursorLineStart";
      "ctrl+e" = "cursorLineEnd";
      "ctrl+n" = "cursorDown";
      "ctrl+p" = "cursorUp";
      "alt+b" = "cursorWordStartLeft";
      "alt+f" = "cursorWordEndRight";
      "alt+d" = "deleteWordRight";
      "ctrl+k" = "editor.action.triggerParameterHints";
    }
    ++ bind "suggestWidgetVisible && textInputFocus" {
      "ctrl+j" = "selectNextSuggestion";
      "ctrl+k" = "selectPrevSuggestion";
      "ctrl+n" = "selectNextSuggestion";
      "ctrl+p" = "selectPrevSuggestion";
      "ctrl+y" = "acceptSelectedSuggestion";
      "ctrl+e" = "hideSuggestWidget";
    }
    ++ bind "inlineSuggestionVisible && editorTextFocus" {
      "ctrl+i" = "editor.action.inlineSuggest.commit";
    }
    ++ bind "codeActionMenuVisible" {
      "ctrl+j" = "selectNextCodeAction";
      "ctrl+k" = "selectPrevCodeAction";
    }
    ++ bind "inQuickOpen" {
      "ctrl+j" = "workbench.action.quickOpenSelectNext";
      "ctrl+k" = "workbench.action.quickOpenSelectPrevious";
    }
    ++ bind inList {
      h = "list.collapse";
      j = "list.focusDown";
      k = "list.focusUp";
      l = "list.select";
    }
    ++ bind "filesExplorerFocus && !inputFocus" {
      a = "explorer.newFile";
      "shift+a" = "explorer.newFolder";
      d = "deleteFile";
      m = "filesExplorer.cut";
      o = "revealFileInOS";
      p = "filesExplorer.paste";
      q = "workbench.action.closeSidebar";
      r = "renameFile";
      y = "filesExplorer.copy";
      "shift+z" = "workbench.files.action.collapseExplorerFolders";
    }
    ++ [
      {
        key = "ctrl+s";
        command = "runCommands";
        args.commands = [
          "workbench.action.files.save"
          "extension.vim_escape"
        ];
        when = "editorTextFocus";
      }
      {
        key = "ctrl+/";
        command = "workbench.action.terminal.toggleTerminal";
      }
    ];
in
{
  inherit cmd group;

  mkProfile =
    {
      leader ? { },
      keybindings ? [ ],
    }:
    let
      leaderKeys = group "leader" (recursiveUpdate baseLeader leader);
      normalKeys = baseNormal // {
        "<leader>" = leaderKeys;
      };
      visualKeys = baseVisual // {
        "<leader>" = leaderKeys;
      };
      escapeWithJk = [
        {
          before = [
            "j"
            "k"
          ];
          after = [ "<Esc>" ];
        }
      ];
    in
    {
      # VSCode and its extensions write settings back, e.g. when picking a theme.
      mutableUserSettings = true;
      # Updates come from Nix, or from whatever installs the app outside it.
      enableUpdateCheck = false;
      enableExtensionUpdateCheck = false;
      userSettings = {
        "editor.cursorBlinking" = "solid";
        "editor.cursorSurroundingLines" = 4;
        "editor.fontFamily" = "'${editorsCfg.fonts.code.name}', monospace";
        "editor.fontSize" = unzoomed editorsCfg.fonts.code.size;
        "editor.lineNumbers" = "relative";
        "editor.minimap.enabled" = false;
        "editor.renderLineHighlight" = "all";
        "editor.renderWhitespace" = "trailing";
        "editor.suggest.selectionMode" = "never";
        "editor.tabSize" = 2;
        # enableExtensionUpdateCheck only stops the periodic check.
        "extensions.autoUpdate" = false;
        "git.blame.editorDecoration.enabled" = true;
        "search.seedWithNearestWord" = true;
        "search.smartCase" = true;
        "terminal.integrated.fontFamily" = "'${termFont.name}', monospace";
        "terminal.integrated.fontSize" = unzoomed termFont.size;
        "window.zoomLevel" = ln zoom / ln 1.2;
        "workbench.activityBar.location" = "top";
        "workbench.colorTheme" = "Tokyo Night";

        "vim.highlightedyank.enable" = true;
        "vim.sneak" = true;
        "vim.sneakUseIgnorecaseAndSmartcase" = true;
        "vim.useSystemClipboard" = true;
        "vim.leader" = "<space>";
        "vim.normalModeKeyBindingsNonRecursive" = toVimBindings normalKeys;
        "vim.visualModeKeyBindingsNonRecursive" = toVimBindings visualKeys;
        "vim.insertModeKeyBindings" = escapeWithJk;
        "vim.commandLineModeKeyBindings" = escapeWithJk;

        "whichKey.labels" = toLabels normalKeys // toLabels visualKeys;
      };
      keybindings = baseKeybindings ++ keybindings;
      extensions = [
        pkgs.vscode-extensions.enkia.tokyo-night
        pkgs.vscode-extensions.vscodevim.vim
        perSystem.vscode-which-key.vscode-which-key
      ];
    };
}
