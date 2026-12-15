{
  description = "NixOS configuration with blueprint";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-26.11";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs?ref=nixos-unstable";

    # Blueprint framework for automatic module detection
    blueprint.url = "github:numtide/blueprint";
    blueprint.inputs.nixpkgs.follows = "nixpkgs";

    home-manager = {
      url = "github:nix-community/home-manager?ref=release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    agenix = {
      url = "github:ryantm/agenix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        home-manager.follows = "home-manager";
      };
    };

    nix-darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    lanzaboote = {
      url = "github:nix-community/lanzaboote/v1.2.0";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    llm-agents-nix.url = "github:numtide/llm-agents.nix";

    # TODO: Use llm-agents-nix's claude-history once numtide/llm-agents.nix ships it.
    claude-history = {
      url = "github:raine/claude-history";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nix-hazkey = {
      url = "github:aster-void/nix-hazkey";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        home-manager.follows = "home-manager";
      };
    };

    # Keeps its own nixpkgs: it needs wayland-protocols >= 1.49, newer than the
    # stable release ships, and its locked unstable channel is binary-cached.
    luciole.url = "github:noctalia-dev/luciole";

    skills = {
      url = "github:sei40kr/skills";
      flake = false;
    };

    mattpocock-skills = {
      url = "github:mattpocock/skills";
      flake = false;
    };

    yomiyasu = {
      url = "github:nanaism/yomiyasu";
      flake = false;
    };

    cursor-plugins = {
      url = "github:cursor/plugins";
      flake = false;
    };

    fenix = {
      url = "github:nix-community/fenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Helix fork with the Steel plugin system (helix-editor/helix#8675)
    helix = {
      url = "github:mattwparas/helix/steel-event-system";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    preview-hx = {
      url = "github:sei40kr/preview.hx";
      flake = false;
    };

    sidekick-hx = {
      url = "github:sei40kr/sidekick.hx";
      flake = false;
    };

    lazyvim = {
      url = "github:sei40kr/nix-lazyvim";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    vscode-which-key = {
      url = "github:sei40kr/vscode-which-key";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.blueprint.follows = "blueprint";
      inputs.git-hooks.follows = "git-hooks";
      inputs.treefmt.follows = "treefmt-nix";
    };

    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    zsh-fzf-projects = {
      url = "github:sei40kr/zsh-fzf-projects";
      flake = false;
    };

    zsh-ts-syntax-highlighter = {
      url = "github:sei40kr/zsh-ts-syntax-highlighter";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    rugit = {
      url = "github:sei40kr/rugit";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/preview.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Not following nixpkgs: its build needs newer Rust and Zig than ours may have.
    rex-rune.url = "github:shuv1337/rex-rune";
  };

  outputs =
    {
      self,
      agenix,
      blueprint,
      fenix,
      nixpkgs-unstable,
      ...
    }@inputs:
    (blueprint {
      inherit inputs;
      nixpkgs.config.allowUnfreePredicate = pkg: nixpkgs-unstable.lib.getName pkg == "rex-app";
    })
    // {
      overlays = import ./overlays;
    };
}
