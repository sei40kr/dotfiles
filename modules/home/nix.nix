{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib) mkEnableOption mkIf;
  cfg = config.modules.dev.lang.nix;
in
{
  options.modules.dev.lang.nix = {
    enable = mkEnableOption "Nix development environment";
  };

  config = mkIf cfg.enable {
    home.packages = with pkgs; [
      nix-init
      nix-melt
      nurl
      nixfmt
      (mkIf pkgs.stdenv.hostPlatform.isLinux mcp-nixos)
      nil
      statix
    ];

    modules.ai.mcpServers = mkIf pkgs.stdenv.hostPlatform.isLinux {
      nixos = rec {
        transport = "stdio";
        package = pkgs.mcp-nixos;
        command = "${package}/bin/mcp-nixos";
        args = [ ];
      };
    };

    modules.editors.lspServers.nil_ls = rec {
      package = pkgs.nil;
      command = "${package}/bin/nil";
      filetypes = [ "nix" ];
      rootMarkers = [
        "flake.nix"
        ".git"
      ];
    };
  };
}
