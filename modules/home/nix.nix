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

    programs.mcp.servers = mkIf pkgs.stdenv.hostPlatform.isLinux {
      nixos.command = "${pkgs.mcp-nixos}/bin/mcp-nixos";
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
