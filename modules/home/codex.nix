{
  config,
  lib,
  perSystem,
  ...
}:

let
  inherit (lib)
    mkEnableOption
    mkIf
    ;
  cfg = config.modules.ai.codex;
in
{
  options.modules.ai.codex = {
    enable = mkEnableOption "Codex";
  };

  config = mkIf cfg.enable {
    programs.codex = {
      enable = true;
      package = perSystem.llm-agents-nix.codex;
      enableMcpIntegration = true;
      settings = {
        tui = {
          notifications = true;
          notification_method = "osc9";
        };
      };
    };

    programs.mcp.enable = true;
  };
}
