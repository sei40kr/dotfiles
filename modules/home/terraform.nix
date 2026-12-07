{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib) mkEnableOption mkIf;
  cfg = config.modules.dev.tools.terraform;
in
{
  options.modules.dev.tools.terraform = {
    enable = mkEnableOption "Terraform development tools";
  };

  config = mkIf cfg.enable {
    home.packages = with pkgs; [
      terraform
      tflint
    ];

    home.shellAliases = {
      tf = "terraform";
      tfa = "terraform apply";
      tfd = "terraform destroy";
      tff = "terraform fmt";
      tfi = "terraform init";
      tfp = "terraform plan";
      tfv = "terraform validate";
    };

    programs.mcp.servers.terraform.command = "${pkgs.terraform-mcp-server}/bin/terraform-mcp-server";

    modules.editors.lspServers.terraformls = rec {
      package = pkgs.terraform-ls;
      command = "${package}/bin/terraform-ls";
      args = [ "serve" ];
      filetypes = [
        "terraform"
        "terraform-vars"
      ];
      rootMarkers = [
        ".terraform"
        ".git"
      ];
    };

    programs.sheldon.settings.plugins.omz-terraform = {
      local = "${pkgs.oh-my-zsh}/share/oh-my-zsh/plugins/terraform";
      use = [ "*.plugin.zsh" ];
      apply = [ "defer" ];
    };
  };
}
