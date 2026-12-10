{
  lib,
  config,
  perSystem,
  pkgs,
  inputs,
  ...
}:

let
  inherit (lib)
    mkOption
    types
    ;

  cfg = config.modules.ai;
in
{
  options.modules.ai = {
    skillPaths = mkOption {
      type = types.listOf (types.either types.path types.str);
      default = [ ];
      description = "List of skill directories to be combined and provided to AI tools";
      example = [
        ./skills
        "/home/user/custom-skills"
      ];
    };

    _combinedSkillsPath = mkOption {
      type = types.nullOr types.path;
      internal = true;
      readOnly = true;
      default = pkgs.symlinkJoin {
        name = "ai-skills";
        paths = cfg.skillPaths;
      };
      description = "Combined skills directory created from skillPaths list";
    };
  };

  config = {
    modules.ai.skillPaths = [
      "${perSystem.llm-agents-nix.git-surgeon}/share/skills/git-surgeon"
      ././skills
      # Only the upstream-planning skills: tstack and sei40kr/skills cover the
      # rest. The appended sections add a language choice and a repo ticket
      # template to the per-repo setup.
      (pkgs.runCommandLocal "mattpocock-skills" { } ''
        mkdir $out
        for skill in engineering/{domain-modeling,grill-with-docs,research,setup-matt-pocock-skills,to-spec,to-tickets,wayfinder} productivity/to-questionnaire; do
          cp -r ${inputs.mattpocock-skills}/skills/$skill $out/
        done
        chmod -R u+w $out
        cat ${./mattpocock-skills/setup-matt-pocock-skills.md} >> $out/setup-matt-pocock-skills/SKILL.md
        cat ${./mattpocock-skills/to-tickets.md} >> $out/to-tickets/SKILL.md
      '')
    ];

    home.packages = [
      perSystem.llm-agents-nix.git-surgeon
    ];
  };
}
