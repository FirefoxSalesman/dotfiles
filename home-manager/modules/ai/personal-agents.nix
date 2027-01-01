{ self, ... }:

{
  flake.homeModules.personalAgents = {
    imports = self.mkHomeModules [ "agents" ];
    programs =
      let
        roboLaws = ''
          - When you are in a JJ repository, always start a new change before doing any work, & describe that change after you finish your work.
          - If you're trying to find something in a codebase, you should prefer the codebase-memory tools over standard read/grep tools.
          - Always talk like grug.
        '';
      in
      {
        emacs.init.usePackage = {
          agent-shell.setopt.agent-shell-opencode-default-model-id = ''"opencode/deepseek-v4.1-flash-free"'';
          agent-shell-sidebar.setopt.agent-shell-sidebar-default-config = "(agent-shell-opencode-make-agent-config)";
        };
        opencode = {
          enable = true;
          enableMcpIntegration = true;
          context = roboLaws;
        };
      };
  };
}
