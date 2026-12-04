{ inputs, ... }:
{
  perSystem =
    {
      lib,
      pkgs,
      config,
      ...
    }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      packages.agent-shell-workspace = (
        epkgs.callPackage epkgs.trivialBuild rec {
          pname = "agent-shell-workspace";
          version = "current";
          src = inputs.agent-shell-workspace;

          propagatedUserEnvPkgs = with epkgs; [
            agent-shell
          ];

          buildInputs = propagatedUserEnvPkgs;
        }
      );
    };

  flake.homeModules = {
    ai = {
      imports = [ inputs.agent-skills.homeManagerModules.default ];

      programs = {
        agent-skills = {
          enable = true;
          sources.emacs = {
            path = inputs.emacs-skills;
            subdir = "skills";
          };
	  sources.grug = {
            path = inputs.grug-skill;
            # subdir = "caveman";
          };
          skills.enable = [
            "caveman"
            "dired"
            "open"
            "select"
            "highlight"
            "describe"
            "github-activity"
            "emacsclient"
            "file-links"
          ];
          targets.agents.enable = true;
        };

        emacs.init.usePackage = {
          agent-shell = {
            enable = true;
            custom.agent-shell-cursor-acp-command = [
              ''"cursor-agent"''
              ''"acp"''
            ];
            setopt.agent-shell-session-restore-verbosity = "'full";
            hook = [
              {
                namesDeferred = [ "agent-shell-mode" ];
                actions = [
                  "(lambda () (display-line-numbers-mode -1))"
                  "(local! completion-at-point-functions (list 'agent-shell--command-completion-at-point 'agent-shell--file-completion-at-point 'cape-file 'cape-dict 'cape-dabbrev))"
                ];
              }
            ];
            generalOne.global-leader = {
              "a" = "'(:ignore t)";
              "as" = "'agent-shell";
              "ar" = "'agent-shell-send-region";
            };
            config = ''
              (with-eval-after-load 'evil-collection-agent-shell
                  (efs/evil-collection-remap 'evil-collection-agent-shell-setup
                   'insert agent-shell-mode-map
                   "S-<return>" nil
                   "S-RET" nil))
            '';
          };

          ob-agent-shell = {
            enable = true;
            after = [
              "agent-shell"
              "org"
            ];
            babel = "agent-shell";
          };

          agent-shell-workspace = {
            enable = true;
            generalOne.project-prefix-map.a = "'agent-shell-workspace-toggle";
          };

          popper.setopt.popper-reference-buffers = [ "'agent-shell-mode" ];
        };
      };
    };

    personalAI.programs = {
      emacs.init.usePackage.agent-shell.setopt.agent-shell-opencode-default-model-id =
        ''"opencode/deepseek-v4.1-flash-free"'';
      opencode = {
        enable = true;
        enableMcpIntegration = true;
        context = ''
          - When you are in a JJ repository, always start a new change before doing any work, & describe that change after you finish your work.
          - If you're trying to find something in a codebase, you should prefer the codebase-memory tools over standard read/grep tools.
        '';
      };
    };
  };
}
