{ inputs, self, ... }:
{
  perSystem =
    { config, pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs = {
        agent-shell-sidebar = config.packages.agent-shell-sidebar;
        agent-ui = config.packages.agent-ui;
        agent-workspace = config.packages.agent-workspace;
      };
      packages = rec {
        agent-shell-sidebar = (
          epkgs.callPackage epkgs.trivialBuild rec {
            pname = "agent-shell-sidebar";
            version = "current";
            src = inputs.agent-shell-sidebar;

            propagatedUserEnvPkgs = with epkgs; [
              agent-shell
            ];

            buildInputs = propagatedUserEnvPkgs;
          }
        );
        agent-ui = (
          epkgs.callPackage epkgs.trivialBuild rec {
            pname = "agent-ui";
            version = "current";
            src = inputs.agent-ui;

            propagatedUserEnvPkgs = with epkgs; [
              agent-shell
              vui
            ];

            buildInputs = propagatedUserEnvPkgs;

            postInstall = ''
              cp -r bin skills assets $out/share/emacs/site-lisp/
              chmod +x $out/share/emacs/site-lisp/bin/agent-ui
            '';
          }
        );
        agent-workspace = (
          epkgs.callPackage epkgs.trivialBuild rec {
            pname = "agent-workspace";
            version = "current";
            src = inputs.agent-workspace;

            patches = [
              ../../patches/agent-workspace-obr.patch
              ../../patches/agent-workspace-jj.patch
            ];

            propagatedUserEnvPkgs = [
              epkgs.agent-shell
              agent-ui
            ];

            buildInputs = propagatedUserEnvPkgs;

            postInstall = ''
              cp -r bin starters $out/share/emacs/site-lisp/
              chmod +x $out/share/emacs/site-lisp/bin/agent-workspace
            '';
          }
        );
      };
    };

  flake.homeModules = {
    agents = { pkgs, ... }: {
      imports =
        with inputs;
        [
          agent-skills.homeManagerModules.default
        ]
        ++ self.mkKeyedModules [
          "markdown"
          "vertico"
        ];

      home.packages = [
        pkgs.pi-acp
        pkgs.cursor-cli
      ];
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
          sources.obr = {
            path = self;
            subdir = "skills";
          };
          skills.enable = [
            "caveman"
            "dired"
            "open"
            "select"
            "highlight"
            "describe"
            "emacsclient"
            "file-links"
            "obr"
          ];
          targets.agents.enable = true;
        };

        pi-coding-agent = {
          enable = true;
          models.providers = {
            ollama = {
              api = "openai-completions";
              apiKey = "ollama";
              baseUrl = "http://localhost:11434/v1";
              models = [
                { id = "qwen2.5:3b"; }
                { id = "lfm2.5:8b"; }
                { id = "nanbeige/Nanbeige4.3-3B:q4_k_m"; }
              ];
            };
          };
          settings = {
            defaultModel = "lfm2.5:8b";
            defaultProvider = "ollama";
            compaction = {
              enabled = true;
              keepRecentTokens = 20000;
              reserveTokens = 16384;
            };
          };
        };

        emacs.init.usePackage = {
          agent-shell = {
            enable = true;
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

          agent-shell-sidebar = {
            enable = true;
            generalOne.project-prefix-map.a = "'agent-shell-sidebar-toggle";
            setopt.agent-shell-sidebar-minimum-width = ''"25%"'';
          };
        };
      };
    };

    personalAgents = {
      imports = self.mkKeyedModules [ "agents" ];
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
    workAgents = { pkgs, ... }: {
      imports = self.mkKeyedModules [ "agents" ];
      programs.emacs.init.usePackage = {
        agent-shell-sidebar.setopt.agent-shell-sidebar-default-config = "(agent-shell-cursor-make-agent-config)";
        agent-shell.custom.agent-shell-cursor-acp-command = [
          ''"cursor-agent"''
          ''"acp"''
        ];

        agent-ui = {
          enable = true;
          after = [ "agent-shell" ];
          config = ''
            (agent-ui-mode 1)
              (with-eval-after-load 'evil
                (evil-set-initial-state 'agent-ui-canvas-mode 'emacs))
          '';
        };

        agent-workspace = {
          enable = true;
          extraPackages = [
            pkgs.jujutsu
            pkgs.obr
          ];
          setopt.agent-workspace-kind = "'cursor";
          generalOne.global-leader."PA" = "'agent-workspace-open";
        };
      };
    };
  };
}
