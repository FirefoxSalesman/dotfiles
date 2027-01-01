{ inputs, self, ... }:
{
  perSystem =
    { pkgs, ... }:
    {
      emacsOverlayAttrs.agent-shell-sidebar =
        let
          epkgs = pkgs.emacs.pkgs;
        in
        (epkgs.callPackage epkgs.trivialBuild rec {
          pname = "agent-shell-sidebar";
          version = "current";
          src = inputs.agent-shell-sidebar;

          propagatedUserEnvPkgs = with epkgs; [
            agent-shell
          ];

          buildInputs = propagatedUserEnvPkgs;
        });
    };

  flake.homeModules.agents = { pkgs, ... }: {
    imports = self.mkHomeModules [
      "agentTools"
      "markdown"
      "vertico"
    ];

    home.packages = [ pkgs.pi-acp ];
    programs = {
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
                "(local! completion-at-point-functions (list 'agent-shell--command-completion-at-point 'agent-shell---completion-at-point 'cape-file 'cape-dict 'cape-dabbrev))"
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
}
