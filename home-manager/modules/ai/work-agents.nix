{ self, inputs, ... }:
{
  perSystem =
    { pkgs, config, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs = {
        agent-ui = config.packages.agent-ui;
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
              config.packages.agent-ui
            ];

            buildInputs = propagatedUserEnvPkgs;

            postInstall = ''
              cp -r bin starters $out/share/emacs/site-lisp/
              chmod +x $out/share/emacs/site-lisp/bin/agent-workspace
            '';
          }
        );
      };

      packages.agent-ui = (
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
    };

  flake.homeModules.workAgents = { pkgs, ... }: {
    imports = self.mkHomeModules [ "agents" ];
    home.packages = [ pkgs.cursor-cli ];
    programs.emacs.init.usePackage = {
      agent-shell-sidebar.setopt.agent-shell-sidebar-default-config = "(agent-shell-cursor-make-agent-config)";
      agent-shell = {
        config = ''
          <<Work Agent Shell Config>>
        '';
        custom.agent-shell-cursor-acp-command = [
          ''"cursor-agent"''
          ''"acp"''
        ];
      };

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
        extraPackages = [ pkgs.jujutsu ];
        setopt.agent-workspace-kind = "'cursor";
        generalOne.global-leader."PA" = "'agent-workspace-open";
      };
    };
  };
}
