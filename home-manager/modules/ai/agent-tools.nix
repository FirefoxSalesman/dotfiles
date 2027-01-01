{ inputs, self, ... }:
{
  perSystem =
    {
      pkgs,
      system,
      ...
    }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      overlayAttrs = {
        serena = inputs.serena.packages.${system}.default;
        obr = inputs.obr.packages.${system}.default;
      };
      emacsOverlayAttrs.mcp-server = epkgs.callPackage epkgs.trivialBuild {
        pname = "emacs-mcp-server";
        version = "0.7.0";
        src = inputs.emacs-mcp-server;
        postInstall = ''
          cp tools/*.el $out/share/emacs/site-lisp/
        '';
      };
    };

  flake.homeModules.agentTools =
    {
      pkgs,
      lib,
      config,
      ...
    }:
    {
      imports = [ inputs.agent-skills.homeManagerModules.default ];
      programs = {
        agent-skills = {
          enable = true;
          sources.emacs = {
            path = inputs.emacs-skills;
            subdir = "skills";
          };
          sources.grug.path = inputs.grug-skill;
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
            "obr"
          ];
          targets.agents.enable = true;
        };

        mcp = {
          enable = true;
          servers = {
            nixos = {
              enabled = true;
              command = lib.getExe pkgs.mcp-nixos;
            };
            serena = {
              enabled = true;
              command = lib.getExe pkgs.serena;
              args = [
                "start-mcp-server"
                "--headless"
              ];
            };
            emacs = {
              enabled = true;
              command = lib.getExe pkgs.socat;
              args = [
                "-"
                "UNIX-CONNECT:${config.home.homeDirectory}/.cache/emacs/emacs-mcp-server.sock"
              ];
            };
          };
        };

        emacs.init.usePackage.mcp-server = {
          enable = true;
          hook = [
            {
              names = [ "emacs-startup" ];
              actions = [ "'mcp-server-start-unix" ];
            }
          ];
          setopt.mcp-server-socket-directory = ''"~/.cache/emacs/"'';
        };
      };
    };
}
