{ inputs, ... }:
{
  perSystem =
    {
      config,
      pkgs,
      system,
      ...
    }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs.mcp-server = config.packages.emacs-mcp-server;
      overlayAttrs.serena = inputs.serena.packages.${system}.default;

      packages.emacs-mcp-server = epkgs.callPackage epkgs.trivialBuild rec {
        pname = "emacs-mcp-server";
        version = "0.7.0";
        src = inputs.emacs-mcp-server;
        postInstall = ''
          cp tools/*.el $out/share/emacs/site-lisp/
        '';
      };
    };

  flake.homeModules.mcp =
    {
      pkgs,
      lib,
      config,
      ...
    }:
    {
      programs.mcp = {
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

      programs.emacs.init.usePackage.mcp-server = {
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
}
