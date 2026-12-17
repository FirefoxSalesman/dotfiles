{ inputs, ... }:
{
  perSystem =
    { pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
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
    { pkgs, lib, config, ... }:
    {
      programs.mcp = {
        enable = true;
        servers = {
          nixos = {
            enabled = true;
            command = lib.getExe pkgs.mcp-nixos;
          };
          memory = {
            enabled = true;
            command = lib.getExe pkgs.mcp-server-memory;
          };
          codebase-memory = {
            enabled = true;
            command = lib.getExe pkgs.codebase-memory-mcp;
          };
          obr = {
            enabled = true;
            command = lib.getExe pkgs.obr;
            args = [ "serve" ];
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
