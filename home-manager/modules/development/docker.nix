{ inputs, ... }:

{
  flake.homeModules.docker = { pkgs, ... }: {
    imports = with inputs.self.homeModules; [
      editorTools
      lsp
    ];
    programs.emacs.init.usePackage = {
      dockerfile-mode = {
        enable = true;
        mode = [ ''"Dockerfile.*\\'"'' ];
        extraPackages = [ pkgs.dockerfile-language-server ];
        eglot = true;
        hook = [
          {
            names = [ "dockerfile-ts-mode" ];
            actions = [ "'eglot-ensure" ];
          }
        ];
        symex = true;
      };

      docker = {
        enable = true;
        generalOne.global-leader."D" = "'docker";
      };
    };
  };
}
