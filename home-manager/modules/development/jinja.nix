{ self, ... }:

{
  flake.homeModules.jinja =
    { lib, pkgs, ... }:

    {
      imports = self.mkKeyedModules [ "lsp" ];
      programs.emacs.init.usePackage.jinja2-mode = {
        enable = true;
        mode = [ ''"\\.j2\\'"'' ];
        eglot = ''("${lib.getExe pkgs.jinja-lsp}")'';
      };
    };
}
