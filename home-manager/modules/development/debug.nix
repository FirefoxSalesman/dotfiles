{ inputs, ... }:
{
  flake.homeModules.debug = {
    imports = [ inputs.self.homeModules.popper ];
    programs.emacs.init = {
      ide.dape.enable = true;
      usePackage.popper.setopt.popper-reference-buffers = [ "'dape-repl-mode" ];
    };
  };
}
