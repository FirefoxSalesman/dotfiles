{ self, ... }:
{
  flake.homeModules.debug = {
    imports = self.mkHomeModules [ "popper" ];
    programs.emacs.init = {
      ide.dape.enable = true;
      usePackage.popper.setopt.popper-reference-buffers = [ "'dape-repl-mode" ];
    };
  };
}
