{ inputs, self, ... }:
{
  flake.homeModules.posframes = {
    imports = self.mkKeyedModules [
      "vertico"
      "hydra"
      "help"
    ];
    programs.emacs.init = {
      keybinds.whichKey.posframe = {
        enable = true;
        unparent = true;
      };
      completions.vertico.posframe = true;
      usePackage = {
        vertico-posframe.config = "(set-face-attribute 'vertico-posframe-face nil :family 'variable-pitch)";
        pretty-hydra = {
          enable = true;
          custom.hydra-hint-display-type = "'posframe";
          config = ''
            (gsetq hydra-posframe-show-params
                   '(:internal-border-width
                     1
                     :internal-border-color "003f28"
                     :poshandler posframe-poshandler-frame-bottom-center
                     :refposhandler vertico-posframe-refposhandler-default))
          '';
        };
      };
    };
  };
}
