{ inputs, ... }:
{
  flake.homeModules.hydra.programs.emacs = {
    extraPackages = epkgs: [ epkgs.pretty-hydra ];
    init.prelude = ''
      (use-package
       pretty-hydra
       :demand t
       :gfhookf ('doom-escape 'hydra-keyboard-quit))
    '';
  };
}
