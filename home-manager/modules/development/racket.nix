{ inputs, ... }:

{
  flake.homeModules.racket = {
    imports = with inputs.self.homeModules; [
      editorTools
      lsp
    ];
    programs.emacs.init = {
      ide.languages.racket.enable = true;
      usePackage = {
        racket-mode.hook = [
          {
            namesDeferred = [ "racket-mode " ];
            actions = [ "'hs-minor-mode" ];
          }
        ];
      };
    };
  };
}
