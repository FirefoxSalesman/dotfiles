{ inputs, ... }:

{
  flake.homeModules.racket.programs.emacs.init = {
    imports = with inputs.self.homeModules; [
      editorTools
      lsp
    ];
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
}
