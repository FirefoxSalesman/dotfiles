{ inputs, ... }:
{
  flake.homeModules.elisp = {
    imports = with inputs.self.homeModules; [
      corfu
      editorTools
    ];
    programs.emacs.init = {
      completions.tempel.templates.emacs-lisp-mode = {
        wcd = ''"(with-current-buffer " "q)"'';
        gbc = ''"(get-buffer-create " "q)"'';
        # Yoinked from heks-emacs
        lambda = ''"(lambda (" p ")" n> r> ")"'';
      };
      ide = {
        hoverDoc = true;
        languages.emacs-lisp = {
          enable = true;
          semel = true;
        };
      };
      usePackage.elisp-mode.hook = [
        {
          namesDeferred = [ "emacs-lisp-mode" ];
          actions = [
            "(local! completion-at-point-functions (list (cape-capf-super 'tempel-complete 'elisp-completion-at-point)))"
            "'hs-minor-mode"
          ];
        }
      ];
    };
  };
}
