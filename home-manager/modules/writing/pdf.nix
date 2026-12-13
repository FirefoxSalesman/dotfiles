{
  flake.homeModules.pdf.programs.emacs.init = {
    tools.pdf = true;
    usePackage = {
      pdf-tools = {
        generalOneConfig.pdf-view-mode-map."C-s" = "'search-forward";
        hook = [
          {
            namesDeferred = [ "pdf-view-mode" ];
            actions = [ "'pdf-view-midnight-minor-mode" ];
          }
        ];
      };

      evil-collection-pdf = {
        defer = true;
        enable = true;
        generalTwoConfig.":n".pdf-view-mode-map = {
          "C-e" = "'pdf-view-scroll-up-or-next-page";
          "E" = "'pdf-view-scroll-up-or-next-page";
          "C-o" = "'pdf-view-scroll-down-or-previous-page";
          "O" = "'pdf-view-scroll-down-or-previous-page";
        };
      };
    };
  };
}
