{
  flake.homeModules.editorTools.programs.emacs.init = {
    ide = {
      direnv = true;
      treesit-fold.enable = true;
    };

    tools.apheleia = {
      enable = true;
      autoFormat = true;
    };

    usePackage.rainbow-delimiters = {
      enable = true;
      hook = [
        {
          names = [ "prog-mode" ];
          actions = [ "'rainbow-delimiters-mode" ];
        }
      ];
    };
  };
}
