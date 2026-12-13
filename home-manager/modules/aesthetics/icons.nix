{
  flake.homeModules.icons.programs.emacs.init = {
    aesthetics.icons = {
      enable = true;
      forceInstallAllTheIcons = true;
    };
    usePackage.prettify-symbols = {
      enable = true;
      hook = [
        {
          names = [ "prog-mode" ];
          actions = [ "'prettify-symbols-mode" ];
        }
      ];
    };
  };
}
