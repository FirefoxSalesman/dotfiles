{
  flake.homeModules.ediff.programs.emacs.init.usePackage.ediff-wind = {
    enable = true;
    setopt.ediff-window-setup-function = "'ediff-setup-windows-plain";
  };
}
