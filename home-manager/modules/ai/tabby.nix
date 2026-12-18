{
  flake.homeModules.tabby.programs.emacs.init.usePackage.tabbymacs = {
    enable = true;
    hook = [
      {
        names = [
          "prog-mode"
          "tab-mode"
        ];
        actions = [ "'tabbymacs-mode" ];
      }
    ];
    setopt = {
      tabbymacs-inline-completion-idle-time = 0.5;
      tabbymacs-send-changles-idle-time = 0.25;
    };
  };
}
