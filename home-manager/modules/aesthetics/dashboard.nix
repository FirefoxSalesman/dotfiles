{ self, ... }:

{
  flake.homeModules.dashboard = {
    imports = self.mkKeyedModules [ "icons" ];
    programs.emacs.init = {
      aesthetics.dashboard.enable = true;
      usePackage.dashboard.setopt = {
        dashboard-banner-logo-title = ''"Emacs: The one true desktop environment"'';
        dashboard-startup-banner = "'logo";
      };
    };
  };
}
