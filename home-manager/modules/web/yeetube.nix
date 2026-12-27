{ self, ... }:

{
  flake.homeModules.web = {
    imports = self.mkKeyedModules [ "mpv" ];
    hosts.buflerGroups.Media = [ ''(mode-match "yeetube-mode" (rx bos "yeetube-"))'' ];
    programs.emacs.init.usePackage.yeetube = {
      enable = true;
      setopt.yeetube-play-function = "'mpv-play-url";
      generalOne.global-leader."y" = '''("search" . yeetube-search)'';
      generalTwoConfig.":n"."yeetube-mode-map" = {
        "RET" = "'yeetube-play";
        "r" = "'yeetube-channel-videos";
        "s" = "'yeetube-channel-search";
        "d" = "'yeetube-download-video";
      };
    };
  };
}
