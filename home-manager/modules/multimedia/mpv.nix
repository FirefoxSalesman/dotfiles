{ self, inputs, ... }:

{
  perSystem =
    {
      pkgs,
      config,
      ...
    }:
    {
      overlayAttrs = { inherit (config.packages) mpv; };
      # packages.mpv = (
      #   inputs.wrapper-modules.wrappers.mpv.wrap {
      #     pkgs = pkgs;
      #     script = {
      #       thumbnail.path = pkgs.mpvScripts.thumbnail;
      #       sponsorblock.path = pkgs.mpvScripts.sponsorblock;
      #       quality-menu.path = pkgs.mpvScripts.quality-menu;
      #     };
      #     "mpv.conf".content = ''
      #       fs=no
      #       hwdec=auto
      #       x11-bypass-compositor=no
      #       volume-max=250
      #     '';
      #   }
      # );
    };

  flake = {
    wrappers.mpv = { wlib, pkgs, ... }: {
      imports = [ wlib.wrapperModules.mpv ];
      script = {
        thumbnail.path = pkgs.mpvScripts.thumbnail;
        sponsorblock.path = pkgs.mpvScripts.sponsorblock;
        quality-menu.path = pkgs.mpvScripts.quality-menu;
      };
      "mpv.conf".content = ''
        fs=no
        hwdec=auto
        x11-bypass-compositor=no
        volume-max=250
      '';
    };

    homeModules.mpv = { pkgs, config, ... }: {
      imports = self.mkKeyedModules [
        "vertico"
        "stylix"
        "bufler"
      ];
      home.packages = [ pkgs.yt-dlp ];
      hosts.buflerGroups.Media = [ ''(name-match "mpv" (rx bos "Mpv"))'' ];
      programs = {
        emacs.init.usePackage.mpv = {
          enable = true;
          command = [
            "efs/mpv-browse-url"
            "efs/mpv-eww-url"
          ];
          config = ''
            (defun efs/mpv-browse-url (url &optional single)
              (mpv-play-url url))
            
            (defun efs/mpv-eww-url ()
              (interactive)
              (mpv-play-url (eww-current-url)))
          '';
          generalOne.global-leader = {
            "mP" = "'mpv-pause";
            "mj" = "'mpv-jump-to-chapter";
          };
        };

        mpv.enable = true;
      };
    };
  };
}
