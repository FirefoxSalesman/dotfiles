{ self, ... }:
{
  flake.homeModules.exwm =
    {
      config,
      pkgs,
      lib,
      ...
    }:

    {
      imports = self.mkKeyedModules [ "dash" ];
      options.hosts.xrandr-command = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "The xrandr command (or commands) to execute when running startx.";
      };

      config = {
        hosts.xorg.enabled = true;
        home.file.".config/X11/xinitrc".text = ''
          #!/usr/bin/sh
          ${config.hosts.xrandr-command}
          ${pkgs.xwallpaper}/bin/xwallpaper --stretch ~/.config/home-manager/wallpaper.png
          xrdb load ~/.cache/wal/colors.Xresources
          
          if test -z "$DBUS_SESSION_BUS_ADDRESS"; then
              eval $(dbus-launch --exit-with-session --sh-syntax)
          fi
          
          xmodmap ~/.Xmodmap
          
          picom &
          
          if command -v dbus-update-activation-environment >/dev/null 2>&1; then
              dbus-update-activation-environment DISPLAY XAUTHORITY
          fi
          
          if test -z "$DBUS_SESSION_BUS_ADDRESS" && test -S "$XDG_RUNTIME_DIR/bus"; then
              export DBUS_SESSION_BUS_ADDRESS="unix:path=$XDG_RUNTIME_DIR/bus"
          fi
          dbus-update-activation-environment --systemd DISPLAY XAUTHORITY
          
          # exec dbus-launch --exit-with-session emacs -mm --debug-init
          exec emacs -mm --debug-init
        '';
      };
    };
}
