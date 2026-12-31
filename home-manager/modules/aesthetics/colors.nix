{ inputs, ... }:

{
  flake.homeModules.stylix =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      imports = [ inputs.stylix.homeModules.stylix ];
      wayland.windowManager.hyprland.configType = "lua";

      stylix = {
        enable = true;
        # Home Manager shares system-manager's pkgs; overlays cannot be set
        # from the Home Manager side in that mode.
        overlays.enable = false;
        polarity = "dark";
        targets.emacs.enable = false;
        image = ../../wallpaper.png;
        cursor = {
          package = pkgs.nordzy-cursor-theme;
          name = "Nordzy-cursors-white";
          size = 16;
        };
        opacity = {
          applications = 0.9;
          popups = 0.9;
          terminal = 0.9;
        };
        fonts = with pkgs; rec {
          monospace = {
            package = pkgs.jetbrains-mono;
            name = "JetBrains Mono";
          };
          sansSerif = {
            package = inputs.apple-fonts.packages.${system}.sf-pro;
            name = "SF Pro";
          };
          serif = sansSerif;
        };
      };

      home = {
        file = {
          ".cache/colors.json".source = config.lib.stylix.colors {
            template = builtins.readFile ./pywal.json.mustache;
            extension = ".json";
          };
        };

        activation = # ALSO ACTIVATES AT REBOOT
          {
            generate_pywal_colors = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
              $DRY_RUN_CMD ${lib.getExe pkgs.pywal} -f ~/.cache/colors.json
              $DRY_RUN_CMD ${lib.getExe pkgs.pywal} -R
            '';
          };

        pointerCursor.enable = true;
      };
    };
}
