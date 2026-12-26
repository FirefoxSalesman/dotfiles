{
  self,
  inputs,
  lib,
  ...
}:
let
  system = "x86_64-linux";
  pkgs = import inputs.nixpkgs {
    inherit system;
    config = {
      problems.handlers.posthog.broken = "warn"; # or "ignore"
      allowUnfree = true;
      nvidia.acceptLicense = true;
      permittedInsecurePackages = [
        "qutebrowser-3.7.0"
      ];
    };
    overlays = [
      inputs.emacs-overlay.overlay
      inputs.emacs-init.overlay
      self.overlays.default
      (final: prev: self.overlay final prev pkgs inputs)
      # inputs.ewm.overlays.default
    ];
  };
in
{
  imports = with inputs; [
    home-manager.flakeModules.home-manager
    flake-parts.flakeModules.easyOverlay
  ];
  systems = [ "x86_64-linux" ];
  flake = {
    mkKeyedModules =
      names:
      lib.map (name: {
        key = name;
        imports = [ inputs.self.homeModules."${name}" ];
      }) names;

    homeConfigurations."holschcc@emacs" = inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        inputs.self.homeModules.main
        inputs.self.homeModules.emacs-host
      ];
    };
    homeConfigurations."holschcc@work" = inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        inputs.self.homeModules.main
        inputs.self.homeModules.work-host
      ];
    };
    homeConfigurations."holschcc@monitors" = inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        inputs.self.homeModules.main
        inputs.self.homeModules.monitors-host
      ];
    };
    homeModules.main =
      { lib, config, ... }:

      {
        imports =
          self.mkKeyedModules [
            "reader"
            "eshell"
            "bash"
            "canary"
            "chat"
            "dashboard"
            "dashTemplate"
            "gptelVc"
            "mcp"
            "nix"
            "elisp"
            "emacs"
            "emacsTheme"
            "extraPackages"
            "exwm"
            # "ewm"
            "wm"
            "fileManager"
            "web"
            "qutebrowserTheme"
            "webAgent"
            "transparency"
            "posframes"
            "proced"
            "media"
            "notifications"
            "passwordManagement"
            # "sage"
            "shellConfig"
            "modeline"
            "denote"
            "spellcheck"
          ]
          ++ (with inputs; [
            emacs-init.homeModules.emacs-init
            emacs-init.homeModules.emacs-presets
            nur.modules.homeManager.default
          ]);

        options.hosts = {
          xrandr-command = lib.mkOption {
            type = lib.types.str;
            default = "";
            description = "The xrandr command (or commands) to execute when running startx.";
          };
          exwm-monitors = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = "";
            description = "The value of exwm-randr-workspace-monitor-plist to use for the current host";
          };
          wantBattery = lib.mkOption {
            type = lib.types.bool;
            default = false;
            description = "Enables the battery block in the status bar";
          };
        };

        config = {
          home = {
            username = "holschcc";
            homeDirectory = "/home/${config.home.username}";

            # This value determines the Home Manager release that your configuration is
            # compatible with. This helps avoid breakage when a new Home Manager release
            # introduces backwards incompatible changes.
            #
            # You should not change this value, even if you update Home Manager. If you do
            # want to update the value, then make sure to first check the Home Manager
            # release notes.
            stateVersion = "23.05"; # Please read the comment before changing.
          };
          # Let Home Manager install and manage itself.
          programs.home-manager.enable = true;

          nix.nixPath = [ "nixpkgs=${inputs.nixpkgs}" ];
          targets.genericLinux.gpu.enable = true;
        };
      };
  };
}
