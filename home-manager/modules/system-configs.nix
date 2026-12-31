{ inputs, self, ... }:
{
  flake = {
    systemOverlays = [
      inputs.emacs-overlay.overlay
      inputs.emacs-init.overlay
      inputs.nur.overlays.default
      inputs.self.overlays.default
      # inputs.ewm.overlays.default
    ];
    homeModules = {
      singleMonitorMachine = {
        hosts = {
          xrandr-command = ''
            xrandr --setprovideroutputsource modesetting NVIDIA-0
            xrandr --auto
            xrandr --dpi 96
          '';
          exwm.monitors = [ ''0 "eDP-1-1"'' ];
          wantBattery = true;
        };
      };
      personalMachine.imports = self.mkHomeModules [
        "gaming"
        "ledger"
        "webdev"
        "torBrowser"
        "personalAgents"
        "gptelPersonal"
        "minecraft"
        "personalChat"
      ];
    };

    systemManagerModules.main = {
      home-manager.users.holschcc.imports =
        self.mkHomeModules [
          "reader"
          "eshell"
          "bash"
          "chat"
          "dashboard"
          "dashTemplate"
          "gptelVc"
          "mcp"
          "nix"
          "elisp"
          "emacs"
          "emacsTheme"
          "exwm"
          # "ewm"
          "wm"
          "fileManager"
          "web"
          "qutebrowserTheme"
          "minuet"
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
        ]);
      imports = with inputs.self.systemManagerModules; [
        canary
        ollama
        extraPackages
        slock
        home
      ];
      nixpkgs.hostPlatform = "x86_64-linux";
      nixpkgs.config = {
        problems.handlers.posthog.broken = "warn"; # or "ignore"
        allowUnfree = true;
        nvidia.acceptLicense = true;
        permittedInsecurePackages = [
          "qutebrowser-3.7.0"
        ];
      };
      system-manager.allowAnyDistro = true;
    };
  };

  perSystem = { system, ... }: {
    packages.system-manager = inputs.system-manager.packages.${system}.default;
  };
}
