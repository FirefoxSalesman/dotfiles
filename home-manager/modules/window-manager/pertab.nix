{ self, inputs, ... }:

{
  perSystem =
    { config, pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
      roll = (
        epkgs.callPackage epkgs.trivialBuild rec {
          pname = "roll";
          version = "current";
          src = inputs.roll;
        }
      );
    in
    {

      emacsOverlayAttrs = {
        roll = config.packages.roll;
        pertab = config.packages.pertab;
      };
      packages = {
        roll = roll;
        pertab = (
          epkgs.callPackage epkgs.trivialBuild rec {
            pname = "pertab";
            version = "current";
            src = inputs.pertab;

            propagatedUserEnvPkgs = with epkgs; [
              elwm
              roll
            ];

            buildInputs = propagatedUserEnvPkgs;
          }
        );
      };
    };

  flake.homeModules = {
    tabBar = {
      programs.emacs.init = {
        tools.goldenRatio = true;

        usePackage =
          let
            pertabExtension = {
              enable = true;
              package = epkgs: epkgs.pertab;
              after = [ "pertab" ];
            };
          in
          {
            pertab = {
              enable = true;
              hook =
                let
                  ratio = hook: sign: {
                    namesDeferred = [
                      "pertab-follow-${hook}"
                      "pertab-manual-${hook}"
                      "pertab-scroll-${hook}"
                    ];
                    actions = [ "(lambda () (golden-ratio-mode ${sign}1))" ];
                  };
                in
                [
                  {
                    names = [ "tab-bar-mode" ];
                    actions = [ "'pertab-mode" ];
                  }
                  (ratio "enter" "-")
                  (ratio "exit" "+")
                ];
              generalOneConfig.pertab-mode-map = {
                "s-e" = "'pertab-focus-down";
                "s-o" = "'pertab-focus-up";
                "s-i" = "'pertab-focus-right";
                "s-n" = "'pertab-focus-left";
                "s-E" = "'pertab-move-down";
                "s-O" = "'pertab-move-up";
                "s-I" = "'pertab-move-right";
                "s-N" = "'pertab-move-left";
                "s-c" = "'pertab-horizontal-split";
                "s-C" = "'pertab-vertical-split";
                "s-x" = "'pertab-layout-menu";
                "s-k" = "'pertab-close-window";
                "s-K" = "'pertab-kill-buffer-close-window";
              };
              setopt = {
                pertab-default-layout = "'master-stack";
                pertab-next-buffer-function = "'bufler-cycle-buffers-forward";
                pertab-previous-buffer-function = "'bufler-cycle-buffers-backward";
                roll-debug-enabled = false;
              };
              config = ''
                (repeaters-define-maps
                 '(("delete-windows"
                    pertab-kill-buffer-close-window
                    "K"
                    pertab-close-window
                    "k")))
              '';
            };

            pertab-manual = pertabExtension;
            pertab-monocle = pertabExtension;
            pertab-follow = pertabExtension;
            pertab-master-stack = pertabExtension;
            pertab-scroll = {
              hook = [
                {
                  namesDeferred = [
                    "pertab-scroll-enter"
                    "pertab-follow-enter"
                  ];
                  actions = [ "'balance-windows" ];
                }
              ];
            }
            // pertabExtension;
          };
      };
    };
    exwm = {
      imports = self.mkKeyedModules [ "tabBar" ];
      hosts.exwm.passthrough = [
        '''?\s-o''
        '''?\s-c''
        '''?\s-n''
        '''?\s-i''
        '''?\s-e''
        '''?\s-E''
        '''?\s-O''
        '''?\s-I''
        '''?\s-N''
        '''?\s-x''
        '''?\s-k''
        '''?\s-K''
        '''?\s-c''
        '''?\s-C''
      ];
    };
  };
}
