{ self, inputs, ... }:
{
  perSystem =
    { pkgs, config, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs.bragi = config.packages.bragi;
      packages.bragi = (
        epkgs.callPackage epkgs.trivialBuild rec {
          pname = "bragi";
          version = "current";
          src = inputs.bragi;
          propagatedUserEnvPkgs = [ ];
          buildInputs = propagatedUserEnvPkgs;
        }
      );
    };

  flake.homeModules.emacsTheme = {
    imports = self.mkKeyedModules [ "stylix" ];
    programs.emacs.init.usePackage = {
      bragi = {
        enable = true;
        afterCall = [ "prog-mode-hook" ];
      };

      ewal-doom-themes = {
        enable = true;
        demand = true;
        config = ''
          (setcdr
           (assoc 'gnus-group-news-low-empty doom-themes-base-faces)
           '(:inherit 'gnus-group-mail-1-empty :weight 'normal))
          (load-theme 'ewal-doom-one t)
          ;; Stolen from Noctuid
          (let (custom--inhibit-theme-enable)
            (let* ((blue (ewal-get-color 'blue))
                   (green (ewal-get-color 'green))
                   (red (ewal-get-color 'red)))
              (custom-theme-set-faces
               'ewal-doom-one
               `(font-lock-number-face ((t (:foreground ,blue))))
               `(markdown-header-face ((t (:foreground ,blue))))
               `(markdown-header-delimiter-face ((t (:foreground ,blue))))
               `(markdown-bold-face ((t (:foreground ,green))))
               `(markdown-list-face ((t (:foreground ,green))))
               `(org-code ((t (:foreground ,green))))
               `(line-number ((t (:foreground ,blue))))
               `(eshell-git-prompt-powerline-dir-face ((t (:background ,blue))))
               `(hl-line-face ((t (:background ,green))))
               `(solaire-hl-line-face ((t (:background ,green))))
               `(markdown-ts-in-table ((t (:inherit fixed-pitch :font "Jet Brains Mono" :family "Monospace"))))
               `(tab-bar ((t :inherit mode-line)))
               `(eshell-git-prompt-powerline-clean-face
                 ((t (:background ,green))))
               `(eshell-git-prompt-powerline-not-clean-face
                 ((t (:background ,red)))))))
          (doom-themes-visual-bell-config)
          (doom-themes-org-config)
        '';
        setopt = {
          ewal-use-built-in-always-p = false;
          ewal-use-built-in-on-failure-p = true;
          ewal-built-in-palette = ''"sexy-material"'';
          doom-themes-enable-bold = true;
          doom-themes-enable-italic = true;
        };
      };

      ewal-evil-cursors = {
        enable = true;
        demand = true;
        config = "(ewal-evil-cursors-get-colors :apply t)";
      };
    };
  };
}
