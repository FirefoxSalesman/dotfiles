{ self, inputs, ... }:
{
  perSystem =
    { config, pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs.oglot = config.packages.oglot;
      packages.oglot = epkgs.callPackage epkgs.trivialBuild rec {
        pname = "oglot";
        version = "0.2";
        src = inputs.oglot;
        propagatedUserEnvPkgs = with epkgs; [ eglot ];
        buildInputs = propagatedUserEnvPkgs;
      };
    };

  flake.homeModules.org =
    {
      config,
      pkgs,
      lib,
      ...
    }:

    {
      imports = self.mkKeyedModules [
        "bufler"
        "latex"
        "markdown"
      ];
      options.hosts.oglotModes = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        description = "Major modes to support with oglot";
      };
      config = {
        hosts.buflerGroups.Agenda = [
          ''(name-match "tasks.org" (rx bos "tasks.org"))''
          ''(mode-match "org-agenda-mode" (rx bos "org-agenda-"))''
        ];
        home.packages = with pkgs; [ libreoffice-fresh ];

        programs.emacs.init = {
          completions.tempel.templates.org-mode.exp = ''"#+export: " q'';
          ide.languages.org = {
            enable = true;
            aesthetics = {
              enable = true;
              headerFont = config.stylix.fonts.sansSerif.name;
            };
            captureTemplates.enable = true;
          };

          usePackage = {
            org = {
              extraPackages = [ pkgs.xdo ];
              hook = [
                {
                  namesDeferred = [ "org-mode" ];
                  actions = [
                    "'ispell-minor-mode"
                    ''
                      (local! completion-at-point-functions (list (cape-capf-super
                                                                     #'tempel-complete
                                      				   #'cape-file)
                                                                  #'pcomplete-completions-at-point
                                      				#'ob-gptel-capf
                                      				#'cape-tex
                                      				#'cape-elisp-block
                                      				#'cape-dict
                                                                  #'cape-dabbrev))''
                  ];
                }
              ];
              custom.org-directory = ''"~/doc"'';
              setopt = {
                org-export-with-section-numbers = false;
                org-export-with-toc = false;
                org-capture-templates = [
                  '''("P" "Protocol")''
                  ''
                    '("Pn" "Notes" entry (file org-default-notes-file)
                                       "* %:annotation %(org-insert-time-stamp (org-read-date nil t \"\"))\n:%i\n  %a")''
                  ''
                    '("Pd" "Denote" entry (file efs/get-denote-file)
                                           "* %:annotation \n%i\n  %a")''
                ];
              };
              generalTwoConfig.local-leader.org-mode-map = {
                "a" = '''("avy" . avy-org-goto-heading-timer)'';
                "e" = "'smart-export";
              };

              config = ''
                (require 'ol-man)
                (defun smart-export ()
                  "Export the current buffer, according to its heading."
                  (interactive)
                  (let ((export-type
                         (cadr (assoc "EXPORT" (org-collect-keywords '("EXPORT"))))))
                    (cond
                     ((equal export-type "pdf")
                      (org-latex-export-to-pdf))
                     ((equal export-type "odt")
                      (org-odt-export-to-odt))
                     ((equal export-type "md")
                      (org-md-export-to-markdown))
                     ((equal export-type "html")
                      (org-html-export-to-html)))))
                
                (with-eval-after-load 'dashboard
                  (dolist (file (mapcar (lambda (x) (concat (car x) "todo.org")) project--list))
                    (add-to-list 'org-agenda-files file))
                  (dashboard-open))
                (require 'org-protocol)
              '';
            };

            oglot = {
              enable = true;
              after = [ "org" ];
              setopt.oglot-maybe-ensure-modes = lib.map (x: "'${x}-mode") config.hosts.oglotModes;
              config = ''
                (defmacro efs/mk-org-babel-edit-prep (kind)
                   "Set up source blocks for KIND for Eglot with oglot."
                 `(defun ,(intern (concat "org-babel-edit-prep:" kind)) (info)
                           ,(concat "Set up" kind "source blocks for Eglot with oglot.")
                	 (oglot-org-babel-edit-prep info)))
                ${lib.concatMapStrings (x: ''(efs/mk-org-babel-edit-prep "${x}") '') config.hosts.oglotModes}
              '';
            };
          };
        };
      };
    };
}
