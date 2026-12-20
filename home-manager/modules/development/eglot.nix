{ self, ... }:

{
  flake.homeModules.lsp =
    {
      config,
      pkgs,
      lib,
      ...
    }:
    {
      imports = self.mkKeyedModules [
        "vertico"
        "corfu"
      ];

      options.hosts.eglot-capfs = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        description = "Completion at point functions for eglot.";
      };

      config.programs.emacs.init = {
        ide = {
          hoverDoc = true;
          eglot = {
            enable = true;
            preset = true;
          };
          flymake = {
            enable = true;
            preset = true;
          };
        };

        usePackage = {
          eglot = {
            hook = [
              {
                namesDeferred = [ "eglot-managed-mode" ];
                actions = [
                  ''
                    (local! completion-at-point-functions
                            (list (cape-capf-choose
                                   ${lib.concatMapStrings (x: "${x} ") config.hosts.eglot-capfs}
                    		   (cape-capf-super
                                    #'tempel-complete
                                    (cape-capf-buster #'eglot-completion-at-point)
                                    (cape-capf-inside-comment #'cape-dict)
                                    (cape-capf-inside-string #'cape-dict))
                                   #'cape-dabbrev)))
                  ''
                ];
              }
              # https://www.jamescherti.com/emacs-eglot-apply-code-actions-fixes-on-save/
              {
                namesDeferred = [ "before-save" ];
                actions = [
                  ''
                    (lambda ()
                       (when (and (fboundp 'eglot-managed-p)
                                 (eglot-managed-p)
                                 (fboundp 'eglot-server-capable)
                                 (eglot-server-capable :codeActionProvider)
                                 (fboundp 'eglot-current-server)
                                 (fboundp 'eglot-code-actions)
                                 (fboundp 'eglot-execute))
                        (when-let* ((server (eglot-current-server)))
                          (save-restriction
                            (widen)
                            (dolist (action (eglot-code-actions (point-min) (point-max)
                                                                       "source.fixAll" nil))
                                     (eglot-execute server action))))))''
                ];
              }
            ];
            # https://www.jamescherti.com/emacs-eglot-performance/
            setopt = {
              eglot-sync-connect = lib.mkForce 0;
              eglot-max-file-watches = false;
              eglot-report-progress = false;
              eglot-code-action-indications = false;
              eglot-events-buffer-config = [
                "':size"
                0
                "':format"
                "'full"
              ];
            };
            config = ''
              (efs/evil-collection-remap
               'evil-collection-eglot-setup
               'normal
               eglot-mode-map
               "K"
               'evil-substitute)
              
              (add-to-list 'eglot-ignored-server-capabilities :foldingRangeProvider)
            '';
          };

          #https://github.com/nemethf/eglot-x/blob/5cd6f936b9dc571edd4437b8fbf93ff68b0e723b/eglot-x.el
          eglot-x.config = ''
            (cl-defmethod eglot-execute :around (server action)
              "Execute ACTION locally if possible, otherwise ask SERVER to execute it."
              (if (not eglot-x-client-commands)
                  (cl-call-next-method)
                ;; This is almost the same as the upstream `eglot-execute'.
                (eglot--dcase action
                  (((Command)) (eglot-x-execute-command server action))
                  (((CodeAction) edit command data)
                   (if (and (null edit) (null command) data
                            (eglot-server-capable :codeActionProvider :resolveProvider))
                       (eglot-execute server
                                      (eglot--request server :codeAction/resolve action))
                     (when edit (eglot--apply-workspace-edit server edit this-command))
                     (when command
                       (eglot-x-execute-command server command)))))))
          '';

          flymake.setopt.flymake-show-diagnostics-at-end-of-line = "'short";
          flymake-popon.enable = lib.mkForce false;
        };
      };
    };
}
