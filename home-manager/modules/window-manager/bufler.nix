{ self, ... }:
{
  flake.homeModules = {
    bufler = { lib, config, ... }: {
      imports = self.mkKeyedModules [
        "projectManagement"
        "hydra"
        "tabBar"
      ];
      options.hosts.buflerGroups = lib.mkOption {
        type = lib.types.attrsOf (lib.types.listOf lib.types.str);
        default = { };
        description = "Buffer groupings for bufler.";
      };
      config.programs.emacs.init.usePackage = {
        bufler = {
          enable = true;
          hook = [
            {
              names = [ "tab-bar-mode" ];
              actions = [ "'bufler-mode" ];
            }
          ];
          general = {
            "s-b" = "'bufler-hydra/body";
            "s-f" = "'bufler-workspace-focus-buffer";
            "s-F" = "'bufler-workspace-set";
          };
          generalTwo."'normal".evil-collection-unimpaired-mode-map = {
            "]b" = "'bufler-cycle-buffers-forward";
            "[b" = "'bufler-cycle-buffers-backward";
          };
          custom.bufler-groups = ''
            (bufler-defgroups
             ;; Subgroup collecting all named workspaces.
             (group (auto-workspace))
             ;; Subgroup collecting buffers in a project.
             (group (auto-project))
             ;; Subgroup collecting tramp buffers
             (group (auto-tramp))
             ;; Grouping browser windows
             ${lib.concatMapStrings (x: "${x} ") (lib.mapAttrsToList (n: v: ''(group (group-or
            								      "${n}" ${lib.concatMapStrings (x: "${x} ") v}))'') config.hosts.buflerGroups)}
             (group
              ;; Subgroup collecting all special buffers (i.e. ones that are not
              ;; file-backed), except `magit-status-mode' buffers (which are allowed to fall
              ;; through to other groups, so they end up grouped with their project buffers).
              (group-and
               "*Special*"
               (name-match
                "**Special**"
                (rx
                 bos "*"
                 (or "Messages" "Warnings" "scratch" "Backtrace" "Pinentry") "*"))
               (lambda (buffer)
                 (unless (or (funcall (mode-match "Magit" (rx bos "magit-status"))
                                      buffer)
                             (funcall (mode-match "Dired" (rx bos "dired"))
                                      buffer)
                             (funcall (auto-file) buffer))
                   "*Special*"))))
             (auto-directory))
          '';
          init = ''
            ;; These functions were adapted from perspective-exwm
            (defun bufler-cycle-buffers (proc)
              "Switches to the next or previous buffer in the workspace, if one exists, or the next buffer anywhere, if one doesn't exist."
              (let* ((workspace
                      (bufler-workspace--tab-parameter
                       'bufler-workspace-path (tab-bar--current-tab-find))))
                (if workspace
                    (let* ((current (current-buffer))
                           (buffer-list
                            (mapcar
                             #'cdr
                             (bufler-buffer-alist-at
                              workspace
                              :filter-fns bufler-filter-buffer-fns)))
                           (current-pos (or (cl-position current buffer-list) -1))
                           (len (length buffer-list))
                           (next-pos
                            (% (+ current-pos len
                                  (if (eq proc 'evil-next-buffer)
                                      (- len 1)
                                    -1))
                               len))
                           (next-buffer (nth next-pos buffer-list)))
                      (switch-to-buffer next-buffer))
                  (funcall proc))))
            
            (defun bufler-cycle-buffers-forward ()
              "Cycles the buffers in the workspace forward."
              (interactive)
              (bufler-cycle-buffers 'evil-next-buffer))
            
            (defun bufler-cycle-buffers-backward ()
              "Cycles the buffers in the workspace backward."
              (interactive)
              (bufler-cycle-buffers 'evil-prev-buffer))
          '';
          extraConfig = ''
            :pretty-hydra
            ((:color amaranth)
              ("Move"
               (("o" bufler-cycle-buffers-backward "prev")
                ("e" bufler-cycle-buffers-forward "next"))
               "Tricks"
               (("/" consult-buffer "search" :color blue :exit t)
                ("i" ibuffer "list (ibuffer)" :color blue :exit t)
                ("k" kill-current-buffer "delete"))
               "Quit"
               (("<escape>" nil "quit" :color blue :exit t)
                ("<return>" nil "quit" :color blue :exit t))))
          '';
          config = ''
            (general-advice-add
             'bufler-workspace-bookmark-handler
             :after 'pertab--after-switch-to-tab)
            (general-advice-add
             'bufler-workspace-focus-buffer
             :after
             (lambda (&rest _)
               (when (project-current)
                 (pertab-set-scroll))))
            
            ;; (bufler-defauto-group project
            ;;   (when-let* ((project-root (efs/super-project-root nil)))
            ;;     (concat "Project: " project-root)))
          '';
        };

        bufler-workspace-tabs = {
          enable = true;
          hook = [
            {
              names = [ "bufler-mode" ];
              actions = [ "'bufler-workspace-workspaces-as-tabs-mode" ];
            }
            {
              namesDeferred = [ "bufler-workspace-workspaces-as-tabs-mode" ];
              actions = [
                "'global-tab-line-mode"
                "'burly-tabs-mode"
              ];
            }
          ];
        };
      };
    };
    exwm = {
      imports = self.mkKeyedModules [ "bufler" ];
      hosts.exwm.passthrough = [
        '''?\s-b''
        '''?\s-f''
        '''?\s-F''
      ];
    };
  };
}
