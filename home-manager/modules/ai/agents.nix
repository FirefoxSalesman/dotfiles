{ inputs, self, ... }:
{
  perSystem =
    { config, pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      emacsOverlayAttrs = {
        agent-shell-sidebar = (
          epkgs.callPackage epkgs.trivialBuild rec {
            pname = "agent-shell-sidebar";
            version = "current";
            src = inputs.agent-shell-sidebar;

            propagatedUserEnvPkgs = with epkgs; [
              agent-shell
            ];

            buildInputs = propagatedUserEnvPkgs;
          }
        );
        agent-ui = config.packages.agent-ui;
        agent-workspace = (
          epkgs.callPackage epkgs.trivialBuild rec {
            pname = "agent-workspace";
            version = "current";
            src = inputs.agent-workspace;

            patches = [
              ../../patches/agent-workspace-obr.patch
              ../../patches/agent-workspace-jj.patch
            ];

            propagatedUserEnvPkgs = [
              epkgs.agent-shell
              config.packages.agent-ui
            ];

            buildInputs = propagatedUserEnvPkgs;

            postInstall = ''
              cp -r bin starters $out/share/emacs/site-lisp/
              chmod +x $out/share/emacs/site-lisp/bin/agent-workspace
            '';
          }
        );
      };
      packages.agent-ui = (
        epkgs.callPackage epkgs.trivialBuild rec {
          pname = "agent-ui";
          version = "current";
          src = inputs.agent-ui;

          propagatedUserEnvPkgs = with epkgs; [
            agent-shell
            vui
          ];

          buildInputs = propagatedUserEnvPkgs;

          postInstall = ''
            cp -r bin skills assets $out/share/emacs/site-lisp/
            chmod +x $out/share/emacs/site-lisp/bin/agent-ui
          '';
        }
      );
    };

  flake.homeModules = {
    agents = { pkgs, ... }: {
      imports =
        with inputs;
        [
          agent-skills.homeManagerModules.default
        ]
        ++ self.mkHomeModules [
          "markdown"
          "vertico"
        ];

      home.packages = [ pkgs.pi-acp ];
      programs = {
        agent-skills = {
          enable = true;
          sources.emacs = {
            path = inputs.emacs-skills;
            subdir = "skills";
          };
          sources.grug = {
            path = inputs.grug-skill;
            # subdir = "caveman";
          };
          sources.obr = {
            path = self;
            subdir = "skills";
          };
          skills.enable = [
            "caveman"
            "dired"
            "open"
            "select"
            "highlight"
            "describe"
            "emacsclient"
            "file-links"
            "obr"
          ];
          targets.agents.enable = true;
        };

        pi-coding-agent = {
          enable = true;
          models.providers = {
            ollama = {
              api = "openai-completions";
              apiKey = "ollama";
              baseUrl = "http://localhost:11434/v1";
              models = [
                { id = "qwen2.5:3b"; }
                { id = "lfm2.5:8b"; }
                { id = "nanbeige/Nanbeige4.3-3B:q4_k_m"; }
              ];
            };
          };
          settings = {
            defaultModel = "lfm2.5:8b";
            defaultProvider = "ollama";
            compaction = {
              enabled = true;
              keepRecentTokens = 20000;
              reserveTokens = 16384;
            };
          };
        };

        emacs.init.usePackage = {
          agent-shell = {
            enable = true;
            setopt.agent-shell-session-restore-verbosity = "'full";
            hook = [
              {
                namesDeferred = [ "agent-shell-mode" ];
                actions = [
                  "(lambda () (display-line-numbers-mode -1))"
                  "(local! completion-at-point-functions (list 'agent-shell--command-completion-at-point 'agent-shell--file-completion-at-point 'cape-file 'cape-dict 'cape-dabbrev))"
                ];
              }
            ];
            generalOne.global-leader = {
              "a" = "'(:ignore t)";
              "as" = "'agent-shell";
              "ar" = "'agent-shell-send-region";
            };
            config = ''
              (with-eval-after-load 'evil-collection-agent-shell
                (efs/evil-collection-remap 'evil-collection-agent-shell-setup
                 'insert agent-shell-mode-map
                 "S-<return>" nil
                 "S-RET" nil))
            '';
          };

          ob-agent-shell = {
            enable = true;
            after = [
              "agent-shell"
              "org"
            ];
            babel = "agent-shell";
          };

          agent-shell-sidebar = {
            enable = true;
            generalOne.project-prefix-map.a = "'agent-shell-sidebar-toggle";
            setopt.agent-shell-sidebar-minimum-width = ''"25%"'';
          };
        };
      };
    };

    personalAgents = {
      imports = self.mkHomeModules [ "agents" ];
      programs =
        let
          roboLaws = ''
            - When you are in a JJ repository, always start a new change before doing any work, & describe that change after you finish your work.
            - If you're trying to find something in a codebase, you should prefer the codebase-memory tools over standard read/grep tools.
            - Always talk like grug.
          '';
        in
        {
          emacs.init.usePackage = {
            agent-shell.setopt.agent-shell-opencode-default-model-id = ''"opencode/deepseek-v4.1-flash-free"'';
            agent-shell-sidebar.setopt.agent-shell-sidebar-default-config = "(agent-shell-opencode-make-agent-config)";
          };
          opencode = {
            enable = true;
            enableMcpIntegration = true;
            context = roboLaws;
          };
        };
    };
    workAgents = { pkgs, ... }: {
      imports = self.mkHomeModules [ "agents" ];
      home.packages = [ pkgs.cursor-cli ];
      programs.emacs.init.usePackage = {
        agent-shell-sidebar.setopt.agent-shell-sidebar-default-config = "(agent-shell-cursor-make-agent-config)";
        agent-shell = {
          config = ''
            ;; Cursor writes ~/.cursor/plans/*.plan.md only after the client
            ;; answers cursor/create_plan.  agent-shell currently replies
            ;; -32601, which is enough for Cursor to persist the file.
            (defun efs/cursor-plan-directory ()
              "Return Cursor's local plan directory."
              (expand-file-name "plans" (expand-file-name ".cursor" "~")))
            
            (defun efs/cursor-plan-file-mtime (path)
              "Return PATH's modification time, or nil when PATH is missing."
              (when (and path (file-exists-p path))
                (file-attribute-modification-time (file-attributes path))))
            
            (defun efs/cursor-plan-sanitize-name (name)
              "Return NAME using Cursor CLI plan filename sanitizing."
              (let* ((cleaned
                      (string-trim
                       (replace-regexp-in-string
                        "[^a-zA-Z0-9-_ ]" "" (or name ""))))
                     (cut (substring cleaned 0 (min 50 (length cleaned)))))
                (if (string-empty-p cut)
                    "Plan"
                  cut)))
            
            (defun efs/cursor-plan-raw-name (params)
              "Return the unsanitized plan name from create_plan PARAMS."
              (let ((name (map-elt params 'name))
                    (plan (or (map-elt params 'plan) "")))
                (cond
                 ((and (stringp name) (not (string-empty-p (string-trim name))))
                  name)
                 ((string-match "^#[ \t]+\\(.+\\)$" plan)
                  (let ((heading (string-trim (match-string 1 plan))))
                    (substring heading 0 (min 50 (length heading)))))
                 (t
                  (or (seq-some
                       (lambda (line)
                         (let ((trimmed (string-trim line)))
                           (when (and (not (string-empty-p trimmed))
                                      (not (string-prefix-p "#" trimmed)))
                             (substring trimmed 0 (min 50 (length trimmed))))))
                       (split-string plan "\n"))
                      "Plan")))))
            
            (defun efs/cursor-plan-expected-path (state params)
              "Return the plan path Cursor should write for STATE and PARAMS."
              (let ((session-id (map-nested-elt state '(:session :id))))
                (when (and (stringp session-id) (>= (length session-id) 8))
                  (expand-file-name (format "%s-%s.plan.md"
                                            (efs/cursor-plan-sanitize-name
                                             (efs/cursor-plan-raw-name params))
                                            (substring session-id 0 8))
                                    (efs/cursor-plan-directory)))))
            
            (defun efs/cursor-plan-newest-session-file (session-id since)
              "Return the newest plan file for SESSION-ID written at or after SINCE."
              (let* ((dir (efs/cursor-plan-directory))
                     (prefix
                      (and (stringp session-id)
                           (>= (length session-id) 8)
                           (substring session-id 0 8)))
                     (files
                      (and prefix
                           (file-directory-p dir)
                           (directory-files dir
                                            t
                                            (concat
                                             "-"
                                             (regexp-quote prefix)
                                             "\\.plan\\.md\\'"))))
                     (fresh
                      (seq-filter
                       (lambda (file)
                         (let ((mtime (efs/cursor-plan-file-mtime file)))
                           (and mtime (not (time-less-p mtime since)))))
                       files)))
                (car
                 (sort fresh
                       (lambda (left right)
                         (time-less-p
                          (efs/cursor-plan-file-mtime right)
                          (efs/cursor-plan-file-mtime left)))))))
            
            (defun efs/cursor-plan-open (path)
              "Visit PATH and show it in another window."
              (when (file-readable-p path)
                (let ((buffer (find-file-noselect path)))
                  (with-current-buffer buffer
                    (when (and buffer-file-name
                               (not (verify-visited-file-modtime buffer)))
                      (revert-buffer :ignore-auto :noconfirm :preserve-modes)))
                  (pop-to-buffer buffer)
                  (message "Opened Cursor plan: %s" path))))
            
            (defun efs/cursor-plan-wait-and-open
                (path previous-mtime session-id since attempts)
              "Open PATH once Cursor has written it, else retry.
            PREVIOUS-MTIME is PATH's modification time before the request.
            SESSION-ID and SINCE identify a fallback file if PATH never appears.
            ATTEMPTS is the remaining poll count."
              (cond
               ((and path
                     (file-readable-p path)
                     (let ((mtime (efs/cursor-plan-file-mtime path)))
                       (and mtime
                            (or (null previous-mtime)
                                (time-less-p previous-mtime mtime)))))
                (efs/cursor-plan-open path))
               ((> attempts 0)
                (run-at-time 0.1 nil #'efs/cursor-plan-wait-and-open
                             path
                             previous-mtime
                             session-id
                             since
                             (1- attempts)))
               ((efs/cursor-plan-newest-session-file session-id since)
                (efs/cursor-plan-open
                 (efs/cursor-plan-newest-session-file session-id since)))
               (t
                (message "Cursor plan file not found for session %s"
                         (or session-id "unknown")))))
            
            (defun efs/agent-shell-open-cursor-plan-advice (orig-fun &rest args)
              "After `cursor/create_plan', open the plan file Cursor writes.
            ORIG-FUN is `agent-shell--on-request'.  ARGS are its keyword arguments."
              (let* ((state (plist-get args :state))
                     (acp-request (plist-get args :acp-request))
                     (params
                      (and (listp acp-request) (map-elt acp-request 'params)))
                     (create-plan-p
                      (and (listp acp-request)
                           (equal
                            (map-elt acp-request 'method) "cursor/create_plan")))
                     (path
                      (and create-plan-p
                           state
                           params
                           (efs/cursor-plan-expected-path state params)))
                     (previous-mtime (and path (efs/cursor-plan-file-mtime path)))
                     (session-id
                      (and state (map-nested-elt state '(:session :id))))
                     (since (current-time)))
                (apply orig-fun args)
                (when create-plan-p
                  (efs/cursor-plan-wait-and-open
                   path previous-mtime session-id since 50))))
            
            (advice-add
             'agent-shell--on-request
             :around #'efs/agent-shell-open-cursor-plan-advice)
          '';
          custom.agent-shell-cursor-acp-command = [
            ''"cursor-agent"''
            ''"acp"''
          ];
        };

        agent-ui = {
          enable = true;
          after = [ "agent-shell" ];
          config = ''
            (agent-ui-mode 1)
              (with-eval-after-load 'evil
                (evil-set-initial-state 'agent-ui-canvas-mode 'emacs))
          '';
        };

        agent-workspace = {
          enable = true;
          extraPackages = [
            pkgs.jujutsu
            pkgs.obr
          ];
          setopt.agent-workspace-kind = "'cursor";
          generalOne.global-leader."PA" = "'agent-workspace-open";
        };
      };
    };
  };
}
