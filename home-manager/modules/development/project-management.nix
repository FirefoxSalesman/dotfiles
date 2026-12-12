{ inputs, ... }:
{
  perSystem =
    { pkgs, system, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      overlayAttrs = { inherit (inputs.jujutsu-lfs.packages.${system}) jujutsu; };
      packages.code-review = epkgs.callPackage epkgs.trivialBuild rec {
        pname = "code-review";
        version = "pinned";
        src = inputs.code-review;
        propagatedUserEnvPkgs = with epkgs; [
          closql
          magit
          transient
          a
          ghub
          uuidgen
          deferred
          markdown-mode
          forge
          emojify
        ];
        buildInputs = propagatedUserEnvPkgs;
      };
    };

  flake.homeModules.development =
    { pkgs, lib, ... }:
    {
      programs = {
        mcp.servers.jj = {
          enabled = true;
          command = "${pkgs.nodejs}/bin/npx";
          args = [
            "-y"
            "jj-mcp-server"
          ];
        };
        emacs.init = {
          ide = {
            magit = {
              enable = true;
              forge = true;
              todo = true;
            };
            git-modes.enable = true;
            project = true;
          };
          usePackage = {
            magit =
              let
                mkMajutsuCmd = name: magitCommand: majutsuCommand: ''
                  (defun efs/vcs-${name} ()
                                 "Do a magit/jutsu ${name} depending on what kind of repo we have."
                                  (interactive)
                                  (require 'majutsu)
                                  (if (majutsu-toplevel)
                                      (progn ${majutsuCommand})
                                      ${magitCommand}))
                '';
              in
              {
                setopt.magit-process-find-password-functions = [ "'magit-process-password-auth-source" ];
                preface = ''
                  (defun efs/vcs-status (&optional dir)
                                 "Do a magit/jutsu status depending on what kind of repo we have."
                                  (interactive)
                                  (require 'majutsu)
                                  (if (majutsu-toplevel dir)
                                      (progn (majutsu dir))
                                      (magit dir)))
                          ${mkMajutsuCmd "commit" "(magit-commit)" "(majutsu-bookmark-advance) (majutsu-commit)"}
                          ${mkMajutsuCmd "pull" "(magit-pull)" "(call-interactively 'majutsu-git-fetch)"}
                          ${mkMajutsuCmd "push" "(magit-push)" "(call-interactively 'majutsu-git-push)"}
                          ${mkMajutsuCmd "branch" "(call-interactively (magit-branch))" "(majutsu-bookmark)"}
                '';
                generalOne.project-prefix-map = {
                  "v" = "'efs/vcs-status";
                  "c" = "'efs/vcs-commit";
                  "p" = "'efs/vcs-pull";
                  "P" = "'efs/vcs-push";
                  "b" = "'efs/vcs-branch";
                };
                bindLocal.project-prefix-map = lib.mkForce { };
                generalOneConfig = {
                  magit-mode-map = {
                    "e" = "'evil-next-visual-line";
                    "B" = "'evil-goto-line";
                  };
                  magit-status-mode-map."j" = "'magit-unstage-files";
                };
              };

            code-review.enable = lib.mkForce false;

            majutsu = {
              enable = true;
              extraPackages = [ pkgs.jujutsu ];
              command = [ "majutsu-git-fetch" ];
              extraConfig = ":autoload majutsu-repository-config-id";
              hook = [
                {
                  names = [
                    "find-file"
                    "after-revert"
                  ];
                  actions = [ "'majutsu-conflict-ensure-mode" ];
                }
              ];
              generalTwoConfig.":n" = {
                majutsu-mode-map = {
                  "e" = "'evil-next-visual-line";
                  "o" = "'evil-previous-visual-line";
                  "B" = "'evil-goto-line";
                  "RET" = "'majutsu-edit";
                };
                majutsu-jjdescription-mode-map."A" = "'gptel-majutsu-generate-message";
              };
              setopt.majutsu-display-buffer-function = "'majutsu-display-buffer-same-window-except-diff-v1";
              config = ''
                (magit-add-section-hook
                 'majutsu-log-sections-hook #'magit-todos--insert-todos nil 'append)
                (majutsu-forge-mode)
                
                ;; Generate a description with gptel, mirroring
                ;; `gptel-magit-generate-message'.
                (defconst gptel-majutsu-prompt-conventional-commits
                  "You are an expert at writing Git commits. Your job is to write a short clear commit message that summarizes the changes.
                
                                The commit message should be structured as follows:
                
                                    <type>(<optional scope>): <description>
                
                                    [optional body]
                
                                - Commits MUST be prefixed with a type, which consists of one of the followings words: build, chore, ci, docs, feat, fix, perf, refactor, style, test
                                - The type feat MUST be used when a commit adds a new feature
                                - The type fix MUST be used when a commit represents a bug fix
                                - An optional scope MAY be provided after a type. A scope is a phrase describing a section of the codebase enclosed in parenthesis, e.g., fix(parser):
                                - A description MUST immediately follow the type/scope prefix. The description is a short description of the code changes, e.g., fix: array parsing issue when multiple spaces were contained in string.
                                - Try to limit the whole subject line to 60 characters
                                - Capitalize the subject line
                                - Do not end the subject line with any punctuation
                                - A longer commit body MAY be provided after the short description, providing additional contextual information about the code changes. The body MUST begin one blank line after the description.
                                - Use the imperative mood in the subject line
                                - Keep the body short and concise (omit it entirely if not useful)"
                  "A prompt adapted from Conventional Commits.")
                
                (defcustom gptel-majutsu-commit-prompt
                  gptel-majutsu-prompt-conventional-commits
                  "The prompt to use for generating a JJ commit description."
                  :type 'string
                  :group 'majutsu)
                
                (defcustom gptel-majutsu-max-tokens 2048
                  "Maximum number of tokens to request for a description."
                  :type '(choice (const :tag "Backend default" nil) (natnum :tag "Tokens"))
                  :group 'majutsu)
                
                (defun gptel-majutsu--format-commit-message (message)
                  "Format commit description MESSAGE nicely."
                  (with-temp-buffer
                    (insert message)
                    (text-mode)
                    (setq fill-column
                          (or majutsu-jjdescription-summary-max-length
                              majutsu-jjdescription-fill-column
                              72))
                    (fill-region (point-min) (point-max))
                    (goto-char (point-max))
                    (unless (bolp)
                      (insert ?\n))
                    (buffer-string)))
                
                (defun gptel-majutsu--generate (rev buffer)
                  "Generate a description for REV and insert it into BUFFER."
                  (require 'gptel)
                  (let ((diff
                         (majutsu-jj-buffer-string
                          "--ignore-working-copy" "diff" "--git" "-r" rev)))
                    (when (string-empty-p (string-trim diff))
                      (user-error "No changes to describe for %s" rev))
                    ;; A global `gptel-use-tools' value of `force' sends
                    ;; `tool_choice: required' even when no tools exist, and a
                    ;; global `gptel-max-tokens' can exceed the model limit.
                    ;; Use safe values for this one-shot request.
                    ;;
                    ;; Pass BUFFER through gptel's request context instead of
                    ;; capturing it in the callback: package `:config' bodies
                    ;; are evaluated by `eval-after-load', which loses lexical
                    ;; bindings.
                    (let ((gptel-use-tools nil)
                          (gptel-max-tokens gptel-majutsu-max-tokens))
                      (gptel-request
                       diff
                       :system gptel-majutsu-commit-prompt
                       :context (list :buffer buffer)
                       :callback
                       (lambda (response info)
                         (cond
                          ((and (stringp response) (not (string-empty-p response)))
                           (let ((target
                                  (plist-get (plist-get info :context) :buffer)))
                             (when (buffer-live-p target)
                               (with-current-buffer target
                                 (let ((inhibit-read-only t))
                                   (majutsu-jjdescription--replace-message
                                    (gptel-majutsu--format-commit-message
                                     response)))))))
                          ((null response)
                           (message "gptel-majutsu: No description generated (%s)"
                                    (or (plist-get info :status) "no response")))
                          ;; Reasoning chunks, tool calls, and the final
                          ;; streaming sentinel are not descriptions.
                          (t
                           nil)))))))
                
                (defun gptel-majutsu-generate-message ()
                  "Generate a JJ commit description for the current buffer."
                  (interactive)
                  (unless (bound-and-true-p majutsu-jjdescription-mode)
                    (user-error "Not in a JJ description buffer"))
                  (let*
                      ((buffer (current-buffer))
                       (default-directory
                        (or
                         (majutsu-jjdescription--bind-repository-root)
                         (user-error
                          "No repository associated with this JJ description buffer")))
                       (rev
                        (or (majutsu-jjdescription--change-id)
                            (user-error
                             "No JJ Change ID in this description buffer"))))
                    (gptel-majutsu--generate rev buffer)
                    (message "gptel-majutsu: Generating commit description...")))
                
                ;; Generate a description before opening the description buffer, so
                ;; the buffer appears once with the generated text already in place.
                
                (defvar gptel-majutsu--pending-descriptions nil
                  "Alist of Change IDs to generated descriptions waiting to be inserted.")
                
                (defun gptel-majutsu--change-id (rev)
                  "Return the Change ID of REV."
                  (string-trim
                   (majutsu-jj-buffer-string
                    "--ignore-working-copy" "log" "--no-graph" "-r" rev "-T" "change_id")))
                
                (defun gptel-majutsu--queue-description (rev message)
                  "Queue MESSAGE for REV's description buffer, then open that buffer."
                  (let ((change-id (gptel-majutsu--change-id rev)))
                    (push (cons change-id message) gptel-majutsu--pending-descriptions)
                    (majutsu-run-jj-with-editor (list "describe" "-r" rev))))
                
                (defun gptel-majutsu--insert-pending-description (&rest _)
                  "Insert a queued generated description into the current buffer."
                  (when-let* ((change-id (majutsu-jjdescription--change-id))
                              (entry
                               (seq-find
                                (lambda (entry)
                                  ;; Description buffers show an abbreviated Change ID.
                                  (string-prefix-p change-id (car entry)))
                                gptel-majutsu--pending-descriptions)))
                    (setq gptel-majutsu--pending-descriptions
                          (delq entry gptel-majutsu--pending-descriptions))
                    (let ((inhibit-read-only t))
                      (majutsu-jjdescription--replace-message (cdr entry))
                      (goto-char (point-min)))))
                
                ;; Run after the complete setup, so the inserted text leaves the
                ;; buffer marked as modified.
                (advice-add 'majutsu-jjdescription-setup :after
                            #'gptel-majutsu--insert-pending-description)
                
                (defun gptel-majutsu-describe ()
                  "Generate a description for the revision at point, then edit it."
                  (interactive)
                  (require 'gptel)
                  (let*
                      ((rev (or (magit-section-value-if 'jj-commit) "@"))
                       (default-directory
                        (or (majutsu-toplevel)
                            (user-error "Not inside a JJ repository")))
                       (diff
                        (majutsu-jj-buffer-string
                         "--ignore-working-copy" "diff" "--git" "-r" rev)))
                    (when (string-empty-p (string-trim diff))
                      (user-error "No changes to describe for %s" rev))
                    ;; Keep the request self-contained: package `:config' bodies are
                    ;; evaluated by `eval-after-load', which loses lexical bindings.
                    (let ((gptel-use-tools nil)
                          (gptel-max-tokens gptel-majutsu-max-tokens))
                      (gptel-request
                       diff
                       :system gptel-majutsu-commit-prompt
                       :context (list :rev rev :root default-directory)
                       :callback
                       (lambda (response info)
                         (cond
                          ((and (stringp response) (not (string-empty-p response)))
                           (let* ((context (plist-get info :context))
                                  (rev (plist-get context :rev))
                                  (root (plist-get context :root)))
                             (let ((default-directory root))
                               (gptel-majutsu--queue-description
                                rev
                                (gptel-majutsu--format-commit-message response)))))
                          ((null response)
                           (message "gptel-majutsu: No description generated (%s)"
                                    (or (plist-get info :status) "no response")))
                          (t
                           nil))))
                      (message "gptel-majutsu: Generating commit description for %s..." rev))))
                
                (transient-append-suffix 'majutsu-dispatch "c"
                  '("D" "Describe (gptel)" gptel-majutsu-describe))
              '';
            };

            hutch = {
              enable = true;
              after = [ "magit" ];
              setopt.hutch-scopes = [ "':unpushed" ];
              config = ''
		(hutch-add-review-binding)
		
		;; `hutch-backend' is nil by default and `hutch--review-scope' errors
		;; instead of falling back to `gptel-backend' as its docstring claims.
		(advice-add
		 'hutch-magit-review
		 :around
		 (lambda (original-fun &rest args)
		   (require 'gptel)
		   (let ((hutch-backend (or hutch-backend gptel-backend)))
		     (apply original-fun args))))
		
		(general-advice-add
		 'hutch--collect-unpushed
		 :around
		 (lambda (original-fun &rest args)
		   (require 'majutsu)
		   (if-let ((root (majutsu-toplevel)))
		       (let* ((default-directory root)
		              ;; Snapshot first: the head commit must contain the
		              ;; current working-copy changes.
		              (head
		               (majutsu-jj-string
		                "log" "-r" "@" "--no-graph" "-T" "commit_id"))
		              ;; Closest remote bookmark that is an ancestor of @ is
		              ;; the pushed frontier; everything after it is unpushed.
		              (base
		               (majutsu-jj-string
		                "log"
		                "-r"
		                "heads(remote_bookmarks() & ::@)"
		                "--no-graph"
		                "-T"
		                "commit_id"))
		              (manifest
		               (and head base (hutch--git-diff-numstat base head))))
		         (and manifest
		              (hutch--make-scope :unpushed head base manifest)))
		     (apply original-fun args))))
	      '';
            };

            project = {
              setopt.project-vc-extra-root-markers = [ ''".jj"'' ];
              preface = ''
                (defun efs/super-project-root (may-prompt)
                  "Get the deepest project root directory. MAY-PROMPT does nothing."
                  (require 'majutsu)
                  (require 'magit)
                  (cond
                   ((majutsu-toplevel) (majutsu-toplevel))
                   ((magit-toplevel) (magit-toplevel))
                   (t (consult--default-project-function may-prompt))))
              '';
            };

            projection-multi.config = ''
              (advice-add
               'projection-multi-npm-scripts--targets-from-file2
               :override
               (lambda ()
                 (hash-table-keys
                  (gethash
                   "scripts"
                   (with-temp-buffer
                     (insert-file-contents
                      (expand-file-name
                       (concat (project-root (project-current)) "package.json")))
                     (json-parse-string (buffer-string)))))))
              
              (with-eval-after-load 'projection-types
                (advice-add
                 'projection-gradle-run-build
                 :override (lambda () (projection-gradle--command "build")))
              
                (oset
                 projection-project-type-gradle
                 run
                 "./gradlew --no-daemon --parallel runClient"))
            '';

            forge.config = ''
              (add-to-list 'forge-alist '("gitlab.tetramem-eng.com" "gitlab.tetramem-eng.com/api/v4" "gitlab.tetramem-eng.com"
                forge-gitlab-repository))'';
          };
        };
      };
    };
}
