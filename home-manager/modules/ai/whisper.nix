{ inputs, ... }:

{
  perSystem =
    { pkgs, ... }:
    let
      epkgs = pkgs.emacs.pkgs;
    in
    {
      packages.whisper = (
        epkgs.callPackage epkgs.trivialBuild rec {
          pname = "whisper";
          version = "current";
          src = inputs.whisper;

          propagatedUserEnvPkgs = with epkgs; [ ];

          buildInputs = propagatedUserEnvPkgs;
        }
      );
    };

  flake.homeModules.voice = { pkgs, ... }: {
    imports = [ inputs.self.homeModules.hydra ];
    programs.emacs.init.usePackage = {
      whisper = {
        enable = true;
        extraPackages = [ pkgs.cmake ];
        generalOne.global-leader."W" = '''(whisper-hydra/body :which-key "Whisper")'';
        setopt.whisper-install-directory = ''(concat user-emacs-directory "/whisper")'';
        config = ''
          (require 'phony)
          (remove-hook 'whisper-before-transcription-hook #'whisper--check-buffer-read-only-p)
        '';
        extraConfig = ''
          :pretty-hydra
          ((:color amaranth :pre (global-hatty-mode 1) :post (global-hatty-mode -1))
            ("Mode"
             (("c" sacha-whisper-command-mode "command")
              ("t" sacha-whisper-dictation-mode "dictation"))
             "Act"
             (("r" whisper-run "run")
              ("f" whisper-file "file"))
             "Quit"
             (("<escape>" nil "quit" :color blue :exit t)
              ("<return>" nil "quit" :color blue :exit t))))
        '';
      };

      phony = {
        enable = true;
        generalOne.global-leader = {
          "Wc" = "'sacha-whisper-command-mode";
          "Wd" = "'sacha-whisper-dictation-mode";
        };
        preface = ''
          (require 'phony-parser)
          (define-error 'sacha-phony-not-parsed "Sentence not parsed." 'error)
          
          (defvar sacha-whisper-current-mode 'command
            "Current whisper input mode: `command' or `dictation'.")
          
          (defun sacha-phony-sanitize-literal (s)
            "Lowercase and remove punctuation in S."
            (replace-regexp-in-string "[-,\\.!?:]" "" (downcase s)))
          
          (defun sacha-phony-evaluate (sentence)
            "Evaluate SENTENCE.
          Throw 'not-parsed if not parsed.
          Based on `phony-test--evaluate'."
            (let ((parses (phony-parser--parse-utterance sentence)))
              (unless parses
                (signal 'sacha-phony-not-parsed sentence))
              (phony--evaluate-ast (caar parses))))
          
          (defun sacha-whisper-phony (text)
            "Evaluate TEXT using phony.el definitions.
          Lower-case the first letter of TEXT to match command definitions.
          Useful in `speech-input-commands'."
            (sacha-phony-evaluate
             (concat
              (downcase (substring text 0 1))
              (if (> (length text) 1)
                  (substring text 1)
                "")))
            "")
          
          (defun sacha-number-to-words (n)
            "Convert integer N to English words for phony parsing."
            (cond
             ((< n 10)
              (nth n '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine")))
             ((< n 20)
              (nth (- n 10) '("ten" "eleven" "twelve" "thirteen" "fourteen" "fifteen"
                              "sixteen" "seventeen" "eighteen" "nineteen")))
             ((< n 100)
              (let ((tens (floor n 10))
                    (rem (% n 10))
                    (tens-words '("" "" "twenty" "thirty" "forty" "fifty" "sixty"
                                  "seventy" "eighty" "ninety")))
                (if (= rem 0)
                    (nth tens tens-words)
                  (concat (nth tens tens-words) " " (sacha-number-to-words rem)))))
             ((< n 1000)
              (let ((hundreds (floor n 100))
                    (rem (% n 100)))
                (if (= rem 0)
                    (concat (sacha-number-to-words hundreds) " hundred")
                  (concat (sacha-number-to-words hundreds) " hundred and "
                          (sacha-number-to-words rem)))))
             (t (number-to-string n))))
          
          (defun sacha-whisper-insert-text (text)
            "Insert TEXT at the whisper marker or point, respecting read-only buffers."
            (when (and text (not (string-empty-p (string-trim text))))
              (let* ((marker (and (boundp 'whisper--marker) whisper--marker))
                     (buffer (cond
                              ((and (markerp marker) (marker-buffer marker))
                               (marker-buffer marker))
                              ((and (boundp 'whisper--point-buffer)
                                    (buffer-live-p whisper--point-buffer))
                               whisper--point-buffer)
                              (t (current-buffer)))))
                (with-current-buffer buffer
                  (if buffer-read-only
                      (message "Buffer is read-only; not inserting speech.")
                    (save-excursion
                      (when (and (markerp marker) (marker-position marker))
                        (goto-char marker))
                      (if (fboundp 'whisper--insert-text)
                          (whisper--insert-text text)
                        (insert text))
                      (when (and (markerp marker) (marker-position marker))
                        (set-marker marker (point)))))))))
          
          (defun sacha-whisper-command-process (text)
            "Run TEXT through phony commands.
          Return the original TEXT if no command matched."
            (let ((normalized
                   (replace-regexp-in-string
                    "\\b[0-9]+\\b"
                    (lambda (match)
                      (sacha-number-to-words (string-to-number match)))
                    text)))
              (condition-case err
                  (progn
                    (sacha-whisper-phony normalized)
                    "")
                (sacha-phony-not-parsed
                 (string-trim text))
                (error
                 ;; Command matched but failed, e.g. an editing command in a
                 ;; read-only buffer.  Don't fall back to inserting the words.
                 (message "Voice command failed: %s" (error-message-string err))
                 ""))))
          
          (defun sacha-whisper-dispatcher (text)
            "Route TEXT to phony commands or dictation insertion."
            (when (and text (not (string-empty-p (string-trim text))))
              (if (eq sacha-whisper-current-mode 'dictation)
                  (sacha-whisper-insert-text text)
                (let ((remaining (sacha-whisper-command-process text)))
                  (when (and remaining (not (string-empty-p remaining)))
                    (sacha-whisper-insert-text remaining))))))
          
          (defun sacha-whisper-command-mode ()
            "Switch whisper to command mode."
            (interactive)
            (setq sacha-whisper-current-mode 'command)
            (message "Whisper: command mode"))
          
          (defun sacha-whisper-dictation-mode ()
            "Switch whisper to dictation mode."
            (interactive)
            (setq sacha-whisper-current-mode 'dictation)
            (message "Whisper: dictation mode"))
          
          (defmacro efs/jarvis (name pattern &rest rest)
            "Define a phony command prefaced with `jarvis'."
            `(phony-defun
              ,name ,(mapcar (lambda (p) (concat "jarvis" p)) pattern) ,rest))
        '';
        setopt = {
          phony-export-function = "#'ignore";
          whisper-insert-text-at-point = "#'sacha-whisper-dispatcher";
        };
        config = ''
          (require 'phony-experimental)
          (phony-experimental-set-parser-literal-normalizer #'sacha-phony-sanitize-literal)
          ;; Voice command targets
          (phony-define-open-rule target)
          
          (phony-defun target-region "region"
          	     :contributes-to target
          	     (when (region-active-p)
          	       (cons (region-beginning) (region-end))))
          
          (phony-defun target-sentence "sentence"
          	     :contributes-to target
          	     (bounds-of-thing-at-point 'sentence))
          
          (phony-defun target-buffer "buffer"
          	     :contributes-to target
          	     (bounds-of-thing-at-point 'buffer))
          
          (phony-defun target-line "line"
          	     :contributes-to target
          	     (bounds-of-thing-at-point 'line))
          
          ;; Buffer commands
          (phony-defun sacha-phony-save-buffer ("save buffer")
          	     "Save current buffer."
          	     (save-buffer))
          
          (phony-defun sacha-phony-kill-buffer ("kill buffer")
          	     "Close current buffer."
          	     (kill-current-buffer))
          
          (phony-defun sacha-phony-switch-buffer ("switch buffer")
          	     "Switch active buffer."
          	     (consult-buffer))
          
          ;; Window commands
          (phony-defun efs-phony-down-window ("window down")
          	     "Move down one window."
          	     (pertab-focus-down))
          
          (phony-defun efs-phony-up-window ("window up")
          	     "Move up one window."
          	     (pertab-focus-up))
          
          (phony-defun efs-phony-down-window ("window left")
          	     "Move left one window."
          	     (pertab-focus-left))
          
          (phony-defun efs-phony-right-window ("window right")
          	     "Move right one window."
          	     (pertab-focus-right))
          
          (phony-defun efs-phony-delete-window ("delete window")
          	     "Close the current window."
          	     (pertab-close-window))
          
          (phony-defun efs-phony-delete-window-and-buffer ("delete window and buffer")
          	     "Close the current window and buffer."
          	     (pertab-kill-buffer-close-window))
          
          (phony-defun efs-phony-window-layout ("window layout")
          	     "Bring up the window layout menu."
          	     (pertab-layout-menu))
          
          (phony-defun efs/phony-tab-new ("tab new")
          	     "Create a new tab."
          	     (tab-new))
          
          (phony-defun efs/phony-tab-next ("tab next")
          	     "Go to next tab."
          	     (tab-next))
          
          (phony-defun efs/phony-tab-previous ("tab previous")
          	     "Go to previous tab."
          	     (tab-previous))
          
          ;; Editing commands
          (phony-defun sacha-phony-undo ("undo")
          	     "Undo the last change."
          	     (undo))
          
          (phony-defun sacha-phony-redo ("redo")
          	     "Redo the last undone change."
          	     (undo-redo))
          
          (phony-defun sacha-phony-yank ("yank")
          	     "Copy the region or current line."
          	     (if (region-active-p)
          		 (kill-ring-save (region-beginning) (region-end))
          	       (kill-ring-save (line-beginning-position) (line-end-position))))
          
          (phony-defun sacha-phony-paste ("paste")
          	     "Paste from the kill ring."
          	     (yank))
          
          (phony-defun sacha-phony-select-target ("select" (bounds target))
          	     "Select the target."
          	     (when bounds
          	       (goto-char (car bounds))
          	       (set-mark (cdr bounds))
          	       (activate-mark)))
          
          (phony-defun sacha-phony-delete-target ("delete" (bounds target))
          	     "Delete the target."
          	     (when bounds
          	       (delete-region (car bounds) (cdr bounds))))
          
          ;; Scrolling commands
          (phony-defun sacha-phony-scroll-up ("scroll up")
          	     "Scroll the page up."
          	     (scroll-up-command))
          
          (phony-defun sacha-phony-scroll-down ("scroll down")
          	     "Scroll the page down."
          	     (scroll-down-command))
          
          (phony-defun sacha-phony-scroll-top ("top")
          	     "Go to the beginning of the buffer."
          	     (beginning-of-buffer))
          
          (phony-defun sacha-phony-scroll-bottom ("bottom")
          	     "Go to the end of the buffer."
          	     (end-of-buffer))
          
          ;; Navigation commands
          (phony-defun sacha-phony-next-heading ("next heading")
          	     "Jump to the next visible heading."
          	     (org-next-visible-heading 1))
          
          (phony-defun sacha-phony-previous-heading ("previous heading")
          	     "Jump to the previous visible heading."
          	     (org-previous-visible-heading 1))
          
          (phony-defun sacha-phony-goto-line ("go to line" (n number))
          	     "Go to line N."
          	     (goto-line n))
          
          ;; Org commands
          (phony-defun sacha-phony-insert-heading ("insert heading")
          	     "Insert a new heading."
          	     (org-insert-heading))
          
          (phony-defun sacha-phony-tangle-file ("tangle file")
          	     "Tangle the current Org file."
          	     (when buffer-file-name
          	       (org-babel-tangle-file buffer-file-name)))
          
          (phony-defun efs/phony-off-the-grid ("jarvis play off the grid")
          	     "Play the song 'Off the Grid' by Kanye West."
          	     (mpc-clear)
          	     (mpc-add "off-the-grid.flac")
          	     (mpc-play))
          
          ;; Export synchronously and skip the daemon prompt; the server
          ;; package starts the daemon later in the config.
          (let ((phony--debounce-export-requests nil)
                (noninteractive t))
            (phony-mode 1)
          (phony-experimental-mode))
        '';
      };

      cursorfree = {
        enable = true;
        after = [ "phony" ];
        config = "(cursorfree-phony-mode)";
      };

      hatty = {
        enable = true;
        command = [ "global-hatty-mode" ];
      };
    };
  };
}
