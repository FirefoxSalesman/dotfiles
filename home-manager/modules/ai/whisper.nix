{ self, inputs, ... }:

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
    imports = self.mkKeyedModules [ "hydra" ];
    programs.emacs.init.usePackage = {
      whisper = {
        enable = true;
        extraPackages = [ pkgs.cmake ];
        generalOne.global-leader."W" = '''(whisper-hydra/body :which-key "Whisper")'';
        setopt.whisper-install-directory = ''(concat user-emacs-directory "/whisper")'';
        config = ''
          (require 'phony)
          (remove-hook 'whisper-before-transcription-hook #'whisper--check-buffer-read-only-p)
          (add-hook 'whisper-before-transcription-hook #'sacha-whisper-prepare-grammar)
          (advice-add 'whisper-command :filter-return #'sacha-whisper-add-grammar-args)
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
          (require 'cl-lib)
          (require 'subr-x)
          (require 'seq)
          (require 'phony)
          (require 'phony-parser)
          (require 'phony-model)
          (require 'phony-pattern)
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
          
          ;;; Phony command grammar for whisper.cpp
          
          (defvar sacha-whisper--grammar-file nil
            "GBNF grammar file for the current command-mode whisper recording.")
          
          (defvar sacha-whisper--grammar-path nil
            "Reusable temporary file path for generated whisper GBNF grammars.")
          
          (defconst sacha-whisper-grammar--not-found (make-symbol "not-found"))
          
          (defvar sacha-whisper-grammar--nullable-memo nil)
          (defvar sacha-whisper-grammar--rule-memo nil)
          (defvar sacha-whisper-grammar--rule-visiting nil)
          
          (defun sacha-whisper-grammar--make-seq (nodes)
            "Return normalized sequence AST for NODES."
            (if (memq 'none nodes)
                'none
              (let ((nodes (delq 'epsilon nodes)))
                (cond
                 ((null nodes) 'epsilon)
                 ((null (cdr nodes)) (car nodes))
                 (t (cons 'seq nodes))))))
          
          (defun sacha-whisper-grammar--make-alt (nodes)
            "Return normalized alternative AST for NODES."
            (let ((nodes (cl-remove-duplicates (delq 'none nodes) :test #'eq)))
              (cond
               ((null nodes) 'none)
               ((null (cdr nodes)) (car nodes))
               (t (cons 'alt nodes)))))
          
          (defun sacha-whisper-grammar--nullable-p (node)
            "Return non-nil if AST NODE can match no tokens."
            (unless sacha-whisper-grammar--nullable-memo
              (setq sacha-whisper-grammar--nullable-memo (make-hash-table :test #'eq)))
            (let ((cached (gethash node sacha-whisper-grammar--nullable-memo
                                   sacha-whisper-grammar--not-found)))
              (unless (eq cached sacha-whisper-grammar--not-found)
                (setq cached (and cached t)))
              (if (eq cached sacha-whisper-grammar--not-found)
                  (let ((value
                         (pcase node
                           ('epsilon t)
                           ('none nil)
                           (`(word . ,_) nil)
                           (`(seq . ,nodes)
                            (seq-every-p #'sacha-whisper-grammar--nullable-p nodes))
                           (`(alt . ,nodes)
                            (seq-some #'sacha-whisper-grammar--nullable-p nodes))
                           (`(opt . ,_) t)
                           (`(star . ,_) t)
                           (`(plus . ,child)
                            (sacha-whisper-grammar--nullable-p child))
                           (_ (error "Unknown grammar AST node: %S" node)))))
                    (puthash node value sacha-whisper-grammar--nullable-memo)
                    value)
                cached)))
          
          (defun sacha-whisper-grammar--make-opt (node)
            "Return optional AST for NODE."
            (cond
             ((memq node '(none epsilon)) 'epsilon)
             ((sacha-whisper-grammar--nullable-p node) node)
             (t (cons 'opt node))))
          
          (defun sacha-whisper-grammar--make-star (node)
            "Return zero-or-more AST for NODE."
            (if (memq node '(none epsilon))
                'epsilon
              (cons 'star node)))
          
          (defun sacha-whisper-grammar--make-plus (node)
            "Return one-or-more AST for NODE."
            (cond
             ((eq node 'none) 'none)
             ((eq node 'epsilon) 'epsilon)
             (t (cons 'plus node))))
          
          (defun sacha-whisper-grammar--quote-char (char)
            "Return a GBNF literal matching CHAR."
            (concat "\""
                    (pcase char
                      (?\" "\\\"")
                      (?\\ "\\\\")
                      (_ (char-to-string char)))
                    "\""))
          
          (defun sacha-whisper-grammar--char-expr (char)
            "Return GBNF expression matching CHAR case-insensitively for letters."
            (cond
             ((and (>= char ?a) (<= char ?z))
              (format "[%c%c]" char (- char 32)))
             ((and (>= char ?A) (<= char ?Z))
              (format "[%c%c]" char (+ char 32)))
             (t (sacha-whisper-grammar--quote-char char))))
          
          (defun sacha-whisper-grammar--word-ast (word)
            "Return AST for literal token WORD."
            (let ((normalized (sacha-phony-sanitize-literal word)))
              (if (string-empty-p normalized)
                  '(word . "ppunct")
                (cons 'word
                      (concat "opunct "
                              (mapconcat (lambda (char)
                                           (concat (sacha-whisper-grammar--char-expr char)
                                                   " opunct"))
                                         normalized
                                         " "))))))
          
          (defun sacha-whisper-grammar--literal-ast (string)
            "Return AST for literal STRING."
            (sacha-whisper-grammar--make-seq
             (mapcar #'sacha-whisper-grammar--word-ast (string-split (or string "")))))
          
          (defun sacha-whisper-grammar--pattern-ast (pattern)
            "Return AST for phony PATTERN."
            (cond
             ((phony-pattern--literal-p pattern)
              (sacha-whisper-grammar--literal-ast
               (phony-pattern--literal-string pattern)))
             ((phony-pattern--sequence-p pattern)
              (sacha-whisper-grammar--make-seq
               (mapcar #'sacha-whisper-grammar--pattern-ast
                       (phony-pattern--sequence-patterns pattern))))
             ((phony-pattern--alternative-p pattern)
              (sacha-whisper-grammar--make-alt
               (mapcar #'sacha-whisper-grammar--pattern-ast
                       (phony-pattern--alternative-patterns pattern))))
             ((phony-pattern--optional-p pattern)
              (sacha-whisper-grammar--make-opt
               (sacha-whisper-grammar--pattern-ast
                (phony-pattern--optional-pattern pattern))))
             ((phony-pattern--one-or-more-p pattern)
              (sacha-whisper-grammar--make-plus
               (sacha-whisper-grammar--pattern-ast
                (phony-pattern--one-or-more-pattern pattern))))
             ((phony-pattern--zero-or-more-p pattern)
              (sacha-whisper-grammar--make-star
               (sacha-whisper-grammar--pattern-ast
                (phony-pattern--zero-or-more-pattern pattern))))
             ((phony-pattern--argument-p pattern)
              (sacha-whisper-grammar--pattern-ast
               (phony-pattern--argument-pattern pattern)))
             ((phony-pattern--rule-p pattern)
              (let ((rule (phony--resolved (phony-pattern--rule-reference pattern))))
                (if rule
                    (sacha-whisper-grammar--rule-ast rule)
                  'none)))
             ((phony-pattern--builtin-word-p pattern)
              '(word . "anyword"))
             ((phony-pattern--builtin-phrase-p pattern)
              (sacha-whisper-grammar--make-plus '(word . "anyword")))
             (t (error "Unknown phony pattern: %S" pattern))))
          
          (defun sacha-whisper-grammar--rule-ast (rule)
            "Return AST for phony RULE."
            (cond
             ((null rule) 'none)
             ((not (phony--rule-active-p rule)) 'none)
             ((gethash rule sacha-whisper-grammar--rule-memo))
             ((gethash rule sacha-whisper-grammar--rule-visiting)
              (error "Phony rule cycle in grammar: %s" (phony--rule-name rule)))
             (t
              (puthash rule t sacha-whisper-grammar--rule-visiting)
              (unwind-protect
                  (let ((ast
                         (cond
                          ((phony--procedure-rule-p rule)
                           (sacha-whisper-grammar--pattern-ast
                            (phony--procedure-rule-pattern rule)))
                          ((phony--dictionary-p rule)
                           (sacha-whisper-grammar--make-alt
                            (mapcar (lambda (entry)
                                      (sacha-whisper-grammar--literal-ast
                                       (if (consp entry) (car entry) entry)))
                                    (phony--dictionary-mapping rule))))
                          ((phony--open-rule-p rule)
                           (sacha-whisper-grammar--make-alt
                            (mapcar #'sacha-whisper-grammar--rule-ast
                                    (phony--open-rule-effective-alternatives rule))))
                          ((phony--interface-rule-p rule)
                           (let ((provider (phony--interface-resolved-provider rule)))
                             (if provider
                                 (sacha-whisper-grammar--rule-ast provider)
                               'none)))
                          (t (error "Unknown phony rule type: %S" rule)))))
                    (puthash rule ast sacha-whisper-grammar--rule-memo)
                    ast)
                (remhash rule sacha-whisper-grammar--rule-visiting)))))
          
          (defun sacha-whisper-grammar--root-ast (grammar)
            "Return AST for active interactive commands in GRAMMAR."
            (let* ((entries
                    (seq-keep
                     (lambda (rule)
                       (when (and (phony--procedure-rule-p rule)
                                  (phony--interactive-p rule)
                                  (phony--rule-active-p rule))
                         (let ((ast (sacha-whisper-grammar--rule-ast rule)))
                           (unless (eq ast 'none)
                             (cons rule ast)))))
                     (phony--get-rules grammar)))
                   (group
                    (lambda (begin end)
                      (sacha-whisper-grammar--make-alt
                       (seq-map
                        #'cdr
                        (seq-filter
                         (lambda (entry)
                           (let ((rule (car entry)))
                             (and (eq (and (phony--procedure-rule-anchor-beginning-p rule)
                                           t)
                                      begin)
                                  (eq (and (phony--procedure-rule-anchor-end-p rule)
                                           t)
                                      end))))
                         entries))))))
              (let* ((lonely (funcall group t t))
                     (first (funcall group t nil))
                     (middle (funcall group nil nil))
                     (last (funcall group nil t))
                     (anchored
                      (sacha-whisper-grammar--make-seq
                       (list (sacha-whisper-grammar--make-opt first)
                             (sacha-whisper-grammar--make-star middle)
                             (sacha-whisper-grammar--make-opt last)))))
                (sacha-whisper-grammar--make-alt (list lonely anchored)))))
          
          (defun sacha-whisper-grammar--render (root)
            "Render AST ROOT as a GBNF grammar string, or nil if empty."
            (let ((memo (make-hash-table :test #'eq))
                  (counter 0)
                  (lines '())
                  (sacha-whisper-grammar--nullable-memo (make-hash-table :test #'eq)))
              (cl-labels
                  ((emit (name body)
                         (push (format "%s ::= %s" name body) lines))
                   (new-name ()
                             (setq counter (1+ counter))
                             (format "r%d" counter))
                   (n-name (node)
                           (cond
                            ((memq node '(none epsilon)) nil)
                            ((not (eq (gethash node memo sacha-whisper-grammar--not-found)
                                      sacha-whisper-grammar--not-found))
                             (gethash node memo))
                            (t
                             (let ((name (n-name-1 node)))
                               (puthash node name memo)
                               name))))
                   (n-name-1 (node)
                             (pcase node
                               (`(word . ,expr)
                                (let ((name (new-name)))
                                  (emit name expr)
                                  name))
                               (`(seq . ,nodes)
                                (let ((alternatives '())
                                      (rest nodes))
                                  (while rest
                                    (let* ((child (car rest))
                                           (tail (cdr rest))
                                           (child-name (n-name child)))
                                      (when child-name
                                        (let ((production child-name))
                                          (dolist (later tail)
                                            (let ((later-name (n-name later)))
                                              (when later-name
                                                (setq production
                                                      (concat
                                                       production
                                                       " "
                                                       (if (sacha-whisper-grammar--nullable-p
                                                            later)
                                                           (format "(sp %s)?" later-name)
                                                         (format "sp %s" later-name)))))))
                                          (push production alternatives)))
                                      (setq rest (if (sacha-whisper-grammar--nullable-p child)
                                                     tail
                                                   nil))))
                                  (when alternatives
                                    (let ((name (new-name)))
                                      (emit name (string-join (nreverse alternatives)
                                                              " | "))
                                      name))))
                               (`(alt . ,nodes)
                                (let ((names (delq nil (mapcar #'n-name nodes))))
                                  (when names
                                    (let ((name (new-name)))
                                      (emit name (string-join names " | "))
                                      name))))
                               (`(opt . ,child)
                                (n-name child))
                               (`(star . ,child)
                                (when-let* ((child-name (n-name child)))
                                  (let ((name (new-name)))
                                    (emit name (format "%s (sp %s)*"
                                                       child-name child-name))
                                    name)))
                               (`(plus . ,child)
                                (when-let* ((child-name (n-name child)))
                                  (let ((name (new-name)))
                                    (emit name (format "%s (sp %s)*"
                                                       child-name child-name))
                                    name)))
                               (_ (error "Unknown grammar AST node: %S" node)))))
                (when-let* ((root-name (n-name root)))
                  (emit "root" (format "ows %s ows" root-name))
                  (emit "ows" "[ \\t\\r\\n]*")
                  (emit "sp" "[ \\t\\r\\n]+")
                  (emit "punct" "[.,!?:-]")
                  (emit "opunct" "punct*")
                  (emit "ppunct" "punct+")
                  (emit "anyword" "[^ \\t\\r\\n]+")
                  (concat (string-join (nreverse lines) "\n") "\n")))))
          
          (defun sacha-whisper-grammar-string ()
            "Return a GBNF grammar for active phony commands, or nil if empty."
            (when (or phony--exported-grammar (fboundp 'phony--finalize-grammar))
              (let* ((sacha-whisper-grammar--nullable-memo (make-hash-table :test #'eq))
                     (sacha-whisper-grammar--rule-memo (make-hash-table :test #'eq))
                     (sacha-whisper-grammar--rule-visiting (make-hash-table :test #'eq))
                     (grammar (or phony--exported-grammar (phony--finalize-grammar)))
                     (root (sacha-whisper-grammar--root-ast grammar)))
                (unless (eq root 'none)
                  (sacha-whisper-grammar--render root)))))
          
          (defun sacha-whisper-prepare-grammar ()
            "Prepare a whisper.cpp GBNF grammar for the current recording."
            (setq sacha-whisper--grammar-file nil)
            (when (eq sacha-whisper-current-mode 'command)
              (condition-case err
                  (when-let* ((grammar (sacha-whisper-grammar-string)))
                    (let ((file (or sacha-whisper--grammar-path
                                    (setq sacha-whisper--grammar-path
                                          (make-temp-file "sacha-whisper-phony-" nil
                                                          ".gbnf")))))
                      (with-temp-file file
                        (insert grammar))
                      (setq sacha-whisper--grammar-file file)))
                (error
                 (message "Whisper: could not build phony grammar: %s"
                          (error-message-string err))))))
          
          (defun sacha-whisper-whispercpp-command-p (command)
            "Return non-nil if COMMAND invokes the whisper.cpp CLI."
            (let ((program (car command)))
              (and (stringp program)
                   (member (file-name-nondirectory program)
                           '("whisper-cli" "whisper-cli.exe"
                             "main" "main.exe" "whisper-cpp")))))
          
          (defun sacha-whisper-add-grammar-args (command)
            "Append phony GBNF grammar arguments to whisper.cpp COMMAND."
            (if (and (eq sacha-whisper-current-mode 'command)
                     (not (bound-and-true-p whisper-server-mode))
                     sacha-whisper--grammar-file
                     (file-readable-p sacha-whisper--grammar-file)
                     (sacha-whisper-whispercpp-command-p command)
                     (not (member "--grammar" command)))
                (append command
                        (list "--grammar" sacha-whisper--grammar-file
                              "--grammar-rule" "root"
                              "--grammar-penalty" "100"))
              command))
          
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
