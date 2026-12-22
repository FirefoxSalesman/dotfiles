{ inputs, self, ... }:

{
  perSystem =
    {
      lib,
      pkgs,
      config,
      ...
    }:
    {
      overlayAttrs = { inherit (config.packages) startOllama; };
      packages =
        let
          epkgs = pkgs.emacs.pkgs;
        in
        {
          startOllama = pkgs.writeShellScriptBin "start-ollama" ''
            if [[ "$(pidof ollama)" -gt 0 ]]; then
                    echo "ollama already running"
                  else
                    ${lib.getExe pkgs.ollama} serve
                  fi
          '';
          gptel-preset-collection = (
            epkgs.callPackage epkgs.trivialBuild rec {
              pname = "gptel-preset-collection";
              version = "current";
              src = inputs.gptel-preset-collection;

              propagatedUserEnvPkgs = with epkgs; [
                gptel
              ];

              buildInputs = propagatedUserEnvPkgs;
            }
          );
        };
    };

  flake.homeModules.gptel =
    {
      lib,
      config,
      pkgs,
      ...
    }:
    {
      imports = self.mkKeyedModules [
        "org"
        "popper"
      ];
      home.packages = [
        pkgs.ollama
        pkgs.cursor-cli
      ];
      programs.emacs.init = {
        ai.gptel = {
          enable = true;
          enableMcpIntegration = true;
          introspection.enable = true;
          agent.enable = true;
        };

        usePackage =
          let
            mkOllama = models: infix: {
              "gptel${infix}-model" = "'${lib.findFirst (x: true) "" models}";
              "gptel${infix}-backend" = ''
                (gptel-make-ollama "Ollama"
                	           :stream t
                	           :protocol "http"
                	           :host "localhost:11434"
                	           :models '(${lib.concatMapStrings (k: "${k} ") models}))
              '';
            };
          in
          {
            gptel = {
              command = [ "start-ollama" ];
              generalOne.global-leader."gs" = '''("start" . start-ollama)'';
              setopt = {
                gptel-max-tokens = 10000000;
                gptel-prompt-prefix-alist = [
                  ''`(markdown-mode . ,(concat "meatbag ›  "))''
                  ''`(org-mode . ,(concat  "meatbag ›  "))''
                  ''`(text-mode . ,(concat "meatbag ›  "))''
                ];
                gptel-response-prefix-alist = [
                  '''(markdown-mode . "HK-47  ")''
                  '''(org-mode . "HK-47  ")''
                  '''(text-mode . "HK-47  ")''
                ];
                gptel-use-tools = "'force";
              }
              // mkOllama [ "nanbeige/Nanbeige4.3-3B:q4_k_m" "llama3.2:3b" "qwen2.5:3b" ] "";
              generalOne.global-leader."gi" = "'gptel-inline";
              preface = ''
                (defun start-ollama ()
                  (interactive)
                  (start-process-shell-command
                   "startOllama" nil "${pkgs.startOllama}/bin/start-ollama"))
              '';
              config = ''
                (start-ollama)
                (require 'gptel-agent)
                (efs/evil-collection-remap
                 'evil-collection-gptel-setup
                 'normal
                 gptel-mode-map
                 "<return>"
                 'gptel-send
                 "RET"
                
                 'gptel-send)
                (efs/evil-collection-remap
                 'evil-collection-gptel-setup
                 'insert
                 gptel-mode-map
                 "<return>"
                 'newline
                 "RET"
                 'newline
                 "S-<return>"
                 nil
                 "S-RET"
                 nil)
                
                (gptel-make-preset
                 'translate
                 :system "Translate to english."
                 :model 'llama3.2:3b)
                
                (defun efs/translate (foreign-text)
                  "Translates FOREIGN-TEXT to English & outputs it in an org buffer called Translation."
                  (with-current-buffer (get-buffer-create "Translation")
                    (switch-to-buffer (current-buffer))
                    (org-mode)
                    (let ((gptel-model 'llama3.2:3b))
                      (gptel-request
                       (concat
                        foreign-text " Translate the following text to English.")))))
                
                (with-eval-after-load 'evil
                  (evil-ex-define-cmd
                   "translateb" (cmd! (efs/translate (buffer-string)))))
                
                (defun efs/semantic-search (term)
                  "Search for TERM in your notes."
                  (require 'org-semantic)
                  (apply 'concat
                         (mapcar
                          (lambda (entry)
                            (concat
                             (plist-get entry :heading)
                             "\n"
                             (plist-get entry :text)
                             "\n\n\n"))
                          (plist-get (org-semantic-search term) :hits))))
                
                (gptel-make-tool
                 :name "Denote"
                 :function 'efs/semantic-search
                 :description "Search the user's notes for a word or phrase. This tool will return parts of the notes that are a close match."
                 :args
                 '((:name
                    "term"
                    :type "string"
                    :description "The word or phrase to search for.")))
                
                
                (gptel-make-preset
                 'denote
                 :system
                 '(:append
                   "Search the user's notes to learn about the relevant topic, then respond.")
                 :tools '(:append ("Denote")))
                
                (gptel-make-tool
                 :name "List Keywords"
                 :description "List all keywords for the user's notes"
                 :function (lambda () denote-known-keywords))
                
                (gptel-make-tool
                 :name "Create Note"
                 :description "Create a new note in the user's note directory."
                 :function
                 (lambda (name keyword body)
                   (let ((filename (denote name (list keyword))))
                     (with-current-buffer (get-file-buffer filename)
                       (insert body))
                     (concat "Created new note in" filename)))
                 :args
                 '((:name "name" :type "string" :description "The name of the note")
                   (:name
                    "keyword"
                    :type "string"
                    :description "The keyword to assign to the note")
                   (:name "body" :type "string" :description "The body of the note")))
                
                (gptel-make-preset
                    'note-taker
                  :system
                  '(:append
                    "Create a new note for the user. Give it a sensible title based on its content, & a sensible keyord from the list of available keywords. Make sure to write it using org syntax.")
                  :tools '(:append ("Create Note" "List Keywords")))
              '';
            };

            gptel-agent.config = ''
              (add-to-list 'gptel-agent-dirs "~/.config/emacs/agents/")
              
              (gptel-make-preset
               'jarvis
               :description "A preset for executing shell commands."
               :model 'qwen2.5:3b
               :system
               '(:append
                 "You are a command runner. Your task is to execute shell commands to achieve the user's goal.
              Here are some tips:
              - When the user wants to regenerate their configs, run 'pkg rebuild'.
              - When the user wants to make a new VCs change, call 'jj new'. If the user says what the change is for, use 'jj new -m \"What the change is for\"'.
              - When the user wants to squash a VCs change, call 'jj squash'.
              - When the user wants to describe a VCs change, call 'jj describe'.")
               :tools '(:append ("Bash")))
              
              (gptel-make-preset
                  'efs-agent
                :description "An extended opencode agent with LSP support"
                :parents '(gptel-agent)
                :system
                '(:append
                  "# Codebase Memory
              - Prefer codebase memory's tools over the default glob/grep tools when trying to find something in a codebase.
              - You must call index_repository before using codebase memory's tools.
              
              # Version Control
              - JJ is used as a version control system.
              - Before doing any work, use the new tool to create a new change.
              - After completing your work, use the describe tool to describe your change.
              ")
                :pre (lambda () (gptel-mcp-connect '("codebase-memory" "jj") 'sync))
                :tools '(:append ("mcp-codebase-memory" "mcp-jj")))
            '';

            gptel-quick.setopt = mkOllama [ "qwen2.5:3b" ] "-quick";

            gptel-inline = {
              enable = true;
              after = [ "gptel" ];
              config = ''
                (defun gptel-inline--response-overlay-append-chunk (ov chunk)
                  "Append text CHUNK to the buffer-based response overlay OV.
                Inserts into the source buffer and triggers font-lock."
                  (let* ((src-buf (plist-get (overlay-get ov 'gptel-inline) :src)))
                    (when (buffer-live-p src-buf)
                      (with-current-buffer src-buf
                        (let ((inhibit-read-only t))
                          (goto-char (point-max))
                          (insert chunk)
                          (font-lock-ensure))))))
              '';
              generalTwoConfig.":nm" = {
                gptel-inline-map = {
                  "RET" = "'gptel-inline-send";
                  "H" = "'gptel-inline-help";
                  "C-a" = "'gptel-inline-append";
                  "C-b" = "'gptel-switch-buffer";
                  "C-SPC" = "'gptel-inline-cycle-reference";
                };
                gptel-inline--response-overlay-mode-map = {
                  "M-e" = "'gptel-inline--response-overlay-down";
                  "M-o" = "'gptel-inline--response-overlay-up";
                  "C-M-e" = "'gptel-inline--response-overlay-pagedown";
                  "C-M-o" = "'gptel-inline--response-overlay-pageup";
                  "C-d" = "'gptel-inline--response-overlay-dispatch";
                };
              };
            };

            mcp.config = ''
              ;; Borrowed from Karthinks
              (gptel-make-preset
                  'nixos
                :description "TOOLS: Add NixOS MCP"
                :pre (lambda () (gptel-mcp-connect '("nixos") 'sync))
                :system
                '(:append
                  "\n\nUse the provided NixOS tools to look for up-to-date information and\
               examine the state of my system")
                :tools '(:append ("mcp-nixos")))
            '';

            gptel-preset-collection = {
              enable = true;
              after = [ "gptel" ];
            };

            popper.setopt.popper-reference-buffers = [
              ''"^\\*gptel:.*\\*"''
              ''"^\\*gptel-inline\\*"''
              ''"^\\*Ollama\\*"''
              ''"^\\*copilot\\*"''
            ];
          };
      };
    };
}
