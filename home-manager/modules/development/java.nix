{
  flake.homeModules.java = { lib, ... }: {
    programs.emacs.init = {
      completions.tempel.templates.java-ts-mode = {
	forge = ''"//? forge"'';
	neoforge = ''"//? neoforge"'';
	forgeblock = ''"//? forge {" n p n "//? }"'';
	neoforgeblock = ''"//? neoforge {" n "/*" p n "*///? }"'';
      };

      ide.languages = {
        kotlin.enable = true;
        java.enable = true;
        gradle.enable = true;
      };

      usePackage = {
        kotlin-ts-mode = {
          extraPackages = lib.mkForce [ ];
          eglot = lib.mkForce ''("intellij-server" "--stdio")'';
          config = ''
            (defun heks/eglot-uri-to-path-kotlin (orig-fn uri &rest args)
              (if (and (stringp uri) (string-prefix-p "jar:///" uri))
                  (apply orig-fn
                         (replace-regexp-in-string "^jar:///" "jar:file:///" uri)
                         args)
                (apply orig-fn uri args)))
            
            (defun heks/eglot-path-to-uri-kotlin (orig-fn path &rest args)
              (if (and (stringp path) (string-prefix-p "jar:file:///" path))
                  (replace-regexp-in-string "^jar:file:///" "jar:///" path)
                (apply orig-fn path args)))
            
            (if (fboundp 'eglot-uri-to-path)
                (progn
                  (advice-add
                   'eglot-uri-to-path
                   :around #'heks/eglot-uri-to-path-kotlin)
                  (advice-add
                   'eglot-path-to-uri
                   :around #'heks/eglot-path-to-uri-kotlin))
              (progn
                (advice-add
                 'eglot--uri-to-path
                 :around #'heks/eglot-uri-to-path-kotlin)
                (advice-add
                 'eglot--path-to-uri
                 :around #'heks/eglot-path-to-uri-kotlin)))
            
            
            (defun my-jsonrpc-request-kotlin-fix
                (orig-fn connection method params &rest args)
              "Fix kotlin-lsp empty newText bug by removing textEdit to trigger Eglot fallback."
              (let ((result (apply orig-fn connection method params args)))
                (when (and (eq method :textDocument/completion)
                           (derived-mode-p 'kotlin-mode 'kotlin-ts-mode)
                           result)
                  (let ((items
                         (if (vectorp result)
                             result
                           (plist-get result :items))))
                    (seq-do
                     (lambda (item)
                       (let ((text-edit (plist-get item :textEdit)))
                         ;; If the server sent an empty newText, strip textEdit completely
                         ;; so Eglot falls back to replacing the actual prefix.
                         (when (and text-edit
                                    (equal (plist-get text-edit :newText) ""))
                           (plist-put item :textEdit nil))))
                     items)))
                result))
            
            (defun my-jsonrpc-async-request-kotlin-fix
                (orig-fn connection method params &rest args)
              "Fix kotlin-lsp empty newText bug in asynchronous Eglot requests."
              (if (and (eq method :textDocument/completion)
                       (derived-mode-p 'kotlin-mode 'kotlin-ts-mode))
                  (let* ((orig-success (plist-get args :success-fn))
                         (new-success
                          (lambda (result)
                            (let ((items
                                   (if (vectorp result)
                                       result
                                     (plist-get result :items))))
                              (seq-do
                               (lambda (item)
                                 (let ((text-edit (plist-get item :textEdit)))
                                   (when (and text-edit
                                              (equal
                                               (plist-get text-edit :newText) ""))
                                     (plist-put item :textEdit nil))))
                               items))
                            (funcall orig-success result)))
                         (new-args
                          (plist-put
                           (copy-sequence args)
                           :success-fn new-success)))
                    (apply orig-fn connection method params new-args))
                (apply orig-fn connection method params args)))
            
            (advice-add 'jsonrpc-request :around #'my-jsonrpc-request-kotlin-fix)
            (advice-add
             'jsonrpc-async-request
             :around #'my-jsonrpc-async-request-kotlin-fix)
          '';
        };
        java-ts-mode = {
          preface = ''
            ;; Borrowed from here: https://gitlab.com/skybert/my-little-friends/-/blob/master/emacs/.emacs
            (defun tkj/java-decompile-class ()
              "Run the FernFlower decompiler on the current .class file using
             fernflower, and opens the decompiled Java file."
              (interactive)
              (let* ((current-file (buffer-file-name))
                     (output-dir
                      (concat (file-name-directory current-file) "decompiled/"))
                     (decompiled-file
                      (concat output-dir (file-name-base current-file) ".java"))
                     (command
                      (format "fernflower %s %s"
                              (shell-quote-argument current-file)
                              (shell-quote-argument output-dir))))
                (if (and current-file
                         (string-equal
                          (file-name-extension current-file) "class"))
                    (progn
                      (unless (file-directory-p output-dir)
                        (make-directory output-dir t))
                      (message "Running FernFlower decompiler...")
                      (shell-command command)
                      (if (file-exists-p decompiled-file)
                          (find-file decompiled-file)
                        (message "Error: Decompiled file not found at %s"
                                 decompiled-file)))
                  (message
                   "Error: This command can only be run on .class files"))))
            
            (defun efs/find-mixin-class ()
              "Find the the starting location of the current buffer's mixin class name."
              (if-let* ((class-declaration
                         (or (treesit-search-subtree
                              (treesit-buffer-root-node) "class_declaration")
                             (treesit-search-subtree
                              (treesit-buffer-root-node)
                              "interface_declaration")))
                        (modifiers
                         (treesit-search-subtree class-declaration "modifiers"))
                        (annotation
                         (treesit-search-subtree modifiers "annotation"))
                        (identifier
                         (treesit-search-subtree modifiers "identifier"))
                        (is-mixin
                         (equal (treesit-node-text identifier t) "Mixin"))
                        (annotation-argument-list
                         (treesit-search-subtree
                          annotation "annotation_argument_list"))
                        (class-literal
                         (treesit-search-subtree
                          annotation-argument-list "class_literal"))
                        (type-identifier
                         (treesit-search-subtree
                          class-literal "type_identifier")))
                  (treesit-node-start type-identifier)))
            
            (defun efs/get-mixin-buffer ()
              "Return a buffer for the class you're mixing into."
              (let ((class-location (efs/find-mixin-class))
                    (point (point)))
                (when class-location
                  (goto-char class-location)
                  (let ((location-marker
                         (xref-location-marker
                          (xref-item-location
                           (car
                            (eglot--lsp-xrefs-for-method
                             :textDocument/typeDefinition))))))
                    (goto-char point)
                    (marker-buffer location-marker)))))
            
            (defun efs/get-mixin-methods ()
              "Return a list of the names of the methods in the class you're mixing into."
              (when-let* ((buffer (efs/get-mixin-buffer))
                          (methods
                           (with-current-buffer buffer
                             (if-let* ((class-declaration
                                        (treesit-search-subtree
                                         (treesit-buffer-root-node)
                                         "class_declaration"))
                                       (class-body
                                        (treesit-search-subtree
                                         (treesit-buffer-root-node) "class_body"))
                                       (methods
                                        (seq-filter
                                         (lambda (node)
                                           (equal
                                            (treesit-node-type node)
                                            "method_declaration"))
                                         (treesit-node-children class-body))))
                                 (mapcar
                                  (lambda (node)
                                    (treesit-node-text
                                     (treesit-search-subtree node "identifier")
                                     t))
                                  methods)))))
                (kill-buffer buffer)
                methods))
            
            (defun efs/mixin-at-identifier (kind input-node)
              "Return true if the identifier of INPUT-NODE or its parent is KIND."
              (let* ((parent (treesit-node-parent input-node))
                     (grandparent (treesit-node-parent parent)))
                (and (equal (treesit-node-type grandparent) "element_value_pair")
                     (or (equal
                          kind
                          (treesit-node-text
                           (treesit-search-subtree grandparent "identifier") t))
                         (equal
                          kind
                          (treesit-node-text
                           (treesit-search-subtree parent "identifier") t))))))
            
            (defun efs/assemble-mixin-completions (completions bounds)
              "Assemble COMPLETIONS for the current mixin."
              (list (car bounds) (cdr bounds) completions :exclusive 'no))
            
            ;https://emacs.stackexchange.com/questions/15276/how-do-i-write-a-simple-completion-at-point-functions-function
            (defun efs/mixin-completion-at-point ()
              "A capf the contains the names of methods you might mix into."
              (when-let* ((bounds (bounds-of-thing-at-point 'word))
                          (node-at-point
                           (treesit-node-at
                            (marker-last-position (point-marker)))))
                (if (efs/mixin-at-identifier "method" node-at-point)
                    (efs/assemble-mixin-completions
                     (efs/get-mixin-methods) bounds)
                  (when (efs/mixin-at-identifier "value" node-at-point)
                    (efs/assemble-mixin-completions
                     '("HEAD"
                       "TAIL"
                       "RETURN"
                       "INVOKE"
                       "INVOKE_ASSIGN")
                     bounds)))))
            
            (defun efs/register-mixin-to-json (mixin-name)
              "Add MIXIN-NAME to mixins.modid.json."
              (let* ((resource-dir
                      (nix-emacs-project-file (concat "src/main/resources/")))
                     (for-client
                      (if (equal
                           (completing-read "Client only? " '("yes" "no")) "yes")
                          "client"
                        "mixins"))
                     (mixins-file
                      (concat
                       resource-dir
                       (car
                        (seq-filter
                         (lambda (x) (string-match "mixins\.*.json" x))
                         (directory-files resource-dir)))))
                     (hash
                      (json-parse-string
                       (with-temp-buffer
                         (insert-file-contents mixins-file)
                         (buffer-string)))))
                (puthash
                 for-client
                 (append (gethash for-client hash) (list mixin-name))
                 hash)
                (with-temp-buffer
                  (insert (json-encode hash))
                  (write-file mixins-file))))
            
            (defun efs/gen-mixin ()
              "Create a mixin for a Minecraft mod."
              (interactive)
              (let ((java-root
                     (string-replace
                      "." "/"
                      (with-temp-buffer
                        (insert-file-contents
                         (nix-emacs-project-file "gradle.properties"))
                        (let ((group-id
                               (substring (buffer-string)
                                          (string-match
                                           "mod_group_id" (buffer-string)))))
                          (substring group-id 13 (string-match "\n" group-id))))))
                    (mixin-name (read-string "Mixin name: ")))
                (efs/register-mixin-to-json mixin-name)
                (find-file
                 (nix-emacs-project-file
                  (concat
                   "src/main/java/" java-root "/mixin/" mixin-name ".java")))))
            
            (defun efs/register-mixin ()
              "Register the current file to mixins.modid.json."
              (interactive)
              (let ((name (buffer-name)))
                (efs/register-mixin-to-json
                 (substring name 0 (- (length name) 5)))))
            
            (defun eglot-jdtls-init-opts (server)
              "Return JDT LS initialization options for SERVER.
            Declares the project root and its submodules as workspace folders so
            that jdtls indexes the whole workspace and can answer
            `workspace/symbol' queries."
              (let* ((project (or (ignore-errors (eglot--project server))
                                  (project-current)))
                     (root (file-name-as-directory
                            (if project (project-root project) default-directory)))
                     (dirs (cl-delete-duplicates
                            (cons root
                                  (mapcar #'file-name-directory
                                          (append
                                           (file-expand-wildcards (concat root "*/pom.xml"))
                                           (file-expand-wildcards (concat root "*/build.gradle"))
                                           (file-expand-wildcards (concat root "*/build.gradle.kts"))
                                           (file-expand-wildcards (concat root "*/.project")))))
                            :test #'string=)))
                (list :extendedClientCapabilities '(:classFileContentsSupport t)
                      :workspaceFolders (vconcat (mapcar #'eglot-path-to-uri dirs)))))
          '';
	  generalTwoConfig.":n".java-ts-mode-map = {
            "S" = ''`,(cmd! (nix-emacs/starred-evil-open 'evil-open-below "block_comment"))'';
            "R" = ''`,(cmd! (nix-emacs/starred-evil-open 'evil-open-above "block_comment"))'';
            "o" = "'evil-previous-visual-line";
            "O" = "'evil-scroll-up";
          };
	  eglot = lib.mkForce ''("jdtls" :initializationOptions eglot-jdtls-init-opts)'';
	  config = ''
            (defun eglot-java--make-path (root-dir &rest path-elements)
              "Compose a path from a base folder ROOT-DIR and a set of items PATH-ELEMENTS."
              (let ((new-path          (expand-file-name root-dir))
                    (new-path-elements path-elements))
                (dolist (p new-path-elements)
                  (setq new-path (concat (file-name-as-directory new-path) p)))
                new-path))
            
            (defun eglot-java--server ()
              "Return the Eglot server responsible for the current project.
            Unlike `eglot-current-server' this also finds the server from
            buffers Eglot does not manage, such as the minibuffer in which
            `consult-eglot-symbols' previews `jdt://' locations."
              (or (eglot-current-server)
                  (when-let* ((project (project-current))
                              (servers (gethash project eglot--servers-by-project)))
                    (car servers))))
            
            (defun eglot-java--jdt-uri-handler (_operation &rest args)
              "Support Eclipse jdtls `jdt://' uri scheme."
              (let* ((uri (car args))
                     (server (eglot-java--server))
                     (root (or (and server
                                    (ignore-errors
                                      (project-root (eglot--project server))))
                               (when-let* ((project (project-current)))
                                 (project-root project))
                               default-directory))
                     (cache-dir (expand-file-name ".eglot-java" root))
                     (source-file
                      (expand-file-name
                       (eglot-java--make-path
                        cache-dir
                        (save-match-data
                          (when (string-match "jdt://contents/\\(.*?\\)/\\(.*\\)\\.\\(java\\|class\\)\\?" uri)
                            (format "%s.java" (replace-regexp-in-string "/" "." (match-string 2 uri) t t))))))))
                (unless (file-readable-p source-file)
                  (unless server
                    (user-error "No Eglot server available to fetch %s" uri))
                  (let ((content (jsonrpc-request server :java/classFileContents (list :uri uri)))
                        (metadata-file (format "%s.%s.metadata"
                                               (file-name-directory source-file)
                                               (file-name-base source-file))))
                    (unless (file-directory-p cache-dir) (make-directory cache-dir t))
                    (with-temp-file source-file (insert content))
                    (with-temp-file metadata-file (insert uri))))
                source-file))
            
            (add-to-list 'file-name-handler-alist '("\\`jdt://" . eglot-java--jdt-uri-handler))
          '';
        } ;

        jarchive = {
          enable = true;
          after = [
            "java-ts-mode"
            "kotlin-ts-mode"
          ];
          config = "(jarchive-mode)";
        };
      };
    };
  };
}
