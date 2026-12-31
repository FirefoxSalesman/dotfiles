{ self, ... }:
{
  flake.homeModules = {
    gaming = { pkgs, ... }: {
      hosts.buflerGroups.Games = [
        ''(dir "~/game")''
        ''(name-match "retroarch" (rx bos "retroarch"))''
        ''(name-match "PPSSPPSDL" (rx bos "PPSSPPSDL"))''
        ''(name-match "net.lutris.Lutris" (rx bos "net.lutris.Lutris"))''
      ];
      home.packages = with pkgs; [
        # steam
        # gamemode
      ];

      programs.lutris = {
        enable = true;
        runners = {
          # libretro.package = pkgs.retroarch;
          ppsspp.package = pkgs.ppsspp;
        };
      };
    };

    minecraft = { pkgs, ... }: {
      imports = self.mkKeyedModules [
        "javascript"
        "dataLangs"
        "java"
        "bufler"
      ];
      home = {
        packages = [ pkgs.blockbench ];
        file.".alsoftrc".text = ''
          [general]
          drivers=pulse
          hrtf=true
        '';
      };
      hosts = {
        buflerGroups.Minecraft = [
          ''(dir "~/.local/PrismLauncher/")''
          ''(name-match "Minecraft" (rx bos "Minecraft"))''
          ''(name-match "PrismLauncher" (rx bos "PrismLauncher"))''
        ];
        eglot-capfs = [ "#'efs/mixin-completion-at-point" ];
      };
      programs = {
        emacs.init = {
          completions.tempel.templates.java-ts-mode = {
            forge = ''"//? forge"'';
            neoforge = ''"//? neoforge"'';
            forgeblock = ''"//? forge {" n p n "//? }"'';
            neoforgeblock = ''"//? neoforge {" n "/*" p n "*///? }"'';
          };
          ide.languages.zenscript.enable = true;
          usePackage.java-ts-mode.preface = ''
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
          '';
        };
        prismlauncher.enable = true;
      };
    };
  };
}
