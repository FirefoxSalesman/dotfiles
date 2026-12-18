{ inputs, ... }:
{
  flake.homeModules.projectManagement =
    { pkgs, lib, ... }:
    {
      imports = with inputs.self.homeModules; [
        ghostel
        vertico
      ];
      programs = {
        emacs.init = {
          ide.project = true;
          usePackage = {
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
          };
        };
      };
    };
}
