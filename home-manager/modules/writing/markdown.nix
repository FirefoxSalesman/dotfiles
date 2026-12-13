{ inputs, ... }:
{
  flake.homeModules.markdown = {
    imports = [ inputs.self.homeModules.lsp ];
    programs.emacs.init = {
      ide.languages.markdown.enable = true;
      # Yoinked from heks-emacs
      completions.tempel.templates.markdown-ts-mode = {
        gitcollapse = ''
          & "## " (p "Heading") n n "<details>" n n
          "<summary>" (p "Sub Heading")  "</summary>" n n
          (r "Insert Link or comments") n n "</details>"'';
        bolditalics = ''"***" p "***"'';
        srcblock = ''"```" p n p n "```"'';
        src = ''"'" p "'"'';
        unorderlist = ''& "- " (p "First") n> "- " (p "Second") n> "- " (p "Third")'';
        orderlist = ''& "1. " (p "First") n> "2. " (p "Second") n> "3. " (p "Third")'';
        insertlink = ''"[" p "](" p ")"'';
        hugotitle = ''& "+++" n "title = " (p "title") n "date = " (format-time-string "%Y-%m-%d") n "tags = [ " (p "tag1, tag2 ") "]" n "draft = false" n "+++"'';
        h1 = ''& "# " p " #"'';
        h2 = ''& "## " p " ##"'';
        h3 = ''& "### " p " ###"'';
        h4 = ''& "#### " p " ####"'';
        inserttable = "(call-interactively #'markdown-ts-table-insert-table)";
      };
      usePackage = {
        markdown-ts-mode = {
          hook = [
            {
              namesDeferred = [ "markdown-ts-mode" ];
              actions = [ "'efs/markdown-font-setup" ];
            }
          ];
          init = ''
            (defun efs/markdown-font-setup ()
              (variable-pitch-mode)
              (dolist (face
                       '((markdown-ts-heading-1 . 1.4)
                         (markdown-ts-heading-2 . 1.2)
                         (markdown-ts-heading-3 . 1.1)
                         (markdown-ts-heading-4 . 1.05)
                         (markdown-ts-heading-5 . 1.05)
                         (markdown-ts-heading-6 . 1.05)))
                (set-face-attribute (car face) nil
                                    :font "SF Pro"
                                    :weight 'regular
                                    :height (cdr face))))
          '';
        };

        markdown-ts-appear = {
          enable = true;
          defer = true;
          setopt.markdown-ts-appear-table-style = "'unicode";
          hook = [
            {
              names = [ "markdown-ts-mode" ];
              actions = [ "'markdown-ts-appear-mode" ];
            }
          ];
        };
      };
    };
  };
}
