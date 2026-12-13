{ inputs, ... }:
{
  flake.homeModules.citations =
    { config, pkgs, ... }:

    {
      imports = with inputs.self.homeModules; [ denote ];
      programs.emacs.init = {
        writing.citar = true;
        completions.tempel.templates.org-mode.ci =
          ''"* Works Cited" n "#+cite_export: csl ~/.config/csl/ieee.csl" n "#+print_bibliography:" q'';
        usePackage = {
          biblio = {
            enable = true;
            generalOne.global-leader = {
              "ob" = '''(:ignore t :which-key "biblio")'';
              "obl" = "'biblio-lookup";
              "obi" = "'biblio-doi-insert-bibtex";
            };
          };
          citar.setopt.citar-bibliography = [ ''"~/doc/uni.bib"'' ];
        };
      };
    };
}
