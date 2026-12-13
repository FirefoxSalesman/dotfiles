{ inputs, ... }:

{
  flake.homeModules.jira = {
    imports = [ inputs.self.homeModules.org ];
    programs.emacs.init.usePackage.org-jira = {
      enable = true;
      setopt = {
        jiralib-url = ''"https://tetramem.atlassian.net"'';
        org-jira-working-dir = ''"~/doc/jira"'';
      };
    };
  };
}
