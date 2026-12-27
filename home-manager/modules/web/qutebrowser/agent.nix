{ self, ... }:
{
  flake.homeModules.webAgent = {
    imports = self.mkKeyedModules [
      "gptel"
      "popper"
      "qutebrowser"
    ];
    hosts.buflerGroups.Browsers = [
      ''(name-match "qutebrowser-llm-response" (rx bos "qutebrowser-llm-response"))''
    ];
    programs.emacs.init.usePackage = {
      gptel.config = ''
        (gptel-make-tool
         :name "qutebrowser-open"
         :category "qutebrowser"
         :function 'qutebrowser-open-url
         :description "Open a new tab in qutebrowser."
         :args
         '((:name
            "url"
            :type "string"
            :description "The url to open or term to search for.")))
        
        (gptel-make-tool
         :name "qutebrowser-list"
         :category "qutebrowser"
         :function
         (lambda ()
           (mapcar
            (lambda (browser)
              (qutebrowser-exwm-buffer-url browser))
            (qutebrowser-exwm-buffer-list)))
         :description "List all open qutebrowser urls."
         :args '())
        
        (gptel-make-tool
         :name "qutebrowser-read"
         :category "qutebrowser"
         :function
         (lambda ()
           (with-temp-buffer
             (insert-file-contents
              (let ((file (make-temp-file "")))
                (qutebrowser-cmd-debug-dump-page file :plain)
                (sleep-for .1)
                file))
             (buffer-string)))
         :description "Read the most recently opened tab's HTML."
         :args '())
        
        (gptel-make-tool
         :name "qutebrowser-surface"
         :category "qutebrowser"
         :function
         (lambda (url)
           (switch-to-buffer (qutebrowser-exwm-find-buffer url))
           "Switched to tab successfully!")
         :description "Show a qutebrowser tab to the user."
         :confirm t
         :args
         '((:name
            "url"
            :type "string"
            :description "The url of the page to show the user")))
        
        (gptel-make-tool
         :name "qutebrowser-close-tab"
         :category "qutebrowser"
         :function
         (lambda (url)
           (kill-buffer (qutebrowser-exwm-find-buffer url))
           "Closed tab successfully!")
         :description "Close a qutebrowser tab."
         :confirm t
         :args
         '((:name
            "url"
            :type "string"
            :description "The url of the page to close.")))
        
        (gptel-make-preset
         'web-agent
         :description "An agent for qutebrowser"
         :system
         "You are an AI assistant that helps users accomplish their goals. Keep responses concise to the point of being terse
        - Avoid flattery, superlatives, or unnecessary flourishes
        - Prioritize accuracy over agreement
        - Challenge the user constructively when you can think of a better approach
        
        You have control over the user's web browser (qutebrowser) & should utilize it to assist the user.
        
        # Finding Information
        The simplest way to find information is to use the WebSearch tool. It will give you a handful of search results without much hassle. When answering the user's query you should include the links from your websearches in your response, as well as a summary of what you saw in the web search.
        If you need to know more about any of the sites you find, WebFetch will get their contents.
        When reading links, you should prefer WebFetch.
        
        Should you find yourself in a scenario where you need access to javascript in order to read a website, you will need to use qutebrowser.
        1. Use qutebrowser-open to open the link.
        2. Use qutebrowser-read to get its contents.
        
        # Displaying Information
        If you are ever asked to find a site, you should use qutebrowser-open on that site's link.
        
        # Finding Qutebrowser Tabs
        When the user asks you to find or surface a qutebrowser tab:
        1. Use qutebrowser-list to list every tab the user has open.
        2. Select the tab whose url best matches the user's request.
        3. Run qutebrowser-surface on that tab.
        You MUST run qutebrowser-surface on the most likely tab you find
        
        # Closing Qutebrowser Tabs
        When the user asks you to close a qutebrowser tab:
        1. Use qutebrowser-list to list every tab the user has open.
        2. Select the tab whose url best matches the user's request.
        3. Run qutebrowser-close-tab on that tab.
        You MUST run qutebrowser-close-tab on the most likely tab you find
        
        # Rules:
        - Do your best to answer the user's queries.
        - If a tool call fails, don't stop. Try again."
         :tools '("qutebrowser" "WebSearch" "WebFetch"))
        
        (defun efs/qutebrowser-chat ()
          "Create & return a buffer for chatting with qutebrowser"
          (interactive)
          (with-current-buffer (get-buffer-create
                                "*qutebrowser-llm-response*")
            (cd "~/")
            (org-mode)
            (gptel-mode)
            (gptel--apply-preset
             'web-agent
             (lambda (sym val) (set (make-local-variable sym) val)))
            (switch-to-buffer (current-buffer))
            (current-buffer)))
      '';
      popper.setopt.popper-reference-buffers = [ ''"^\\*qutebrowser-llm-response\\*"'' ];
    };
  };
}
