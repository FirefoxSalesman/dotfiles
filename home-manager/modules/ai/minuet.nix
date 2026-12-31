{
  flake.homeModules.minuet = {
    home.sessionVariables.GEMINI_API_KEY = "TERM";

    programs.emacs.init = {
      ai.minuet.enable = true;
      usePackage.minuet = {
        setopt = {
          minuet-provider = "'openai-fim-compatible";
          minuet-auto-suggestion-throttle-delay = 0.1;
          minuet-auto-suggestion-debounce-delay = 0.1;
        };
        hook =
          let
            mkModePrompt = mode: engineKind: responseKind: {
              namesDeferred = [ mode ];
              actions = [
                "'minuet-auto-suggestion-mode"
                ''(efs/minuet-prompt-builder "You are an AI ${engineKind} completion engine. ${responseKind}\n")''
              ];
            };
          in
          [
            {
              namesDeferred = [ "doom-escape" ];
              actions = [ "'minuet-dismiss-suggestion" ];
            }
            (mkModePrompt "eshell-mode" "command line"
              "Provide contextually appropriate completions: shell commands when the user is writing shell commands & emacs lisp when the user is writing emacs lisp."
            )
            (mkModePrompt "agent-shell-mode" "ai agent"
              "Provide contextually appropriate completions to the user's prompt."
            )
            (mkModePrompt "text-mode" "document" "Provide completions for the user's prose.")
          ];
        preface = ''
          (defmacro efs/minuet-prompt-builder (text)
            "Constructs a minuet prompt that can be used in a hook. TEXT is the prompt's prefix."
            `(local!
              minuet-default-prompt
              (concat
               ,text
               "
          Input markers:
          - `<contextAfterCursor>`: Context after cursor
          - `<cursorPosition>`: Current cursor location
          - `<contextBeforeCursor>`: Context before cursor
          
          Note that the user input will be provided in **reverse** order: first the
          context after cursor, followed by the context before cursor.
          ")))
        '';
        config = ''
          (plist-put
           minuet-openai-fim-compatible-options
           :end-point "http://localhost:11434/v1/completions")
          (plist-put minuet-openai-fim-compatible-options :name "Ollama")
          (plist-put minuet-openai-fim-compatible-options :api-key "TERM")
          (plist-put
           minuet-openai-fim-compatible-options
           :model "qwen2.5-coder:1.5b-base")
          (minuet-set-optional-options
           minuet-openai-fim-compatible-options
           :max_tokens 56)
          (general-advice-add
           'cdlatex-tab
           :before
           (lambda ()
             (when minuet-active-mode
               (minuet-accept-suggestion))))
        '';
      };
    };
  };
}
