# AGENTS.md

This is `holschcc`'s personal `~/.config`, versioned as a Jujutsu (`jj`) repository. The important part is a standalone **Home Manager** flake for an **Arch Linux** machine (this is not a NixOS config). Most of the configuration is Emacs, expressed through the [NixEmacs](https://github.com/firefoxsalesman/NixEmacs) module DSL.

## Golden rules

- **Edit `home-manager/nix.org`, not the generated `.nix` files.** `home-manager/flake.nix` and nearly every file under `home-manager/modules/` are tangled from `nix.org`. Editing them directly is a temporary change that the next tangle overwrites.
- Run Nix commands from `home-manager/`, not the repository root. The flake lives at `home-manager/flake.nix`.
- Never edit symlinks pointing into `/nix/store`, or generated files under `~/.config/opencode/` and similar. Change their source in `nix.org` and rebuild.
- Use `emacsclient`, never `emacs` or `emacs --batch`, for all Emacs operations (evaluation, byte-compilation, tests, opening files). The global `emacsclient` skill has examples.
- This is a `jj` repository: start work with `jj new`, and finish with `jj describe -m "..."`. Do not discard user changes in the working copy.

## Source of truth and tangling

`home-manager/nix.org` has `#+auto_tangle: t` and uses `:tangle` on its source blocks. It generates:

- `home-manager/flake.nix`
- `home-manager/modules/**/*.nix`

After editing `nix.org`, tangle explicitly:

```sh
emacsclient --eval '(org-babel-tangle-file "~/.config/home-manager/nix.org")'
```

If auto-tangle is active in the user's Emacs, saving the file also tangles it. The command above is the reliable fallback.

Notes:

- Many blocks use `:noweb yes`. Preserve `#+NAME:` blocks and `<<...>>` references when editing.
- `flake.lock` is updated by `pkg update` / `nix flake update`, not by hand.
- `home-manager/eshell-ghostel.org` is a research/transcript document, not a tangled config file.
- `home-manager/modules/ghostel-eshell-mode.el` is an experiment and is not wired into the active config.
- `home-manager/modules/window-manager/easysession.nix` is not tangled from `nix.org` and is not imported by `main`; treat it as unused until confirmed otherwise.
- Runtime state and logs (`~/.config/*/`, `.agent-shell/`, `home-manager/.agent-shell/`, symlinks into the Nix store, etc.) are not sources. Do not "fix" them by editing them.

## Repository layout

|Path                                           |Purpose                                                                                                             |
|-----------------------------------------------|--------------------------------------------------------------------------------------------------------------------|
|`home-manager/nix.org`                         |Source of truth for the Home Manager flake and all modules.                                                         |
|`home-manager/flake.nix`                       |Generated flake entry point. Do not edit.                                                                           |
|`home-manager/modules/`                        |Generated Nix modules, auto-imported by `import-tree`.                                                              |
|`home-manager/modules/home.nix`                |Defines `flake.homeModules.main` and the `holschcc@emacs`, `holschcc@work`, `holschcc@monitors` home configurations.|
|`home-manager/modules/hosts.nix`               |Host composition: `emacs-host`, `work-host`, `monitors-host`, `personalMachine`, `singleMonitorMachine`.            |
|`home-manager/modules/packages/overlay.nix`    |Overlay wiring flake-packaged Emacs packages into `emacsPackagesFor`.                                               |
|`home-manager/modules/packages/scripts/pkg.nix`|The `pkg` helper (`pkg rebuild`, `pkg update`, `pkg add`, ...).                                                     |
|`home-manager/modules/ai/agents.nix`           |OpenCode, agent-shell, agent skills, and global agent instructions.                                                 |
|`home-manager/secrets/secrets.yaml`            |SOPS-encrypted secrets. `.sops.yaml` lists the age recipient.                                                       |
|`README.org`                                   |Human-facing README; not part of the build.                                                                         |

Every `.nix` file under `home-manager/modules/` is automatically imported by `import-tree`. There is no central import list for files. Each file contributes flake attributes such as `flake.homeModules.<name>`, `perSystem.packages`, or `overlays`.

## How modules compose

There are two common patterns:

```nix
# Define a whole module
{
  flake.homeModules.foo = { pkgs, ... }: {
    home.packages = [ pkgs.foo ];
  };
}
```

```nix
# Extend an existing module by attribute path
{
  flake.homeModules.emacs.programs.emacs.init.usePackage.foo.enable = true;
}
```

The second form relies on the Nix module system merging definitions. It is the normal way to add Emacs configuration: many files under `modules/emacs/`, `modules/development/`, `modules/writing/`, etc. all contribute to `flake.homeModules.emacs`.

If you create a **new top-level** `flake.homeModules.<name>`, add it to `flake.homeModules.main.imports` (or a host module's imports) in the "Home Manager" section of `nix.org`. If you only extend an existing module, no import change is needed.

## Common workflows

### Change configuration

1. Edit the relevant source block in `home-manager/nix.org`.
2. Tangle (command above).
3. Smoke-test evaluation from `home-manager/` (equivalent to nix eval, but has nicer output):
   ```sh
   pkg eval --no-write-lock-file .#homeConfigurations --apply builtins.attrNames
   ```
4. Optionally build without switching:
   ```sh
   nix build --no-link '.#homeConfigurations."holschcc@emacs".activationPackage'
   ```
   This can be slow: some packages (notably `kmonad`) use import-from-derivation.
5. Apply: `pkg rebuild`. This runs `nh home switch -c holschcc@$(hostname)`, so the machine's hostname must match `emacs`, `work`, or `monitors`. `pkg update` also updates `flake.lock` and runs `yay -Syu`.

### Add a package

- **Arch/system package:** use `pkg add <name>` (wraps `yay`), not a NixOS option.
- **Home Manager package:** add `home.packages = with pkgs; [ ... ];` in a thematic module, or in `modules/extra-packages.nix`.
- **MELPA/ELPA Emacs package:** add `programs.emacs.init.usePackage.<pkg>.enable = true;` in a relevant module. NixEmacs installs it automatically.
- **Emacs package from a flake input:** add the input in the "Flake" section of `nix.org`, add a `perSystem.packages.<pkg>` derivation in a module, and wire it into `modules/packages/overlay.nix`. Then enable it through `usePackage`.

### Add or change Emacs configuration

Prefer adding to an existing thematic module:

- `modules/emacs/` — core editor, evil, completion, UI, hydra, help.
- `modules/development/` — languages, eglot, Java, Python, Nix, project management.
- `modules/writing/` — org, LaTeX, markdown.
- `modules/web/` — qutebrowser, elfeed, eww, webjump.
- `modules/window-manager/` — EXWM, bufler, popper, tab bar.
- `modules/ai/` — gptel, copilot, MCP, agent-shell.

## Emacs/NixEmacs conventions

All Emacs config is under `programs.emacs.init` (from the `emacs-init` flake input). The generated `init.el` is in the Nix store; do not edit it.

Common `usePackage` options used in this repo:

- `enable` — required for the package to be configured.
- `init`, `preface`, `config`, `extraConfig` — raw Elisp strings.
- `setopt`, `custom` — variable settings.
- `hook` — hook actions.
- `after`, `commands`, `autoload`, `defer`, `deferIncrementally` — loading control.
- `bind`, `bindLocal`, `bindKeyMap`, `chords` — key bindings.
- `general`, `generalOne`, `generalTwo`, and the `*Config` variants — `general.el` bindings.
- `eglot`, `lsp`, `symex`, `mode`, `magic`, `diminish`, `functions`, `defines`.
- `extraPackages` — additional Nix packages for the package.

Important details:

- NixEmacs sorts packages alphabetically. Use `after` for load-order dependencies.
- `setopt` and `custom` values are **raw Elisp**, not ordinary Nix strings:
  - symbol: `"'relative"`
  - string: `''"some string"''`
  - boolean: `true` / `false` (emitted as `t` / `nil`)
  - list: a Nix list (emitted as `(list ...)`)
  - arbitrary form: a string containing Elisp
- `hook` entries look like:
  ```nix
  hook = [
    {
      names = [ "some-mode" ];          # emits some-mode-hook, autoloads
      actions = [ "'some-function" "(lambda () ...)" ];
    }
  ];
  ```
  `namesDeferred` does not autoload; `fullNames` uses the exact hook name.
- In `general`/`generalOne`/`generalTwo`, keys are quoted for you, but values are raw Elisp. Quote function symbols yourself: `"'consult-line"`.
- The global prelude in `modules/emacs.nix` defines helpers such as `cmd!`, `local!`, `gsetq`, and `efs/evil-collection-remap`. Reuse them rather than duplicating boilerplate.
- Use Stylix values instead of hardcoded colors: `config.lib.stylix.colors.base00`, `config.stylix.fonts.*`.
- `usePackage` installs Emacs packages automatically. Do not also add them to `home.packages` unless they are external binaries or need `extraPackages`.

## Hosts

`main` is common to all machines. Host-specific behavior lives in `modules/hosts.nix`:

- `emacs-host` — personal laptop, NVIDIA (`targets.genericLinux.gpu.nvidia`), imports `personalMachine` + `singleMonitorMachine`.
- `work-host` — work machine, imports `singleMonitorMachine` + `workAI`; adds Rust, Cargo, uv, CMake, Firefox, and work-specific Python/ghostel setup.
- `monitors-host` — desktop with `DP-4` and `DVI-I-1`, imports `personalMachine`.
- `personalMachine` — imports gaming, ledger, webdev, personalAI, personalChat.
- `singleMonitorMachine` — common single-monitor xrandr/EXWM settings.

Use the `hosts.*` options (`xrandr-command`, `exwm-monitors`, `wantBattery`) for machine-specific display/battery behavior.

## Secrets

Secrets are SOPS-encrypted in `home-manager/secrets/secrets.yaml`; the age key is expected at `~/.config/sops/age/keys.txt`. Use the `self.mkEnvVar pkgs config "secret_name" "ENV_VAR"` helper (see `modules/ai/keys.nix`) rather than hardcoding secrets. Do not decrypt, print, or commit plaintext secrets unless explicitly asked.

## Agent/OpenCode configuration

`modules/ai/agents.nix` manages OpenCode, `agent-shell`, the global agent skills, and the global OpenCode context. `~/.config/opencode/AGENTS.md` and `~/.config/opencode/opencode.json` are generated symlinks; do not edit them directly. To change global agent behavior, edit `modules/ai/agents.nix` and rebuild.

Repository-specific guidance belongs in this `AGENTS.md`. The `nixos` MCP server (configured in `modules/ai/mcp.nix`) is available for nixpkgs/NixOS option and package lookups; prefer it over guessing package names or option paths. The `emacs` MCP server (from `rhblind/emacs-mcp-server`) exposes the running Emacs over `~/.cache/emacs/emacs-mcp-server.sock`; it starts with Emacs and is registered through `programs.mcp.servers.emacs` for OpenCode and other MCP clients.

## Known traps

- `nix flake check` currently fails while checking the custom `pkgs-stable` output. Do not use it as the success gate; use `nix flake show`, `nix eval`, or a targeted `nix build`.
- `nix flake show` may warn that `system` is deprecated or omit packages that use import-from-derivation (`kmonad`). These warnings are expected.
- This is **not NixOS**. There are no `nixosConfigurations`, no systemd system services, and no hardware modules. Use Home Manager options or Arch packages.
- The config targets X11/EXWM; avoid assuming Wayland.
- `home.stateVersion = "23.05"` is intentional. Do not bump it without reading the Home Manager release notes.
- `home.username` and `homeDirectory` are hardcoded to `holschcc`; this is a personal config, not a reusable template.
- `permittedInsecurePackages = [ "qutebrowser-3.7.0" ]` is required for the pinned qutebrowser. Do not remove it casually.
- The working copy may already contain user changes (for example `README.org`). Inspect with `jj diff` before editing, and never discard them.
