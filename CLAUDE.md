# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

Nix-darwin + home-manager dotfiles for macOS (Apple Silicon). Declarative system configuration using Nix Flakes.

## Key Commands

```bash
rebuild                    # Apply all changes (alias for darwin-rebuild switch --flake ~/.dotfiles)
nix-collect-garbage -d     # Clean old generations
cd config/claude && python3 -I -m unittest discover -s tests -p 'test_*.py'   # Claude hook, gate-script, and agent tests
```

No CI runs the Claude tests: run them after a change to `config/claude/hooks/`, `config/claude/agents/implementer*.md`, or a `tools/` script under `config/claude/skills/`.

After modifying:

- `.nix` files: run `rebuild`
- `config/emacs/init.el`: restart Emacs
- `config/ghostty/config`: restart terminal
- Fish config: reload shell (`exec fish`)

## Useful Aliases

| Alias         | Command                     |
| ------------- | --------------------------- |
| `e`           | `emacs -nw`                 |
| `ls/ll/la/lt` | eza variants with icons/git |
| `g`           | `git`                       |
| `z <dir>`     | zoxide smart cd             |
| `cdw/cdp`     | Jump to Work/Personal dirs  |

## Architecture

```
flake.nix                 # Entry point - nixpkgs-unstable, nix-darwin, home-manager inputs
scripts/bootstrap.sh      # Fresh machine setup script
scripts/spotlight-exclude.sh  # sudo: keep high-churn folders out of Spotlight (--backup: Time Machine too)
hosts/zyrbbook/
  ├── default.nix        # Darwin system config (imports darwin modules)
  └── home.nix           # Home-manager config (imports home modules)
modules/
  ├── darwin/
  │   ├── homebrew.nix   # Brew packages (casks, formulae)
  │   └── system.nix     # macOS defaults (Dock, Finder, keyboard)
  └── home/
      ├── shell/         # Fish + Starship
      ├── terminal/      # Ghostty + tmux + herdr
      ├── editors/       # Emacs (terminal-only, straight.el)
      ├── tools/         # ripgrep, fd, yazi, htop
      ├── packages/      # fnm, node setup
      ├── theme/         # Catppuccin Mocha palette
      ├── claude.nix     # Claude Code global config symlinks
      ├── git.nix        # Git + delta config
      └── fonts.nix      # iA Writer Quattro
config/
  ├── claude/            # Claude Code global config (CLAUDE.md, settings, hooks, agents)
  ├── emacs/init.el      # Elisp config (straight.el + use-package)
  ├── ghostty/config     # Terminal emulator settings
  ├── herdr/config.toml  # herdr terminal workspace manager
  └── obsidian/          # Vault settings
```

## Patterns

**Module Organization**: One `.nix` file per tool. Host-specific overrides in `hosts/`.

**File Linking**: Non-Nix configs linked via `home.file`:

```nix
home.file.".emacs.d/init.el".source = ../../../config/emacs/init.el;
```

**Adding Packages**:

- GUI apps: `modules/darwin/homebrew.nix` → `casks`
- CLI tools: `modules/darwin/homebrew.nix` → `brews` or add to relevant home module
- Nix packages: add to relevant module's `home.packages`

**Adding a New Host**:

1. Create `hosts/<hostname>/default.nix` and `home.nix`
2. Add `darwinConfigurations."<hostname>"` to `flake.nix`
3. Run `darwin-rebuild switch --flake .#<hostname>`

**Theme System**: Catppuccin Mocha palette defined in `modules/home/theme/catppuccin.nix`, imported by shell/terminal tools for consistency.

## Gotchas

**tmux comma escaping**: Commas inside `#[...]` style attributes (e.g. `#[bg=red,fg=white]`) must be escaped as `#,` when nested inside tmux conditionals (`#{?...}`). Unescaped commas get parsed as conditional branch separators, breaking the format string. This applies to `window-status-format` and any other format using conditionals. The Nix source in `tmux.nix` uses `#,` but when editing `~/.tmux.conf` directly, you must escape manually.

**Deployed vs source configs**: tmux, ghostty, herdr, and Claude configs are hand-made symlinks from home paths into `config/` — repo edits apply live (tmux: reload; ghostty: restart app; herdr: `herdr server reload-config`). `~/.claude/settings.json` is a symlink too, so Claude Code's own rewrites (plugin toggles, `/config`) show up in `git diff` — review them before committing.

**Nix layer is aspirational**: Nix/home-manager/fish are declared in this repo but NOT installed on this machine — there is no `/nix`, fish is absent, and the login shell is `/bin/zsh` with a hand-managed `~/.zshrc` (outside this repo). `rebuild` does nothing until `scripts/bootstrap.sh` installs nix-darwin. Keep `.nix` modules in sync as declared intent, but make live changes via the symlinked files in `config/`.

**Emacs auto-pairing**: Uses built-in `electric-pair-mode`, not smartparens. Smartparens breaks skip-closing-delimiter behavior in tree-sitter modes (typing `{}` produces `{}}` because smartparens fails to detect the existing closing delimiter). Don't re-add smartparens unless structural editing (slurp/barf) is actually needed.

**Emacs terminal rendering**: Running `emacs -nw` means overlays, popups, and face changes cause visible flicker. Key rules: (1) never auto-display `eldoc-doc-buffer` — it opens windows unexpectedly; use echo area instead, (2) disable `:documentHighlightProvider` in eglot — symbol-at-point highlighting causes constant redraws, (3) disable `:inlayHintProvider` — inlay hint overlays bleed into buffer text in terminal, (4) disable `:semanticTokensProvider` — causes two-phase color flash (tree-sitter colors first, then semantic tokens override ~500ms later), (5) disable `:documentOnTypeFormattingProvider` — reformats code mid-keystroke, eats characters, (6) don't use `jit-lock-defer-time` — deferred fontification causes visible unstyled-then-recolored flashes, (7) keep `corfu-auto-delay` >= 0.3 and `corfu-auto-prefix` >= 3 to avoid popup thrash, (8) copilot.el ghost text overlays may eat keystrokes in terminal mode — if issues recur, check `copilot-completion-map` bindings.

**Ghostty Cmd key bindings**: Cmd keys are sent as Meta chords — `ESC`+uppercase letter (e.g. `\x1bC` for `Cmd+c`). Both Ghostty config and Emacs `input-decode-map` must match. Currently mapped: `Cmd+.` → `\x1bA` → `eglot-code-actions`, `Ctrl+Cmd+Space` → `\x1bT` → treemacs, `Cmd+c` → `\x1bC` → copy. `Ctrl+/` → `\x1f` → undo (native C-\_). Don't use the old `\x1b[N;13~` fabricated-CSI scheme: it worked under tmux (raw byte passthrough) but herdr parses input into key events and re-encodes for the pane, so invalid CSI codes get dropped. Meta chords (`\x1bd`, `\x1bw`, `\x1bD`, …) and C0 controls (`\x1f`) are the channels herdr forwards verbatim to `emacs -nw`.

**Claudemacs uses flymake, not flycheck**: The `claudemacs--get-flycheck-errors-on-line` and `claudemacs--format-flycheck-errors` functions are overridden in our config to use `flymake-diagnostics` instead of flycheck. Don't install flycheck — it would conflict with flymake.

## Key Configurations

- **Shell**: declared as Fish + Starship (auto-starts tmux "main"); live shell is `/bin/zsh` until nix-darwin is installed (see Gotchas)
- **Terminal**: Ghostty (95% opacity, Catppuccin Mocha)
- **tmux**: Prefix `Ctrl+\`, sessions persist via continuum
- **Emacs**: Terminal-only (`emacs -nw`), 24-bit color, LSP via eglot, Claude via claudemacs
- **Git**: delta pager, rerere enabled, editor is `emacs -nw`

## Environment

- Node: fnm (auto-switch via `.nvmrc`)
- Ruby: rbenv
- Rust: cargo in PATH
- direnv: `.envrc` support enabled
- PostgreSQL 14 + Redis: installed via Homebrew (start with `brew services`)
