# emacs-devbox.el

Emacs interface for [Jetify Devbox](https://www.jetify.com/devbox) Nix environments — built purely on Emacs 29.1+ built-ins with zero required external dependencies.

![emacs-devbox.el demo](demo.gif)

## Features

- **Pure Buffer-Local Environment Injection (`devbox-env-mode`)**:
  - Evaluates `devbox shellenv` and injects `process-environment` and `exec-path` strictly buffer-locally so multiple projects with conflicting toolchains coexist cleanly (`eglot`, `compile`, `eshell`, `vterm`).
  - Also supports `devbox generate direnv` (`E`) for `envrc.el` / `direnv` users.
- **Emacs-Native Dashboard (`M-x devbox`)**:
  - Multi-view `tabulated-list-mode` dashboard (`1:Packages`, `2:Scripts`, `3:Services`, `4:Global`).
  - Always-pinned top command bar in the `header-line` that automatically hides while a `transient` menu is open.
  - Dired-style multi-marking (`m`, `d`, `M-u`, `M-U`, `x`) for bulk package removal.
  - Native `process-compose` service controls (`devbox services up -b`, `start`, `stop`, `restart`, `attach`).
- **Optional `emacs-devsy.el` Bridge (`D`)**:
  - Generates `.devcontainer/` via `devbox generate devcontainer` and, if `emacs-devsy.el` is loaded, optionally launches the environment remotely.
- **Optional Ecosystem Integrations** (auto-enabled when installed):
  - **Evil**: Native `normal` state keybindings in `*devbox*`.
  - **Consult**: `consult-devbox-scripts` and `devbox-consult-script-source`.
  - **Embark & Marginalia**: `devbox-package`, `devbox-script`, `devbox-service` completion categories, annotations, and `embark-act` keymaps.

## Installation

### `use-package` (Emacs 29.1+)

```elisp
(use-package devbox
  :vc (:url "https://github.com/hwiorn/emacs-devbox.el" :rev :newest)
  :commands (devbox devbox-dispatch devbox-init devbox-run devbox-shell devbox-global-env-mode)
  :custom
  (devbox-show-command-bar t)
  (devbox-enable-devsy-bridge t)  ; optional bridge when emacs-devsy.el is loaded
  :hook
  (after-init . devbox-global-env-mode))
```

## Keybindings (`*devbox*`)

| Key | Action |
|-----|--------|
| `?` | Open `devbox-dispatch` Transient menu |
| `RET` | Package info / Run script / Start service |
| `a` / `u` / `/` / `i` | Add / Update / Search / Info |
| `r` / `s` / `o` / `e` | Run script / Devbox shell / Open `devbox.json` / Apply buffer-local env |
| `U` / `A` / `S` / `R` | Services `up -b` / `attach` TUI / `stop` / `restart` |
| `E` / `D` | Generate `.envrc` / Generate `.devcontainer` (optional `devsy` bridge) |
| `m` / `d` / `x` | Mark `*` / Flag `D` / Execute removals |
| `1`..`4` / `TAB` | Switch views (`Packages`, `Scripts`, `Services`, `Global`) |
| `g` (`gr` in Evil) | Refresh |

## Development & Tests

```sh
make compile
make test
```

## License

GPL-3.0-or-later — Copyright (C) 2026 Tim Lee `<hwiorn@gmail.com>`.
