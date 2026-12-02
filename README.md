# config

Personal configuration files.

## Installation

This repo must be cloned to `~/config` for OpenCode to work properly (the instructions path uses `~` expansion).

```bash
git clone git@github.com:benbellick/config.git ~/config
~/config/setup.sh
```

The setup script links the tracked application configuration into the locations
expected by macOS and Linux. Existing files and symlinks are left untouched, so
managed workspace configuration is not overwritten.

## Tests

GitHub Actions runs the Pi extension and Herdr integration tests on pull requests and pushes to `main`. CI uses Node 24, Pi 1.7.0, and Taskwarrior. Update the pinned Pi version in `.github/workflows/tests.yml` when upgrading the runtime these extensions target.

To run the checks locally with that Pi version and Taskwarrior installed:

```sh
npm ci --prefix ai/pi/extensions
node --test ai/pi/tests/*.test.mjs
npm test --prefix herdr-app
```

Tests use temporary session histories and Taskwarrior databases. They do not need API credentials or a running Herdr app.

## Emacs packages

Packages are declared in `.emacs` using `use-package` with `:straight t` or a
custom `:straight` recipe. Built-in and local packages do not need that keyword.
Straight installs missing packages and their dependencies at startup.

Run `~/config/setup.sh` before starting Emacs so `emacs/early-init.el` is linked.
This disables automatic activation of old `package.el` installations without
removing their files. The first startup downloads Straight and the declared packages.

- Upgrade packages with `M-x straight-pull-all`.
- After removing a declaration, restart Emacs and run
  `M-x straight-remove-unused-repos` to clean up unused repositories.
