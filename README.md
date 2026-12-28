# config

Personal configuration files.

## Installation

This repo must be cloned to `~/config` for OpenCode to work properly (the instructions path uses `~` expansion).

```bash
git clone git@github.com:benbellick/config.git ~/config
~/config/setup.sh
```

The setup script links the tracked application configuration into the locations
expected by macOS and Linux. Existing dotfile destinations are left untouched;
Pi setup updates its symlink and asks you to move aside an existing directory.

Setup uses Python 3.9 or newer and Git to select the Pi configuration for this
machine. Without a profile, setup links `~/.pi/agent` to `ai/pi/`. Profiles are directories
under `ai/pi/profiles/`. Use `./setup.sh --profile=work` to generate the merged
files under `ai/pi/.generated/work/`, or `./setup.sh --profile=none` to return to
the base directory. Setup points `~/.pi/agent` at the selected directory.
Later runs without an option reuse the saved selection. Restart Pi after setup.
See [Pi configuration](ai/pi/README.md)
for the source files and merge rules.

## Tests

GitHub Actions runs the Pi setup, Pi extension, and Herdr integration tests on pull requests and pushes to `main`. Setup tests use Python's standard library. Extension and Herdr tests use Node 24, Pi 1.7.0, and Taskwarrior. Update the pinned Pi version in `.github/workflows/tests.yml` when upgrading the runtime these extensions target.

To run the checks locally with that Pi version and Taskwarrior installed:

```sh
python3 -m unittest discover -s ai/pi/tests -p 'test_*.py' -v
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
