# 6. Rely on the launcher for the shell environment

Date: 2026-11-28

## Status

Accepted

## Context

Applications started by launchd (Dock, Finder, Spotlight) or systemd do
not inherit the shell environment, so GUI Emacs can miss `PATH` and
tokens. The common fix, exec-path-from-shell, copies only an explicit
list of variables and starts a shell on every launch.

The emacsformacosx build (Homebrew cask `emacs-app`) starts Emacs
through a launcher (`Contents/MacOS/launch.rs`). When its parent is
launchd, it runs `$SHELL --login` and passes the whole environment to
Emacs through a pipe. `/opt/homebrew/bin/emacs` is a symlink to the same
launcher; from a terminal it inherits the terminal's environment.
Importing again from Emacs measured 0.31 s of GUI startup against 0.16 s.

## Decision

Do not import the shell environment in the configuration.

## Consequences

- Variables must be set in login-shell files (`~/.zprofile`,
  `~/.zshenv`), not in `~/.zshrc`.
- Nothing containing secrets is copied to disk.
- Builds without such a launcher (emacs-plus, emacs-mac, the Homebrew
  `emacs` formula) and Linux daemons started by systemd must get the
  environment from the OS, for example `~/.config/environment.d/`.
