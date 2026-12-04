# 2. Emacs 31, plain Emacs Lisp modules

Date: 2026-11-27

## Status

Accepted. Amended: personal commands go in `modules/` with an explicit
`autoload`, not in `user-lisp/` (see AGENTS.md: Emacs scans it at every
startup, about 23 ms).

## Context

The configuration was restarted from scratch. Emacs 31.1 (August 2026)
adds built-ins that replace third-party packages: tree-sitter grammar
installation, `user-lisp/`, editable grep, collapsible minor modes in the
mode line, package review. Literate configurations add a tangle step and
a second source of truth; the 2026 consensus is to tangle ahead of time
if at all.

## Decision

- Require Emacs 31.1; `early-init.el` refuses older versions.
- Write plain `.el` files, one feature per module in `modules/`, loaded
  by a thin `init.el`. Personal commands go in the same modules, with an
  explicit `autoload`.
- Prefix every symbol with `bf-config-`.
- Keep generated state in `var/`, and per-machine settings in the
  git-ignored `local-preload.el` and `local.el`.

## Consequences

The configuration uses Emacs 31 features without compatibility guards and
does not run on Emacs 30. Errors and xref point straight at the source.
