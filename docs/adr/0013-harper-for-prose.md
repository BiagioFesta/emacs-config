# 13. Harper for prose

Date: 2026-11-28

## Status

Accepted. `.md` files now open in the preview of [ADR 25](0025-markdown-preview.md); Harper runs when you edit.

## Context

The user writes English as a second language and wants unobtrusive
spelling and grammar checks, with word suggestions, in commit messages
and other text. ADR 10 turned off Emacs's ispell word completion in
text modes, because each new prefix started a process and the popup
showed dictionary words while typing.

Options:

- Spelling: flyspell (built in, needs aspell or hunspell), jinx (GNU
  ELPA, checks only the visible text, needs enchant and a compiled
  module; Emacs Redux moved to it in 2026).
- Grammar: Harper (harper-ls: offline, Rust, LSP; spelling and
  grammar), LanguageTool through ltex-ls-plus (better grammar, Java,
  hundreds of MB, slow start).

Emacs 31 ships `markdown-ts-mode`, but without an autoload or a file
mapping, so `.md` files opened in fundamental mode.

Measured on the reference machine with harper-ls 3.3.0: eglot connects
in about 8 ms; the server uses about 35 MB; it reports articles,
spelling, verb agreement and tense, and its code actions offer
replacement words and dictionary entries. `cape-dict` takes about
10 ms per query (a `grep` over `/usr/share/dict/words`).

## Decision

- Use Harper through eglot for all text modes, as `markdown` for
  `markdown-ts-mode` and `plaintext` for the rest, started by
  `eglot-ensure` in `text-mode-hook`.
- Open `.md` files in `markdown-ts-mode`.
- In text buffers, turn off corfu's automatic popup and put `cape-dict`
  first, so TAB completes dictionary words on request. Where the mode
  indents with `indent-relative` (text and Markdown), use
  `indent-relative-first-indent-point`: `indent-relative` always
  inserts whitespace, so TAB never reached completion.

## Consequences

Each project with an open text buffer runs a harper-ls process; it stops
with its last buffer. Machines without harper-ls show a warning when a
text file opens. Harper's grammar checks are weaker than LanguageTool's.
Harper's dictionaries live in its own files, outside this repository.
