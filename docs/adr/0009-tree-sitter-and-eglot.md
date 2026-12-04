# 9. Tree-sitter modes and eglot

Date: 2026-11-28

## Status

Accepted. Bash was added to the eglot list by [ADR 26](0026-language-tooling.md).

## Context

Emacs 31 can turn on tree-sitter modes for every language
(`treesit-enabled-modes`) and install missing grammars itself
(`treesit-auto-install-grammar`), from sources pinned to a commit. This
replaces the `treesit-auto` package. Eglot 1.24 is built in, and JSON
parsing is native, so `eglot-booster` (archived in June 2026) is not
needed. Flymake is eglot's diagnostics front end.

Measured on the reference machine:

- `setopt` of `treesit-enabled-modes` loads treesit.el at startup:
  10 ms. Setting the variable and `major-mode-remap-alist` directly
  does the same work without loading it. With that, startup is
  unchanged (0.111 s median).
- In a 3.5 MB C file, scrolling 100 screens takes 0.20 s in
  `c-ts-mode` against 0.98 s in `c-mode`.
- Each change makes tree-sitter reparse, at about 6 ms per MB of
  buffer, wherever the change is: 0.4 ms per key at 100 KB, 4 ms at
  1 MB, 20 ms at 3.5 MB (about 50 ms per key with redisplay). `c-mode`
  takes about 2 ms per key on the 3.5 MB file.
- Checking that a grammar is available costs about 1 ms per file
  visited.
- `eglot-ensure` prints a warning on each visit when no server is
  found, so running it in every `prog-mode` buffer would warn in Emacs
  Lisp, shell and other buffers that have no server.

## Decision

- Turn on every tree-sitter mode. Install missing grammars after asking,
  into `var/tree-sitter/`.
- Keep the default `treesit-max-buffer-size` (40 MB): files large enough
  to lag when typing are rare and mostly generated.
- Start eglot by itself (`eglot-ensure`) only in an explicit list of
  modes for languages with common servers: C, C++, Go, Rust, Python,
  JavaScript, TypeScript, TSX and Lua. Other languages use `SPC c l`.
- Shut down a server when its last buffer is killed, and keep no events
  log (`eglot-events-buffer-config` size 0).
- Ignore the servers' inlay hints (types and parameter names shown as
  overlays). eglot turns them on in every buffer it manages, and the
  user does not want them; ignoring the capability also saves a request
  per redisplayed region.
- Use flymake only through eglot, so no extra byte-compile processes run
  in Emacs Lisp buffers. `make check` covers this config.
- Format on request with `eglot-format-buffer`; no formatter package and
  no format-on-save hook.

## Consequences

Opening a file in a listed language starts a language server, which
costs memory and CPU while its project has open buffers. A missing
server shows a warning on each visit. Typing in files of several MB is
slower than in the old modes. New languages with a server can be added
to the list in `modules/bf-config-prog.el`.
