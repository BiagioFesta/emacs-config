# 12. Embark, and the built-in grep editing

Date: 2026-11-28

## Status

Accepted

## Context

Embark acts on the minibuffer candidate or the thing at point, and
exports a candidate list to the buffer that fits it (dired, ibuffer,
grep, occur). It is in Doom, Bedrock and most consult-based configs;
embark-consult connects it to consult. Both are on GNU ELPA.

Editing grep results across files has been wgrep's job. Emacs 31 has
`grep-change-to-grep-edit-mode`, which edits a grep buffer in place and
applies the changes to the file buffers as you type, like
`occur-edit-mode`.

Tested on the reference machine: an embark export of 1200 ripgrep
matches over 30 files, switched to grep-edit, took a `:%s` substitution
on every match, and all 30 file buffers changed. Embark loads on first
use; startup is unchanged (0.111 s median).

In normal state `C-.` runs `evil-repeat-pop`; `C-;` is free in evil and
in the minibuffer. Terminals cannot send either.

## Decision

- Use embark and embark-consult. `embark-act` is on `C-;` and `SPC a`,
  `embark-dwim` on `C-M-;` and `SPC A`. `C-c C-e` in the minibuffer
  exports at once, as in Doom.
- Use the built-in grep editing instead of wgrep. `i` in a grep buffer
  starts it, as evil-collection does for occur and wgrep.

## Consequences

Edits from a grep buffer are not saved to disk until the buffers are
saved (`:wa`). Unlike wgrep there is no single command to undo all
changes before they reach the file buffers. In a terminal, `embark-act`
has no key in the minibuffer; buffers use `SPC a`, and `C-c C-e` still
exports.
