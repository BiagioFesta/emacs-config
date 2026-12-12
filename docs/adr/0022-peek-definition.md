# 22. Peek at a definition in a window below

Date: 2026-11-28

## Status

Accepted

## Context

`gd` replaces the code you are reading, and `gD` (ADR 0021) uses the
other window, often on the side. Reading a definition, or a chain of
them, while the code that calls it stays in view is what VS Code's Peek
Definition, JetBrains' Quick Definition and Vim's preview window do.

No maintained package does this with eglot. `peek` (Ziqi-Yang) is in no
package archive and shows only an inline overlay; lsp-ui-peek needs
lsp-mode; posframe is only a library for floating frames.

Four styles were tried in a throwaway config: an inline box (quick-peek),
a floating frame (posframe), a preview window at the bottom and one on
the right. The floating frame was refined into a popup you work inside:
a read-only copy, deeper and back keys, a path header, centred lines, a
size that follows the window. It took about 150 lines and depended on
posframe's focus and placement arguments and on evil's keymap refresh.

Most of that rebuilt what Emacs and evil already do in a normal window:
evil keys, `gd` to go deeper, a per-window jump list for `C-o`, centred
jumps (`xref-after-jump-hook`, `evil-jumps-post-jump-hook`). A second
trial put the popup and a split window side by side on the same key; the
user chose the split.

Tested in a GUI Emacs with the config: `gp` opened a window of 22 of 50
lines below, with the definition centred; `gd` went deeper and `C-o`
came back in that window; `SPC w c` closed it and left the cursor where
it was. In a side-by-side layout, `gp` split only the window it was
pressed in.

## Decision

- `gp` runs `xref-find-definitions-other-window` with
  `display-buffer-below-selected`, in place of evil's paste-after-and-move.
- Inside the lower window, use plain evil: `gd`, `C-o`, `SPC w c`.
- No popup and no posframe.

## Consequences

Six lines of code, no package. The split shrinks the code window while
it is open, and the lower window shows the real file, not a read-only
copy. Closing it takes `SPC w c`, not one key.
