# 25. Markdown opens as a preview

Date: 2026-12-03

## Status

Accepted

## Context

Markdown files are read more often than written: READMEs, notes, docs.
In `markdown-ts-mode` every `**`, `#`, link URL and code fence shows.

Emacs 31 ships `markdown-ts-view-mode`, a read-only view on the same
tree-sitter parser: markup hidden, inline images, code blocks coloured
in their own language, bullets and checkboxes drawn. Its headings are
only bold, all one size.

Variants were tried in a throwaway config, cycled with `F5`:

- A: `markdown-ts-view-mode` with bigger headings and wrapped lines;
- B: A with proportional text and a centred column (olivetti, on MELPA
  only), code and tables kept fixed-width;
- B+: B with [valign](https://github.com/casouri/valign) for
  proportional tables; it re-aligns tables on every redisplay;
- C: HTML from pandoc, shown with shr; needs an external tool and
  leaves evil. Skipped.

Ways to enter the preview: a toggle key, a live side-by-side preview
in an indirect buffer, edit keys that leave the preview, or opening in
preview by default.

## Decision

- Variant A: built in, no new package for the preview itself.
- `.md` files open in the preview. New or empty files open for editing.
- `SPC t m` switches between preview and editing; in the preview `i`
  goes straight to editing, in insert state.
- In a preview table `TAB` / `S-TAB` move between cells, skipping the
  `---` row, without aligning (the buffer is read-only); elsewhere
  `TAB` folds the heading.
- The preview numbers screen lines (`display-line-numbers` `visual`)
  and `j` / `k` move by screen line: with hidden markup and wrapping,
  file line numbers do not match what `5j` reaches.
- The preview keeps line numbers and the current-line highlight, but
  shows no Harper diagnostics (`eglot-stay-out-of`) and no diff-hl
  marks: eglot counts the preview as `markdown-ts-mode` and attaches to
  it once a Harper server runs.
- valign (GNU ELPA) draws tables in the preview with thin bars
  (`valign-fancy-bar`). pretty-tables.el draws a nicer grid for
  markdown-ts-mode, but is not on any archive yet.
- valign 3.1.1 (also upstream master, December 2026) misses spaced
  separator rows such as `| --- |`, the usual GFM style. A small advice
  on `valign--separator-p` skips the spaces; drop it once valign fixes
  this.

## Consequences

Reading costs nothing new; Harper (eglot) starts only when editing.
Switching re-runs the mode: about 70 ms on a short file and 200 ms on
`docs/GUIDE.md`; the first switch to editing also loads eglot. Inside
tables the preview keeps the markup (`**`, links). valign re-aligns
tables on every redisplay, only in previews: scrolling all of
a file of about 550 lines takes about 270 ms instead of 100 ms (about 8 ms more
per page). It does nothing in a terminal.
`:e!` re-opens the file in the preview.
