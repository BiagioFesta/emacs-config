# 17. Tempel for templates

Date: 2026-11-28

## Status

Accepted

## Context

TempEL (GNU ELPA, by the author of corfu and vertico) keeps templates as
Lisp data and offers them through a completion function, so they appear
in the corfu popup. Bedrock added it in 2025. yasnippet is the older,
larger alternative. tempel-collection (MELPA) has community templates,
including tree-sitter modes.

eglot asks the server for snippets (function arguments as fields) only
when it can expand them, which by default means yasnippet. eglot-tempel
(MELPA, last change November 2024) replaces eglot's private
`eglot--snippet-expansion-fn` to expand them with tempel; that function
still exists in eglot 1.24.

TempEL no longer has a trigger-prefix option; cape's
`cape-wrap-trigger` restricts a completion function to text after a
character. In eglot buffers eglot's completion function comes first and
would answer for the word after the trigger, so the template function
must come before it.

Tested with clangd: `<tod` expanded to `/* TODO: */`; completing `add`
inserted `add(int a, int b)` with two fields, filled to `add(1, 2)`.
tempel loads on first use.

## Decision

- Use tempel with `templates.eld` in this repository, plus
  tempel-collection.
- Offer templates only after `<`, ahead of the mode's own completion.
- Use eglot-tempel for server snippets.
- TAB and S-TAB move between fields while a template is active;
  `SPC i s` lists templates.

## Consequences

eglot-tempel depends on a private eglot function and may break with a
future eglot. Template names differ between languages and collections.
