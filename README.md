# emacs-config

My personal Emacs configuration: fast, minimal, Vim keys (evil), one
leader key (`SPC`). Built layer by layer; each decision is recorded in
[docs/adr/](docs/adr/).

## Requirements

- Emacs **31.1** or newer, on macOS or Linux (macOS:
  `brew install --cask emacs-app`).
- `git`. For some packages: a C compiler (tree-sitter grammars, vterm).
- For `make bench` and `make test-channels`: `rsync` and `perl`.
- Optional tools per language: see [docs/LANGUAGES.md](docs/LANGUAGES.md).

## Try it

```bash
git clone https://github.com/BiagioFesta/emacs-config.git
cd emacs-config
make run
```

`make run` starts Emacs with this configuration, isolated from
`~/.emacs.d`. The first start installs the packages; MELPA ones show a
diff to review. `make tty` does the same in a terminal. To use it for good, point `~/.config/emacs` (or
`~/.emacs.d`) at this directory.

Settings for one machine go in `local-preload.el` (before the modules)
and `local.el` (after them). Both are git-ignored.

## Documentation

| File | What |
|---|---|
| [docs/GUIDE.md](docs/GUIDE.md) | The keys and the packages |
| [docs/WORKFLOW.md](docs/WORKFLOW.md) | Which keys to use together, task by task |
| [docs/LANGUAGES.md](docs/LANGUAGES.md) | Language servers and formatters |
| [docs/DEBUGGING.md](docs/DEBUGGING.md) | Debuggers |
| [docs/CODING-AGENTS.md](docs/CODING-AGENTS.md) | Coding agents |
| [AGENTS.md](AGENTS.md) | Rules for changing this configuration |

## Licence

GPL-3.0, see [COPYING](COPYING).
