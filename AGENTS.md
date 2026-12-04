# AGENTS.md

Guidelines for humans and AI agents working on this Emacs configuration.

## Scope

- Requires Emacs 31.1 or newer.
- Built-in features come first. Add a third-party package only when no built-in does the job well.
- Targets macOS and Linux. Windows support is nice-to-have.
- OS-specific code lives in its own module.

## Minimalism

- **Keep the configuration as small as possible.** Prefer Emacs defaults.
- **Add custom code only for a real, demonstrated gain.** That covers hooks, advice and behaviour that replaces a default. Marginal or occasional benefits do not justify the code that must be maintained.

## Layout

| Path | Purpose |
|---|---|
| `early-init.el` | Only what must run before packages and the first frame |
| `init.el` | Thin loader: `require`s the modules in order |
| `modules/bf-config-*.el` | Configuration, one feature per module |
| `user-lisp/` | Not used: when it exists, Emacs scans, compiles and loads its autoloads at every startup (about 23 ms). Put personal commands in `modules/` with an explicit `autoload` |
| `templates.eld` | Text templates for tempel |
| `var/` | State and caches (git-ignored) |
| `local-preload.el` | Per-machine settings loaded before the modules (git-ignored) |
| `local.el` | Per-machine settings loaded after the modules (git-ignored) |
| `bench/` | Benchmark harness (`bench/run`, `make bench`) |
| `test/` | Tests (`test/channels`, `make test-channels`) |
| `docs/GUIDE.md` | How to use this Emacs: keys and packages |
| `docs/WORKFLOW.md` | The user's own flows, task by task: which keys, together, and when |
| `docs/LANGUAGES.md` | Language servers, formatters and project setup per language |
| `docs/DEBUGGING.md` | Debugger setup per language and OS |
| `docs/CODING-AGENTS.md` | What to install for each coding agent |
| `docs/adr/` | Architecture decision records |

## Code style

- **Namespace:** everything is prefixed with `bf-config-`. Private symbols use `bf-config--`.
- **File headers:** every file, including `local.el` and `local-preload.el`, has a `lexical-binding: t` cookie (Emacs 31 warns when it is missing), standard headers and `;;;;` outline sections.
- **Modules:** each module ends with `(provide 'bf-config-NAME)`.
- **Options:** user-tunable settings are `defcustom`s in the `bf-config` group.
- **Keys:** put user commands on the SPC leader (`modules/bf-config-leader.el`), in the Doom-style group that fits (`f` file, `b` buffer, `p` project, `s` search, `w` window, ...). Avoid new `C-c` chords.
- **No modifier chords:** design every frequent action as a plain key sequence (evil keys such as `gD`, or `SPC` …), never only behind Ctrl, Meta or Super, to spare the pinky. Modifier keys may stay as a second binding.
- **Packages:** configure them with `use-package`. Third-party packages declare `:ensure t` explicitly. Pin with `package-pinned-packages`, never `:pin`: it runs `package-initialize` at every startup, which parses all archive indexes (about 0.8 s).
- **Comments:**
  - Comment only when the code cannot say it: invariants, non-obvious reasons, ordering constraints.
  - Never restate what the code does.
  - Prefer a better name over a comment.
  - Docstrings document every public symbol, concisely.

## Performance

The config is optimised for speed, large codebases and large files. Every change is judged by its cost.

- **Weigh each setting's cost** in memory, CPU (redisplay, timers, hooks) and filesystem (stat calls, file watchers, disk writes).
- **Ask before enabling anything with a recurring cost.** Timers, idle work, `post-command-hook`/`after-change-functions` hooks, file watchers and periodic disk writes (for example, auto-save) all count.
- **Back every performance claim** with several authoritative sources, and with a local benchmark (`bench/run`) where possible. Record the numbers in the commit message, never in code comments.
- **Compare like with like:** build every benchmark variant the same way (same copy method, same caches) and interleave their runs. Variants built differently have produced false differences of 8–80 ms. Copy with `rsync -a`, never `cp -R`: new file times make `load-prefer-newer` load `.el` sources instead of `.elc`.
- **Defer loading:** use `:hook`, `:commands`, `:defer` or autoloads. Nothing loads at startup unless it is needed at startup.
- **Watch startup time and GC count** (reported on every start). A regression needs a reason.

## Testing

- **Test every package change on both package channels**, `edge` and `stable`, with `make test-channels`. The channels install different versions of the same package: evil's `stable` version is older than Emacs 30 and gives warnings that `edge` does not show.
- For each channel it installs the packages in a throwaway config, reports versions and install warnings, byte-compiles the configuration, and starts Emacs in the terminal and the GUI.
- Never test by installing into the real `var/elpa`: MELPA installs need the user's review.

## Designing a change

Every new layer, package, key or behaviour goes through these steps. The user decides at each choice.

1. **Research.** Read authoritative sources: Emacs NEWS and manuals, package READMEs, maintainers' posts. Look at what reference configs do (Doom, Spacemacs, Prot, Emacs Solo, Bedrock) and how other editors solve the same need (Vim, Neovim, VS Code, JetBrains). Prefer recent sources and cite them.
2. **Check what already exists:** Emacs built-ins, evil and evil-collection, and this config. Many needs are one key away from a built-in command.
3. **Propose options, not one answer.** For each option give a concrete workflow example (the keys the user would press, step by step), pros and cons (cost, maintenance, keys, fit with evil), and a recommendation. Draw diagrams when windows, layout or a flow are involved.
4. **Let the user try before choosing**, whenever the choice is about look or feel (themes, popups, peek styles, key layouts):
   - build a standalone, isolated config with every variant and a plain key to cycle through them (for example `F5`), so the user can try them in a real Emacs;
   - install its packages only in a throwaway directory, never in `var/elpa`;
   - when a live trial is not practical, show screenshots or mockups.
5. **Ask, then build** the chosen option as one layer: test it, measure it and document it (see Performance, Testing and Workflow).

## Workflow

- `make check` byte-compiles everything and fails on any warning. It must pass before a commit.
- `make run` / `make tty` launch Emacs with this config, isolated from `~/.emacs.d`.
- `make bench` runs the benchmarks, `make test-channels` the package tests, and `make clean` deletes stray `.elc` files.
- Build one layer at a time and test it in a running Emacs.
- Record significant decisions, with their alternatives and evidence, as ADRs in `docs/adr/` (see ADR 0001). Keep this file to guidelines.
- **Keep [docs/GUIDE.md](docs/GUIDE.md) up to date in the same commit** as any change users can see: a package, a key, an option, a behaviour. It stays short: one line per package, tables for keys.
- **Keep [docs/WORKFLOW.md](docs/WORKFLOW.md) up to date** too. It is the user's personal workflow, built over time. When a change touches a task in it (or adds a new one), ask the user how they do that task today, then update the flow and its status (`in use` or `suggested`) in the same commit. Never mark a flow `in use` without the user saying so.

## Commits

- Use [Conventional Commits](https://www.conventionalcommits.org/): `feat(scope): …`, `fix: …`, `chore: …`
- Keep messages short and explain **why** more than what.
