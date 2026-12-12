# 19. agent-shell for coding agents

Date: 2026-11-28

## Status

Accepted

## Context

The user works with coding agents: Claude Code, OpenCode and Codex.
Emacs should work as an agentic development environment, like Paseo or
Conductor. That means several agents in
parallel, each in its own git worktree, a review of their changes before
merge, alerts, resumable sessions, and cost and context indicators. It
must stay generic: no agent, model or gateway named in the repository.

agent-shell (MELPA, by Álvaro Ramírez) drives any agent that speaks ACP
(Agent Client Protocol): Claude Code through `claude-agent-acp`, OpenCode
through `opencode acp`, Codex through `codex-acp`, and about twenty
others. It loads on first use. Each adapter reads the agent's own
settings: `claude-agent-acp` loads the user, project and local Claude
settings, including an `apiKeyHelper` for a gateway, and opencode and
codex read their own config files. So Emacs needs no credentials.

Other options:
- claude-code-ide.el: Claude only, and it drives the CLI in a terminal.
- gptel-agent: no shared harness, so each agent's settings would be
  rebuilt in Emacs.
- vterm running each CLI: no Emacs diff review, queue or events.

agent-shell provides, among other features:
- a worktree command;
- a prompt queue and steering;
- diff buffers with accept and reject;
- usage and cost indicators;
- an event API.

It has no desktop notifications. By default it writes into each project:
transcripts and worktrees go under `.agent-shell/`, and it adds that
folder to the project's `.gitignore`. It keeps the computer awake while
an agent works through Emacs 31's `system-sleep`, which starts no process.

Advice on notifications differs. Mitchell Hashimoto turns them off, to
choose when he is interrupted. Paseo and Conductor turn them on.

Tested with the agents installed here: only OpenCode was offered, and its
session started in a scratch repository. A worktree was created under
`var/` with its own perspective, and the repository stayed clean. In an
agent buffer, `RET` adds a line in insert state and sends through
agent-shell's queue in normal state.

evil-collection (3.0.3 and later) has an agent-shell module. It binds
permission keys (`y`/`n`/`!`/`v`), `g` commands and normal-state keys for
diff and viewport buffers. agent-shell's README suggests Emacs state for
diffs, but its author does not use evil and points to evil-collection.
Neither Doom nor Spacemacs has an agent-shell module.

Tested live with OpenCode on its free model, which needs no gateway: a running
turn was cancelled from normal state with `SPC l k`, a prompt sent while
busy was queued and ran after the first, and `[[`/`]]` stepped through
the exchange and back. A GUI Enter opened links and folded headings in
normal and insert state, added a line on the prompt in insert state and
sent it in normal state. OpenCode's own settings allowed the shell command
without asking, so the permission keys are untested.

## Decision

- Use agent-shell, listing only agents whose command is on `PATH`. The
  agent preselected in the picker is `bf-config-agent-preferred`, set per
  machine.
- Pass no environment or keys: each agent uses its own configuration.
- Keep agent-shell's files under `var/agent-shell/PROJECT/`, worktrees
  included, so projects and their `.gitignore` are never touched. Save
  no transcripts: the agents keep their own session history.
- `SPC l w` starts an agent in a new worktree, in a perspective named
  after it. Emacs 31's `vc-working-tree-switch-project` and
  `vc-delete-working-tree` switch to and delete worktrees.
- Desktop notifications on turn end and on permission requests, off by
  default (`bf-config-agent-notify`). macOS uses AppleScript (in-process
  in the GUI), Linux uses D-Bus.
- Ask to resume or start fresh. Show context and cost in the header.
- Agents open in the other window, or a new one on the right, never
  over the code (`agent-shell-display-action`; its default takes the
  current window). A fixed side panel was considered: `SPC w o` would
  not close it and it cannot be split.
- Agent commands go on `SPC l`, not `SPC a`: embark acts on `SPC a` and
  `SPC A` ([ADR 12](0012-embark-and-built-in-grep-edit.md)), and `C-;` and
  `C-M-;` work in the minibuffer too.
- Use evil-collection's agent-shell module (already loaded with the rest
  of evil-collection) and fill its gaps:
  - Normal `RET` uses agent-shell's submit, because the module's version
    skips the queue.
  - `<return>`, the key a GUI sends for Enter, runs what `RET` runs at
    point, so links and fold headings work. The module only fixes this
    in a later version.
  - `[[` / `]]` move by agent-shell's blocks and `gk` / `gj` by its
    items, because the comint prompt jumps it inherits stop mid-line.
  - The compose buffer starts in insert state.
  - Diff buffers and the viewport keep the module's normal-state keys
    (`gy` / `gn`, `q`, `gj` / `gk`), not the README's Emacs state, so
    every agent buffer works the same way.

## Consequences

Agents appear as they are installed, with no change here.
[CODING-AGENTS.md](../CODING-AGENTS.md) lists the installs per agent and
OS. Worktrees live outside the repository, under this config's `var/`.
Deleting `var/` loses them, and git then needs `git worktree prune`.
The worktree's branch remains.
