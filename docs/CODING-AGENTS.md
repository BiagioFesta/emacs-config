# Coding agents: what to install

Emacs runs coding agents through [agent-shell](https://github.com/xenodium/agent-shell),
which talks to each agent over ACP (Agent Client Protocol). Emacs offers
only the agents whose command it finds on `PATH`, so install the ones you
use and nothing else.

Each agent keeps its own settings, login, models, gateway and MCP
servers. Emacs passes none of them, so the agent behaves as it does in a
terminal.

| Agent | Command Emacs runs | Settings it reads |
|---|---|---|
| Claude Code | `claude-agent-acp` | `~/.claude/settings.json`, the project's `.claude/`, `CLAUDE.md` |
| OpenCode | `opencode acp` | `~/.config/opencode/opencode.json`, the project's `opencode.json`, `AGENTS.md` |
| Codex | `codex-acp` | `~/.codex/config.toml` (or `$CODEX_HOME`), `AGENTS.md` |

## Install

macOS and Linux use the same commands unless noted.

**Node.js 22 or newer** (for Claude Code and Codex):

```bash
brew install node
```

On Linux, use your distribution's package or [nvm](https://github.com/nvm-sh/nvm).

### Claude Code

Install the CLI, log in once, then install the ACP adapter:

```bash
curl -fsSL https://claude.ai/install.sh | bash
```

```bash
claude
```

```bash
npm install -g @agentclientprotocol/claude-agent-acp
```

The adapter uses your Claude Code settings, including an `apiKeyHelper`
or `ANTHROPIC_BASE_URL` for a gateway. Do not set `ANTHROPIC_API_KEY` in
Emacs's environment: it takes priority over the helper.

### OpenCode

OpenCode speaks ACP itself (`opencode acp`), so no adapter is needed:

```bash
curl -fsSL https://opencode.ai/install | bash
```

```bash
opencode auth login
```

The installer puts `opencode` in `~/.opencode/bin`. Add that folder to
`PATH` in your shell profile.

### Codex

The adapter includes Codex. Log in with the Codex CLI (`codex login`) or
set `CODEX_API_KEY` in your shell profile:

```bash
npm install -g @agentclientprotocol/codex-acp
```

```bash
npm install -g @openai/codex
```

```bash
codex login
```

## Check

In Emacs, `SPC l l` lists the installed agents. If one is missing, check
that Emacs sees its command:

```text
M-: (executable-find "claude-agent-acp")
```

Emacs gets `PATH` from the program that starts it (ADR 0006). Started from
a terminal, it has your shell's `PATH`. The emacsformacosx build started
from the Dock or Finder also gets your login shell's environment, so put
`PATH` in `~/.zprofile` or `~/.zshenv`, not `~/.zshrc`. Other builds and
Linux services take it from the OS: start Emacs from a terminal, or run
`make run`.

## Per machine

In `local-preload.el`:

```elisp
;; Agent selected first in the picker.
(setq bf-config-agent-preferred 'claude-code)   ; or opencode, codex
;; Desktop notification when an agent finishes or asks for permission.
(setq bf-config-agent-notify t)
```

On macOS, the first notification may ask to allow notifications from
Emacs (or from Script Editor in a terminal Emacs).

## Working with agents

Advice from [Anthropic](https://code.claude.com/docs/en/best-practices),
[OpenAI](https://developers.openai.com/codex), [Mitchell Hashimoto](https://mitchellh.com/writing/my-ai-adoption-journey)
and [Simon Willison](https://simonwillison.net/2025/Oct/5/parallel-coding-agents/):

- **One instructions file per project.** Write `AGENTS.md` (read by OpenCode
  and Codex). For Claude Code, make `CLAUDE.md` contain one line:
  `@AGENTS.md`. Keep it short. Add a rule when an agent makes the same
  mistake twice.
- **Give the agent a way to check its work:** tests, a type checker, a
  linter, `make check`. Say in `AGENTS.md` how to run them.
- **Plan first** for anything non-trivial. Ask for a plan, read it, then
  let the agent edit.
- **Small diffs, reviewed.** Review is the slow part. Read each change in
  magit (`SPC g g`) before you commit it.
- **Parallel work goes in worktrees** (`SPC l w`), one task each. Worktrees
  share files only: databases, ports and environment can still clash.
- **Hard rules belong in the agent's permissions or hooks**, not in the
  prompt.
