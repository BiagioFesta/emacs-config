# 20. forge for GitHub in magit

Date: 2026-11-28

## Status

Accepted

## Context

With coding agents working in worktrees (ADR 0019), the loop ends in a
pull request: review the branch in magit, open the PR, read and answer
reviews. forge (MELPA, by Jonas Bernoulli, magit's author) does this
inside magit. It keeps pull requests, issues and discussions in a local
SQLite database (built into Emacs 31) and talks to GitHub through ghub.
Other options: the `gh` CLI in a terminal (no magit integration), or
code-review.el (reviews only, less maintained).

forge loads with magit, by its own `with-eval-after-load`, and adds
pull requests, issues and discussions to `magit-status-sections-hook`,
so each status refresh reads them from the database. Its database goes
to `user-emacs-directory` by default.

ghub normally reads a personal access token from auth-source, as user
`USER^forge` at `api.github.com`. The user's GitHub organization limits
personal access tokens to 7 days, so a stored token would need renewing
every week. The GitHub CLI's login (`gh auth token`) is an OAuth app
token, which that limit does not cover. ghub has no public hook for
where tokens come from; its private `ghub--token` does every lookup.

Measured with batch Emacs:
- loading forge after magit takes 99 to 110 ms, once per session;
- in a repository forge does not track, a status refresh costs 3 to
  35 ms more (noisy, against about 195 ms);
- in a tracked repository with 19 open topics, the pull-request and
  issue sections cost 14 to 16 ms per refresh (182–184 ms against
  168–170 ms, interleaved runs).

Tested with gh's login: forge added the user's repository, and fetched
8 pull requests and 11 issues of a public repository. Each run started
one gh process, and the token was never written to disk.

evil-collection's forge module binds forge's menu to `@`, because evil
uses `N` and `'`. It also binds `C-c C-o` to open the thing at point on
GitHub.

## Decision

- Use forge, loaded with magit (`:after magit`), with its database in
  `var/`.
- List pull requests and issues in the status buffer. Leave out
  discussions, to keep each refresh cheaper.
- Take GitHub tokens only from `gh auth token`, through a
  `:before-until` advice on `ghub--token`. Keep them in memory for five
  minutes, so a fetch starts one process. Without gh, or signed out,
  forge stops with "run `gh auth login`". Other forges, such as GitLab,
  keep ghub's normal lookup.
- No leader keys: use magit's own `@` (forge menu), as evil-collection
  sets it.

## Consequences

The first magit buffer of a session opens about 100 ms later. forge
depends on the GitHub CLI and its login, and on a private ghub function
that a ghub update could rename. Tokens never reach disk.
