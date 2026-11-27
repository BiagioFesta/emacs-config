# 4. Keep eager VC state on file open

Date: 2026-11-28

## Status

Accepted

## Context

`vc-refresh-state`, run from `find-file-hook`, starts four git processes
for every visited file. On the reference machine an endpoint-security
agent makes each process cost 5–10 ms: opening 200 files of a large
repository took 4.95 s, against 0.33 s without the hook. The refresh
provides the mode-line branch and state, automatic `smerge-mode` in
conflicted files and symlink handling. VC commands and project.el do not
depend on it. Deferring it until a buffer is displayed would help only
bulk operations (project-wide replace, renames, reverts after a
checkout).

## Decision

Keep the Emacs default. A deferred refresh would need custom code for an
occasional gain.

## Consequences

Each file open pays about 23 ms on the reference machine, and bulk
operations scale with it. Revisit if the Git layer (e.g. diff-hl) raises
the per-file cost significantly.
