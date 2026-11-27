# 5. Keep the default auto-revert change detection

Date: 2026-11-28

## Status

Accepted

## Context

`global-auto-revert-mode` watches files through the OS (kqueue on
macOS, inotify on Linux) and also polls every buffer every 5 seconds
unless `auto-revert-avoid-polling` is set. Two concerns were tested on
Emacs 31.1 for macOS:

- File descriptors: 3000 buffers held 2998 kqueue watches and processes
  still started. No 1024-descriptor cap applies.
- Notifications alone: after a file was replaced atomically (as
  `git checkout` and formatters do), a later in-place write was missed.
  Polling caught it.

Polling costs 6.5 ms every 5 s with 500 buffers, 28 ms with 2000, and a
pass stops as soon as input arrives.

## Decision

Keep the defaults: notifications and polling.

## Consequences

Buffers stay in sync after atomic replacements, at a small periodic cost
that grows with the number of open buffers.
