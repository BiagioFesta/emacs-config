# 3. package.el with use-package

Date: 2026-11-27

## Status

Accepted

## Context

Candidates were built-in package.el with use-package, Elpaca and
straight.el. Elpaca and straight.el offer lockfiles but need bootstrap
code. Emacs 31 package.el refreshes archives asynchronously, supports
`:vc` packages and can review a package's diff before installing it.
The MELPA maintainers recommend MELPA over MELPA Stable.

## Decision

- Use package.el and use-package, both built in.
- `bf-config-package-channel` selects the archives:
  - `edge` (default): MELPA first, built from the latest commit, then
    GNU ELPA and NonGNU ELPA.
  - `stable`: releases first: GNU ELPA, NonGNU ELPA, MELPA Stable, and
    MELPA only for packages without tags.
- A package whose release is too old for this Emacs is pinned to MELPA,
  so `stable` does not fall back to it.
- Review packages from MELPA archives before installing or upgrading
  them; GNU and NonGNU ELPA are curated by the Emacs maintainers.
- Enable package quickstart and native compilation at install time.

## Consequences

No dependency outside Emacs and fast startup, but no lockfile: installs
are not bit-for-bit reproducible across machines. MELPA installs and
upgrades need an interactive review; with `edge`, that is most of them.
