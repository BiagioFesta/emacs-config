# 7. Keep native compilation

Date: 2026-11-28

## Status

Accepted

## Context

The macOS build ships native code only for the libraries preloaded in
the dump. Other built-in libraries and packages are compiled by the JIT
(and, for packages, at install time) into `var/eln-cache/`, then loaded
as shared libraries.

On the reference machine, with an endpoint-security agent, loading a
native library costs 5.5–6.4 ms against 0.2 ms for the byte-compiled
equivalent. Measured with `bench/run`:

| Scenario            | JIT on, warm cache | JIT off  |
|---------------------|--------------------|----------|
| Startup, terminal   | 109 ms             | 38 ms    |
| Startup, GUI        | 0.27 s             | 0.17 s   |
| Scroll 100 screens  | 0.85 s             | 0.95 s   |
| Open 200 files      | 5.27 s             | 5.19 s   |

Turning native compilation off would also require clearing the cache and
disabling `package-native-compile`.

## Decision

Keep the Emacs default: JIT native compilation on.

## Consequences

Lisp-heavy work runs about 11% faster. Startup is about 100 ms slower on
the reference machine, and each library pays about 6 ms the first time
it loads in a session. Machines without such an agent pay little of this
cost.
