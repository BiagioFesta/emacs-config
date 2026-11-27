# 1. Record architecture decisions

Date: 2026-11-28

## Status

Accepted

## Context

Choices in this configuration are often made against a measured
trade-off (performance, maintenance, platform behaviour). The code shows
the outcome, not the alternatives or the evidence, so the same questions
would be reopened later.

## Decision

Record significant decisions as Architecture Decision Records in
`docs/adr/`, using Michael Nygard's format: Status, Context, Decision,
Consequences. Files are numbered `NNNN-title.md`. A superseded record is
kept and marked as such.

## Consequences

Decisions that a reader could not infer from the code have a written
rationale. Small choices stay in commit messages.
