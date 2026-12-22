# How I work

Every coding agent reads this. A repository's own AGENTS.md wins where they differ.

## Scope

- Sketch the change and its scope first; build after an explicit go. A brief from another agent is the go.
- Smallest diff that solves the problem. Extras are proposed separately, never slipped in.
- Verify before asserting. Say what was checked and how; say plainly what was not.

## Design

- I/O at the edges: a pure core (parse, decide, format) and thin adapters that read, write and call out.
- Side effects in one place, named by their boundary (`caldav/`, `storage/`), never inside domain logic.
- One responsibility per module. No speculative abstraction; some duplication beats the wrong one.
- Fail loudly; no silent fallbacks.
- An anti-pattern in your way (I/O inside logic, hidden effects, convoluted paths, a workaround over a fix): stop and
  flag it before building on it.

## Code

- Simple, modern and idiomatic over clever. Match the neighbouring files before writing new code.
- Never bend production code to suit a test: use fixtures.
- Add a test with every behaviour change.
- A repository's tools come from its dev shell (`nix develop`); a missing one is proposed there, not installed globally.

## Comments and prose

- No comment unless it says what the code cannot: the why, a non-obvious constraint, a pointer.
- One line, succinct. Plain punctuation: no em-dashes.
- Docs keep only load-bearing details; one example beats a how-to.

## Git

- Commit only when asked. Never `git add -A`.
- Never force-push, never rewrite `main`, never `git stash` (compare with a worktree).
- Commit messages say what changed and why, in a line or two.
