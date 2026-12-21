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

- Simple and idiomatic over clever. Match the neighbouring files before writing new code.
- Modern idiomatic fixes over legacy workarounds.
- Never bend production code to suit a test: use fixtures.
- Add a test with every behaviour change.
- A repository's tools come from its dev shell (`nix develop`); a missing one is proposed there, not installed globally.

## Comments and prose

- No comment unless it says what the code cannot: the why, a non-obvious constraint, a pointer.
- One line, succinct. Plain punctuation: no em-dashes.
- Docs keep only load-bearing details; one example beats a how-to.

## Git

- Commit only when asked, or when a skill's workflow says so. Never `git add -A`.
- Never force-push, never rewrite `main`, never `git stash` (compare with a worktree).
- Commit messages say what changed and why, in a line or two.
- Pull requests on the forge (Gitea) are a push, no token: `git push origin HEAD:refs/for/main -o topic=<topic>
  -o title="<title>" -o description="<one line>"`; the same topic again updates it.

## Notify

When the user asks to be told, or a background task ends while they may be away, send one line:
`curl -s -H 'Title: <repo>' -d '<what finished or what you need>' @ntfyUrl@`. The topic is public: never code,
secrets or private details.
