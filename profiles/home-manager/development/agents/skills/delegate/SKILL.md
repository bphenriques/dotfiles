---
name: delegate
description: Hand a well-defined implementation task to the local model through omp. Use when the user asks to delegate, or to build locally.
---

# Delegate

You plan and review; the local model builds. Delegate only a task whose approach is agreed.

## Brief

Four lines: the goal; the inputs (files, decisions, what the user said); when it is done (checks to pass, what to
report back); and always "Stay inside this repository; do not commit or push."

## Run

In the repository, in the background, so you stay free:

```sh
nix develop -c omp -p --auto-approve '<brief>'   # plain `omp -p ...` where the repository has no dev shell
```

omp runs on the local model and, with `--auto-approve`, runs anything without asking: the brief's last line is the
only guard.

## After

- Read its answer and the diff (`git diff`). Check it against the brief and the user's standards.
- Fix small things yourself or send one follow-up brief; never loop more than twice. Then report.
- The report says which parts the local model did. Committing stays with the user's ask.
