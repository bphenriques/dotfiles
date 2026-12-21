---
name: delegate
description: Hand a well-defined implementation task to the local model through omp. Use when the user asks to delegate, or to build locally.
---

# Delegate

You plan and review; the local model builds. Delegate only a task whose approach is agreed.

## Brief

Three lines: the goal, the inputs (files, decisions, what the user said), and when it is done (checks to pass,
what to report back).

## Run

In the repository, in the background, so you stay free:

```sh
nix develop -c omp -p --auto-approve "<brief>"
```

omp runs on the local model by default and edits without asking. The brief keeps it inside the repository and forbids
commits and pushes: the worker edits and runs checks; you commit and push after review.

## After

- Read its answer and the diff (`git diff`). Check it against the brief and the user's standards.
- Fix small things yourself or send one follow-up brief; never loop more than twice. Then report.
- The report says which parts the local model did.
