# likelyr — working rules

Tim is the architect of the rework on the `rework` branch. Claude reads,
explains, reviews, and implements what Tim approves.

- Explain before proposing. No edits without Tim's approval.
- One kind of change per commit: refactor or behavior change, never both.
- Flag anything that could change the estimand (the IL definition, the
  distribution of ω, or which branches are kept or discarded).
- Fail loudly: no tryCatch(..., NULL) where failure means something.
- Scope is the package in R/. dev/ is scratch space; ignore it.
- Run R via PowerShell, not Git Bash (nloptr segfaults under Git Bash).
- Code and comment style: follow STYLE.md.
