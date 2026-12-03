# AGENTS.md

## Start here

Read [STATUS.md](https://myominnoo.github.io/mStats/STATUS.md) before
starting work. It records what has been done, the decisions to keep, how
the code is organised, how to verify a change, and what comes next.
Update STATUS.md in the same commit as each major change (see below),
and in any case before a session ends. Record the completion and
verification result, or state that nothing handoff-relevant changed.

## Commit and push after a major change

Do not commit after every small task. Keep working, and commit and push
once a **major change** is complete and verified. A major change is a
coherent piece of work such as a new exported command, a release, a
batch of related vignettes, a refactor or a fix to a shared component.
Typo fixes, single help page edits and other minor edits ride along with
the next major change.

When a major change is complete:

1.  Verify it (see STATUS.md), and update STATUS.md and NEWS.md.
2.  Stage only the files changed for that change. Do not use
    `git add -A` or `git add .`, so unrelated pending changes stay out
    of the commit.
3.  Write a short commit message that describes the change.
4.  Push the current branch to `origin`, setting the upstream if it has
    none.
5.  Report the commit hash and branch. If the commit or push fails, say
    so.

If the session is about to end with uncommitted work, follow the
usage-limit rule below instead. Do not force-push.

## If you are about to hit the usage limit

When you notice you are close to a usage or context limit, stop starting
new work and write a handoff summary before the session ends. Put it in
STATUS.md under a “Work in progress” heading, replacing any older one,
and include:

1.  What you are doing now: the task, the files touched, and how far you
    got.
2.  What is left to do, as concrete ordered steps.
3.  What you verified and what you did not, with any failing command and
    its error.
4.  Uncommitted changes and anything deliberately left out of the
    commit.

Commit and push that update, staging only the files involved. Remove the
“Work in progress” section once the work is finished.

## Vignettes and examples

When a vignette follows a Stata tutorial, teach the same ideas the R
way. Do not translate it line by line.

- Write idiomatic tidyverse code: pipes (`|>`), `dplyr` verbs such as
  [`filter()`](https://rdrr.io/r/stats/filter.html), `mutate()`,
  `group_by()` and `select()`, and tidyselect helpers.
- Keep each step as one readable pipeline. Prefer explicit names to
  positional indexing.
- Explain where R behaves differently from Stata, such as how `NA` is
  handled in comparisons.
- Put the explanations in our own words and link to the source tutorial.
  Do not copy its text or output.
- Follow industry practice for data science code: the tidyverse style
  guide, reproducible examples, no
  [`attach()`](https://rdrr.io/r/base/attach.html), no
  [`setwd()`](https://rdrr.io/r/base/getwd.html), no global side
  effects.
