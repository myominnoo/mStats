# AGENTS.md

## Start here

Read [STATUS.md](https://myominnoo.github.io/mStats/STATUS.md) before
starting work. It records what has been done, the decisions to keep, how
the code is organised, how to verify a change, and what comes next.
After every completed task, update STATUS.md in the same commit. This
applies even when no roadmap item changed: record the completion,
verification result, or explicitly state that the task made no
handoff-relevant change.

## Commit and push after every task

After completing a task that changes files in this repository, always
commit and push without waiting to be asked.

1.  Stage only the files changed for that task. Do not use `git add -A`
    or `git add .`, so unrelated pending changes stay out of the commit.
2.  Write a short commit message that describes the change.
3.  Push the current branch to `origin`, setting the upstream if it has
    none.
4.  Report the commit hash and branch. If the commit or push fails, say
    so.

Do not force-push.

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
