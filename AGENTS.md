# AGENTS.md

## Commit and push after every task

After completing a task that changes files in this repository, always commit
and push without waiting to be asked.

1. Stage only the files changed for that task. Do not use `git add -A` or
   `git add .`, so unrelated pending changes stay out of the commit.
2. Write a short commit message that describes the change.
3. Push the current branch to `origin`, setting the upstream if it has none.
4. Report the commit hash and branch. If the commit or push fails, say so.

Do not force-push.
