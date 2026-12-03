#!/usr/bin/env python3
"""Rewrite the Review column of vignettes/articles/learn.Rmd from the
"Review status" line at the top of each vignette.

Run from the repository root after changing any vignette's status line:

    python3 guides/update-learn-status.py
"""
import re

learn = "vignettes/articles/learn.Rmd"
text = open(learn, encoding="utf-8").read()

def status(slug):
    body = open(f"vignettes/{slug}.Rmd", encoding="utf-8").read()
    m = re.search(r"\*\*Review status:\*\*\s*(.*)", body)
    if not m:
        raise SystemExit(f"no status line in {slug}.Rmd")
    line = m.group(1)
    ai = "🤖✔" if "🤖✔" in line else "🤖○"
    human = "👤✔" if "👤✔" in line else "👤⏳"
    return f"{ai} {human}"

out = []
for row in text.split("\n"):
    if row.startswith("| Lesson |"):
        row = "| Lesson | What you learn | Review |"
    elif row.startswith("|---|---|"):
        row = "|---|---|---|"
    else:
        m = re.match(r"\| \[([^\]]+)\]\(([a-z0-9-]+)\.html\) \| (.*?) \|(?: [^|]* \|)?$", row)
        if m:
            row = f"| [{m.group(1)}]({m.group(2)}.html) | {m.group(3)} | {status(m.group(2))} |"
    out.append(row)
text = "\n".join(out)

legend = """**Review status.** Each lesson opens with a status line.
🤖✔ means an AI check passed: the lesson renders, its numbers were compared with
the printed output, and it has the standard structure (data, method, annotated
output, caveats). 🤖○ means the AI revision is still to do. 👤⏳ means a human
has not yet checked the lesson for accuracy and teaching quality; 👤✔ means a
human has signed off.

"""
text = re.sub(r"\*\*Review status\.\*\*.*?\n\n", "", text, flags=re.S)
text = text.replace("## Start here {#start-here}", legend + "## Start here {#start-here}", 1)
open(learn, "w", encoding="utf-8").write(text)
print("updated", learn)
