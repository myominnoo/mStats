#!/usr/bin/env python3
"""Review badges for the vignettes and the Learn page.

Each vignette has one line after its setup chunk:

    > <span class="review review-ai-done" ...>AI check · passed 3 Dec 2026</span> <span ...>

The badges carry inline styles, so they look the same in the package
vignette, on the website and in dark mode.

Usage, from the repository root:

    python3 guides/update-learn-status.py                    # refresh the Learn page
    python3 guides/update-learn-status.py --human-ok SLUG... # mark lessons as human-approved
    python3 guides/update-learn-status.py --ai-ok SLUG...    # mark lessons as AI-checked today
"""
import re, sys, datetime

BASE = ("display:inline-block;padding:2px 10px;margin:0 6px 2px 0;border-radius:999px;"
        "font-size:.78em;font-weight:600;letter-spacing:.02em;white-space:nowrap;"
        "border:1px solid;")
TONES = {
    "ai-done": "color:#1b7f4b;background:rgba(27,127,75,.12);border-color:rgba(27,127,75,.35);",
    "ai-todo": "color:#6b7280;background:rgba(107,114,128,.12);border-color:rgba(107,114,128,.35);",
    "human-done": "color:#1d4ed8;background:rgba(29,78,216,.12);border-color:rgba(29,78,216,.35);",
    "human-todo": "color:#b45309;background:rgba(180,83,9,.12);border-color:rgba(180,83,9,.35);",
}

def today():
    d = datetime.date.today()
    return f"{d.day} {d.strftime('%b %Y')}"

def badge(kind, date=None, short=False):
    label = {
        "ai-done": "AI check · passed" + (f" {date}" if date and not short else ""),
        "ai-todo": "AI check · pending",
        "human-done": "Human review · approved",
        "human-todo": "Human review · pending",
    }[kind]
    return f'<span class="review review-{kind}" style="{BASE}{TONES[kind]}">{label}</span>'

def parse(line):
    ai = "ai-done" if "review-ai-done" in line else "ai-todo"
    human = "human-done" if "review-human-done" in line else "human-todo"
    m = re.search(r"passed ([0-9]+ [A-Za-z]+ [0-9]{4})", line)
    return ai, human, m.group(1) if m else None

def status_line(ai, human, date):
    return f"> {badge(ai, date)} {badge(human)}"

def vignette_path(slug):
    return f"vignettes/{slug}.Rmd"

def read_status(slug):
    body = open(vignette_path(slug), encoding="utf-8").read()
    m = re.search(r"^> .*review-(?:ai|human)-.*$", body, flags=re.M)
    if not m:
        raise SystemExit(f"no status line in {slug}.Rmd")
    return body, m, *parse(m.group(0))

def set_status(slug, ai=None, human=None):
    body, m, a, h, d = read_status(slug)
    if ai:
        a, d = ai, today()
    if human:
        h = human
    body = body[:m.start()] + status_line(a, h, d) + body[m.end():]
    open(vignette_path(slug), "w", encoding="utf-8").write(body)

args = sys.argv[1:]
if args and args[0] == "--human-ok":
    for s in args[1:]: set_status(s, human="human-done")
elif args and args[0] == "--ai-ok":
    for s in args[1:]: set_status(s, ai="ai-done")

learn = "vignettes/articles/learn.Rmd"
text = open(learn, encoding="utf-8").read()
out = []
for row in text.split("\n"):
    if row.startswith("| Lesson |"):
        row = "| Lesson | What you learn | Review |"
    elif row.startswith("|---|---|"):
        row = "|---|---|---|"
    else:
        m = re.match(r"\| \[([^\]]+)\]\(([a-z0-9-]+)\.html\) \| (.*?) \|(?: .*\|)?$", row)
        if m:
            _, _, a, h, _ = read_status(m.group(2))
            row = f"| [{m.group(1)}]({m.group(2)}.html) | {m.group(3)} | {badge(a, short=True)}<br>{badge(h)} |"
    out.append(row)
text = "\n".join(out)

legend = ("**Review status.** Each lesson opens with two badges. "
          + badge("ai-done", short=True) + " means the lesson renders, its numbers were compared "
          "with the printed output, and it has the standard structure (data, method, annotated "
          "output, caveats); " + badge("ai-todo") + " means that revision is still to do. "
          + badge("human-todo") + " means a person has not yet checked the lesson for accuracy "
          "and teaching quality; " + badge("human-done") + " means a person has signed off.\n\n")
text = re.sub(r"\*\*Review status\.\*\*.*?\n\n", "", text, flags=re.S)
text = text.replace("## Start here {#start-here}", legend + "## Start here {#start-here}", 1)
open(learn, "w", encoding="utf-8").write(text)
print("updated", learn)
