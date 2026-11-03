#!/usr/bin/env bash
# Build the paper: render all sections into one PDF and report its length.
#
# Usage (from this folder):   ./build.sh
# Needs: Quarto (https://quarto.org) and a LaTeX installation
#        (e.g. `quarto install tinytex`), plus python3 for the report.
# Output: main.pdf and length_report.md

set -euo pipefail
cd "$(dirname "$0")"

quarto render main.qmd --to pdf

python3 - <<'EOF'
import re, glob, subprocess, datetime

def words(path):
    t = open(path, encoding="utf-8").read()
    t = re.sub(r"<!--.*?-->", " ", t, flags=re.S)        # draft comments
    t = re.sub(r"^\$\$.*?^\$\$", " ", t, flags=re.S | re.M)  # display math
    t = re.sub(r"\$[^$]*\$", " x ", t)                   # inline math = 1
    t = re.sub(r"!\[.*?\]\(.*?\)\{.*?\}", " ", t, flags=re.S)  # figures
    t = re.sub(r"^```\{r\}.*?^```", " ", t, flags=re.S | re.M)  # R chunks
    t = re.sub(r"\{#[^}]*\}", " ", t)                    # labels
    return len(re.findall(r"[A-Za-z0-9][\w'-]*", t))

def pdf_pages(path):
    try:
        out = subprocess.run(["pdfinfo", path], capture_output=True,
                             text=True).stdout
        return int(re.search(r"Pages:\s+(\d+)", out).group(1))
    except Exception:
        try:
            import pypdf
            return len(pypdf.PdfReader(path).pages)
        except Exception:
            return None

rows, total = [], 0
included = ["main.qmd"]
for f in included:
    w = words(f); total += w
    todo = len(re.findall(r"TODO", open(f, encoding="utf-8").read()))
    rows.append((f, w, todo))

figs = len(re.findall(r"#fig-|label: fig-", "".join(open(f).read() for f, *_ in rows)))
pages = pdf_pages("main.pdf")
lines = [f"# Length report ({datetime.date.today()})", "",
         f"- PDF pages (A4, 11pt, 2.5 cm margins): {pages}",
         f"- Words in main text (comments, math, figures excluded): {total}",
         f"- Figures: {figs}", "",
         "| Section file | Words | TODOs |", "|:--|--:|--:|"]
lines += [f"| {f} | {w} | {t} |" for f, w, t in rows]
open("length_report.md", "w").write("\n".join(lines) + "\n")
print("\n".join(lines))
EOF
