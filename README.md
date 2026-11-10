# Cross-validation diagnostics

Source of the paper. `paper/main.qmd` includes all section files.

## Build the PDF

You need [Quarto](https://quarto.org) and LaTeX (`quarto install tinytex`).

Open a terminal in the `paper/` folder. Then run:

```
bash build.sh
```

The output is `main.pdf`. The script also writes `length_report.md` with the
word count. This step needs `python3`.

Without `python3`, run only the render step in `paper/`:

```
quarto render main.qmd --to pdf
```

## TODO
- URL/DOI in Section Code availability