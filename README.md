# Cross-validation diagnostics

Source of the paper. `paper/main.qmd` includes all section files.

## Preprint

Vehtari, A. and Bockting, F. (2026). When can we trust Bayesian
cross-validation computation? Diagnostics and new methods.
arXiv:2611.41286. <https://arxiv.org/abs/2611.41286>

```bibtex
@misc{vehtari2026cvdiagnostics,
  title         = {When can we trust {B}ayesian cross-validation computation?
                   {D}iagnostics and new methods},
  author        = {Vehtari, Aki and Bockting, Florence},
  year          = {2026},
  eprint        = {2611.41286},
  archivePrefix = {arXiv},
  primaryClass  = {stat.ME},
  url           = {https://arxiv.org/abs/2611.41286}
}
```

## Supplementary material

The case study notebook
[Cross-validation diagnostics](https://users.aalto.fi/~ave/casestudies/cv_diagnostics/cv_diagnostics.html)
is the supplementary material of the paper.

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

## License

- Code: [MIT](LICENSE).
- Paper text and figures:
  [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), the same license
  as the arXiv preprint.
- `paper/predoc2cvdiag.cls` is a modified copy of `predoc2.cls` by Yann
  McLatchie. The MIT license does not cover it.
