# Quarto prototype — reproducible code + results + pedagogy

`cm-nz.qmd` is a **prototype** for showing code, results and teaching narrative in one
reproducible document (the modern R-native replacement for a Colab notebook). It works up
the New Zealand Campbell–Mankiw excess-sensitivity test: data → test → the weak-instrument
lesson → interpretation. It reads the Infoshare data in `../R/data/excess_sensitivity/`;
no API key or network needed.

## Files
- `cm-nz.qmd` — the source document (one file → HTML **and** PDF).
- `econs.css` — house style (teal accent) for the HTML output.
- `../../docs/index.html` — a **rendered preview** (see "Preview" below).

## Rendering (the real thing)
Install Quarto once from <https://quarto.org> (it bundles pandoc; your MiKTeX supplies the
LaTeX engine). Then:

```bash
quarto render cm-nz.qmd            # -> cm-nz.html (teal, code-folding) + cm-nz.pdf (econs style)
```

The YAML already defines both outputs: an HTML (left-nav TOC, folded code, embedded
resources) and a PDF whose section headings use the Waikato teal accent.

## Preview without Quarto
Quarto/pandoc aren't installed on the teaching machine, so `../../docs/index.html` was
rendered with the `knitr` + `markdown` R packages instead (same R chunks, base64-embedded
figures, MathJax). It shows the format faithfully but **lacks code-folding and the PDF** —
those appear once you run `quarto render`.

## Publishing to GitHub Pages
`docs/index.html` is ready to serve. Enable it once:

> GitHub → repo **Settings → Pages → Source: Deploy from a branch → `main` / `/docs`**

The page then lives at `https://mjryan242.github.io/ECONS501/`. For a multi-document course
site, render the `.qmd`s into `docs/` (a `_quarto.yml` project with `output-dir: ../docs`),
or add the Quarto GitHub Action to render on every push.

## Interactivity (optional)
To let students *run* R in the browser (the Colab experience, no install, no Python), add
[`quarto-webr`](https://github.com/coatless/quarto-webr) and mark chunks as `{webr-r}`.
