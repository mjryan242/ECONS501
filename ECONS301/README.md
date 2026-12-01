# ECONS301 — Macroeconomics (Blanchard 8e)

Lecture slides for ECONS301 at the University of Waikato, redesigned as LaTeX
Beamer decks with data figures built in R. Lives in the same repo as ECONS501;
the two courses share the GitHub↔Overleaf workflow (edit LaTeX in Overleaf, run
R locally, figures committed so Overleaf compiles without R).

## Layout

```
ECONS301/
  econs301-template.sty     shared Beamer theme + environments + math macros
  .here                     marker so the R scripts' here() resolves to this folder
  .Renviron                 FRED API key (LOCAL ONLY — gitignored)
  R/
    utils/theme_econs301.R  the single shared ggplot theme + save_figure()
    update_figures.R        annual refresh runner (live-data topics)
  topicNN/                  one folder per deck (self-contained)
    <deck>.tex              chapterNN-*.tex (ch 1–9) or LectureNN_*.tex (10–23)
    figures/ , *.jpg        figure assets (R-built PDFs/PNGs + hand-made JPGs)
    R/ , data/              only where figures are generated from data
  materials/                tutorial answers, formula sheets, practice questions
```

Topics: 00 (course intro), 01 (Tour of the World), 03 (Goods Market),
04_05 (IS-LM), 06 (Extended IS-LM), 07 (Labour Market), 08 (Phillips Curve),
09 (IS-LM-PC), 10–13 (Growth), 17–21 & 23 (Open economy / policy).
(No slide decks for topics 2, 14–16, 22 — Topic 2 has materials only.)

## Two deck families (template)
- **Chapter decks** (topic00, 01, 03, 04_05, 06–09) use
  `\usepackage{../econs301-template}` — the shared style package.
- **Lecture decks** (10–23) carry an inline preamble that replicates the
  template. They compile stand-alone; converting them onto the shared template
  is an optional future tidy.

## Annual refresh (the yearly routine)

1. Pull the repo.
2. Make sure `ECONS301/.Renviron` holds your FRED key:
   ```
   FRED_API_KEY=your_key_here
   ```
   (Register free at https://fred.stlouisfed.org/docs/api/api_key.html)
3. From the repo, refresh the **live-data** figures:
   ```powershell
   $RS = "C:\Program Files\R\R-4.5.2\bin\Rscript.exe"
   & $RS "ECONS301\R\update_figures.R"            # add --force to clear the FRED/IMF cache
   ```
   This regenerates figures for **topic01** (international comparisons + NZ),
   **topic08** (Phillips curves), and **topic09** (oil price, Japan inflation).
4. Recompile those decks (below), commit, and Overleaf picks up the new figures
   on its next pull.

Static/historical figures are **not** in the annual runner (they don't change):
topic10 (Penn World Tables `pwt110.xlsx`), topic13 (BLS TFP `us_tfp.csv`),
topic21/topic23 (figures built from fixed, hand-entered data). Re-run their
`topic*/R/*.R` manually only if you update those inputs.

## Compiling a deck

R is installed at `C:\Program Files\R\R-4.5.2` (not on PATH); `latexmk`'s Perl
engine is missing, so compile with `pdflatex` directly, run twice:

```powershell
cd ECONS301\topic01
pdflatex -interaction=nonstopmode chapter01-introduction.tex
pdflatex -interaction=nonstopmode chapter01-introduction.tex
```

In **Overleaf**, set the deck you want as the main document (compiler: pdfLaTeX).
Each deck and each `materials/` document compiles independently; the chapter
decks share `../econs301-template.sty`.

## Version control
- **Tracked:** all `.tex`, `.R`, `econs301-template.sty`, every figure asset
  (`figures/`, `Fig*`, `fig*`), and `*/data/` (incl. caches — guarantees figures
  rebuild even if an upstream series is withdrawn).
- **Not tracked:** `.Renviron` (secret), compiled deck PDFs (`chapter*.pdf`,
  `Lecture*.pdf` — regenerated), and LaTeX build litter.
- Publisher Pearson `.pptx`/PDFs and exam papers are deliberately kept out of the
  repo (they remain in the original local `slides/` folder).

## Chapter 9 note
`topic09/` holds two sources: `chapter09-blanchard.tex` (the deck used last year,
27 frames) and `chapter09-islmpc.tex` (a later, longer TikZ rewrite). Pick one as
canonical and delete or archive the other when you've decided.
