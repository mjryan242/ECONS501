# ECONS501 — course review: notation consistency, errors, and to-dos

_Prepared 2026-12-12. Covers Topics 0–3 after the renumber + Topic 0 build._

The course now runs **Topic 0 → 1 → 2 → 3**:

| New | Was | Title | Deck |
|-----|-----|-------|------|
| **0** | — (new) | Foundations: steady states & local projections | `topic0/slides/topic0-slides.tex` (24 frames) |
| **1** | 1 | The Closed-Economy Core | `topic1/slides/topic1-slides.tex` (45 frames) |
| **2** | 4 | Microfounded Business Cycles | `topic2/slides/topic2-slides.tex` (86 frames) |
| **3** | 5 | Economic Growth | `topic3/slides/topic3-slides.tex` (58 frames) |

All four decks compile clean (`pdflatex` ×2, 0 errors). Topic 0, Topic 1 and Topic 3 have
**0 overfull boxes**; Topic 2 still has ~29 (see §4).

---

## 1. Done this session

- **New Topic 0** — two sections: (i) steady states via Solow (rest point, stability,
  comparative statics, BGP) and (ii) local projections (IRFs, identification, the Jordà
  regression, HAC bands, the validation loop). TikZ diagrams; one `\figplaceholder` for the
  LP IRF (reuses Topic 1's `s3_lp_irf.csv`).
- **Renumbered** `topic4→topic2`, `topic5→topic3` with `git mv` (history preserved); fixed
  titles, self-references, the "From Topic 4"→"From Topic 2" bridge, and `.gitignore`.
- **Unified the preamble**: all four `preamble.tex` are now **byte-identical** (one shared
  notation core + the growth/steady-state/LP macros). Edit one, copy to the others. This is
  what stops notation drifting between topics.
- **Cross-topic bridges**: Topic 1 and Topic 2 now point at Topic 0 as the home of local
  projections.
- **De-crowded Topic 3** (54→58 frames): split the four fullest frames at natural seams
  (the Solow residual; research externalities; the transitional-dynamics two-panel; the
  output-maximising share) and enlarged the freed-up diagrams.
- **Fixed the compile-breaking errors below** (§2) and applied the clear notation fixes.
- **Applied the four notation decisions course-wide** (§3): technology `A`, output gap `ỹ`,
  real rate `r^n`, Phillips-curve slope `κ` — and retired the now-unused macros.

---

## 2. Errors found and FIXED

These were genuine bugs — most introduced by Overleaf edits that had never been compiled
locally (the decks did **not** build before this pass).

| # | File | Was | Fix |
|---|------|-----|-----|
| 1 | `topic1` (Phillips Curve frame) | `\yp` — undefined macro → fatal compile error | → `\ye` (equilibrium output) |
| 2 | `topic1` (Phillips Curve frame) | **blank line inside `\[ … \]`** display math → "Missing \$" cascade | removed; frame cleaned |
| 3 | `topic1` ("Rational inflation expectations") | garbled math: stray `\bigr`, doubled `==`, `\\` before a blank line, mismatched delimiters | rewrote the derivation faithfully (IS + MR ⇒ π=π^T, ỹ=0) |
| 4 | `topic2` (leisure Euler box) | missing closing `$` → "Missing \$" | added `$` |
| 5 | `topic2` ("The same story as impulse responses") | TODO line `get IRF from RBC_impulse_responses` — unescaped `_` → fatal | replaced with a proper `\figplaceholder{...}{fig_rbc_irf.pdf}` |
| 6 | `topic2` ("Inflation trajectories…") | TODO line `[claude insert chart from NK_vs_adaptive_inflation]` — unescaped `_` → fatal | replaced with `\figplaceholder{...}{fig_nk_vs_adaptive.pdf}` |
| 7 | `topic3` (Section 5 summary) | typo "monot**increasing**" | → "monotonically increasing" |

**In-file note actioned.** `topic2` carried an author note: _"Investment and Leisure look the
same, change Leisure to a loopy l please."_ True — `l` (leisure) and `I` (investment) are
near-identical in this sans font. Changed the shared macro `\lei` from `l` to **`\ell` (ℓ)**.
If you'd rather keep plain `l`, revert that one line in `preamble.tex`.

---

## 3. Notation decisions — APPLIED

All four cross-topic clashes were decided and applied across every deck. The shared
`preamble.tex` now has no `\Bt`, `\outgap`, or `\rstab` (retired); all four copies stay identical.

1. **Technology = `A` everywhere.** Topic 2's technology macro `\Bt` (B) → `\ideas` (A), so the
   RBC technology level is now `A`, matching the growth deck. The growth deck's _measured_ TFP
   `B ≡ A^{1−α}` was renamed **`Z`** (`g_B`→`g_Z`), freeing `B`. (Measured-TFP _growth_ is still
   written `g_{\mathrm{TFP}}`.)

2. **Output gap = `ỹ` everywhere.** Topic 2's `\outgap` (x, 10×) → `\ygap` (ỹ); `x` retired.

3. **Real rate = `r^n` everywhere.** `\rstab` (r_S) → `\rnat` (r^n) in Topics 0, 1, 2.
   _Note:_ an older in-file note in Topic 1 asked for `r*`; your chat decision was `r^n`, so I
   used `r^n` and removed the note — say if you'd rather have `r*`.

4. **Phillips-curve slope = `κ` in Topic 1.** `α` → `κ` in Topic 1 (all 15 uses were the PC
   slope / MR). This also matches Topic 2, where the NKPC slope is already `κ` — so "slope of
   the Phillips curve" is `κ` course-wide, and `α` is the capital share everywhere.

**Also fixed while applying these:** Topic 1's "IS curve in output-gap form" frame had a title
typo ("from"→"form"), used literal `y_p` (→ `\ye`), and used bare `A` for autonomous demand
(→ `A_0`, matching the demand section and avoiding the new `A` = technology clash).

---

## 4. Unfinished / unclear — to-do

- **Topic 2 is dense: ~29 overfull boxes.** You chose to de-crowd Topic 3 this round, but
  Topic 2 (RBC/NK/HANK, 86 frames; the NK section alone is ~1700 lines) is the more crowded
  deck and overflows its frames in ~29 places. Worth a dedicated de-crowd pass.
- **Figures still to build** (now proper `\figplaceholder` boxes):
  - Topic 0: `fig_lp_irf.pdf` — the LP IRF (reuse `topic1/R/data/processed/s3_lp_irf.csv`).
  - Topic 2: `fig_rbc_irf.pdf` (from `RBC_impulse_responses.R`) and `fig_nk_vs_adaptive.pdf`
    (from `NK_vs_adaptive_inflation.R`).
  - Topic 3: `fig_kaldor_facts.pdf`, `fig_ideas_harder.pdf` (PWT; reuse `ECONS301/topic10/pwt110.xlsx`).
- **Topic 1 overfull boxes (3, minor):** frames at lines 496, 512, 642 run a little tall (6–20pt).
- **Notes handouts:** only Topic 1 has one (`topic1/notes/`). Topics 0/2/3 are slides-only.
- **Topic 0 title** is a placeholder ("Foundations") — rename if you prefer.

---

## 5. Suggested order of next steps

1. De-crowd Topic 2 (the real density problem — ~29 overfull boxes).
2. Build the data figures (Topics 0/2/3) in R.
3. Add notes handouts for Topics 0/2/3 if wanted.
4. Run the Codex pedagogy/correctness/consistency review of the full deck set.
