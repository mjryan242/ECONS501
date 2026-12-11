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

## 3. Notation — judgment calls for you to decide (NOT changed)

These are real cross-topic inconsistencies, but the right symbol is your call, so I've left
them and listed a recommendation.

1. **`A` vs `B` for "technology".** In Topic 2 (RBC) technology/TFP is **`B`** (`\Bt`, 22
   uses). In Topic 3 (growth) technology/ideas is **`A`** (`\ideas`), and **`B`** is reused
   for _measured_ TFP, `B ≡ A^{1−α}`. So the same letter `B` means two different things across
   the course, and "the level of technology" is `B` in one deck and `A` in another.
   _Recommendation:_ use **`A`** for the technology level in both decks (standard), and rename
   the growth deck's measured-TFP object (e.g. `\mathrm{TFP}` or `Z`) to free up `B`.

2. **Two output-gap symbols.** `\ygap` = ỹ (the Topic 1 / 3-equation gap) and `\outgap` = x
   (the NK gap). **Topic 2 uses both** (ỹ 81×, x 10×). That is confusing inside one deck.
   _Recommendation:_ pick one for Topic 2's NK section, or state `x_t ≡ ỹ_t` explicitly where
   `x` is first used.

3. **`r_S` vs `r^n`.** Topic 1 uses `\rstab` = r_S ("stabilising" real rate); Topics 2–3 use
   `\rnat` = r^n ("natural" rate). They are the same idea in different clothes, and Topic 2
   uses both once each. _Recommendation:_ add one sentence in Topic 2 stating `r^n` is the NK
   name for Topic 1's `r_S`.

4. **`α` means two things.** In Topic 1 `α` is the **Phillips-curve slope** (18 uses); in
   Topics 0/3 `α` is the **capital share** (48 uses). Same symbol, unrelated meanings.
   _Recommendation:_ rename the Phillips-curve slope in Topic 1 (e.g. `κ` or `γ`) to reserve
   `α` for the capital share course-wide. (Topic 0 deliberately avoids `α`.)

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

1. Decide the §3 notation calls (I can apply them across all four decks in one pass).
2. De-crowd Topic 2 (the real density problem).
3. Build the data figures (Topics 0/2/3) in R.
4. Add notes handouts for Topics 0/2/3 if wanted.
