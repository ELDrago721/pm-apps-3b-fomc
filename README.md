# PM Applications – Homework 3B: Stock returns over the FOMC cycle

Group repo for HW 3B (Cieslak, Morse & Vissing-Jorgensen, 2019, *JF*).

## Structure

```
code/
  3B_tasks1_7.R     merged group script, Tasks 1–7
  data.RData        group data (ff_daily, fred, fomc, board, board_all)
  task4_*.png       Task 1–4 plots (written by the script)
  out_5_7/          Task 5–7 tables (csv) and figures (png)
slides/
  main.tex          the whole group presentation (beamer, metropolis)
  preamble.tex      colours and small helpers
  sections/         one file per part, in talk order (+ _backup.tex each):
    01_intro.tex            question, papers, data check
    02_tasks1_4.tex         replication and extension
    03_tasks5_7_martin.tex  robustness and Board meetings (done)
    04_tasks8_10.tex        returns after Board meetings, interpretation
    05_conclusion.tex       paper vs. ours, Task 10, limits, takeaways, references
```

## Run the code

Open R in `code/` (or `setwd("code")`) and run:

```r
source("3B_tasks1_7.R")
```

Packages: `xts`, `sandwich`, `lmtest`. Plots and tables are written next to the script, so the slides pick them up directly.

## Build the slides

```
cd slides
latexmk -pdf main.tex
```

Needs a LaTeX distribution with the `metropolis` beamer theme (TeX Live, MiKTeX or Overleaf). Figures are loaded from `../code/` via `\graphicspath`. The compiled PDF is not committed.

## Workflow

Pull before you start, commit small, push often. Each member edits only their own file in `slides/sections/`, so nobody overwrites anyone else's slides.

## Slide rules (same as 2B)

- Headline = full-sentence takeaway, starting with "Task N:". Body = one chart or table.
- Show the paper's number next to ours.
- Use the notation of the lecture and the assignment sheet ($r_t$, $W_{k,t}$, $E_t$, $O_t$, $B_t$).
- Footnotes only for paper sources and short ◆ outside-lecture flags. Everything else goes in the talk or the backup.
- Never use the word "caveats". The slide is called "Limits of our analysis".
