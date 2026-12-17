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
  sections/         one file per member, in talk order:
    01_martin.tex   robustness: extreme days, yields, Board meetings (+ _backup)
    02_member2.tex  placeholder (+ _backup)
    03_member3.tex  placeholder (+ _backup)
  preamble.tex      colours and small helpers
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

Pull before you start, commit small, push often. Each member edits only their own file in `slides/sections/` (rename the placeholder to your name and update the `\input` line in `main.tex`). That way nobody overwrites anyone else's slides.
