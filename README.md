# Advanced Macroeconomics: Homeworks 1 (Python) and 2 (R)

My solutions to the homeworks of Advanced Macroeconomics (Prof. Thomas Bourany), RoME Master's in Economics, LUISS - EIEF, 2026/2027.

**Who wrote what.** Homework 1: the assignment text, the set-up code at the start of each notebook (calibration and earnings process) and the **Check** cells are the instructor's. All other functions and the written answers are mine. Each notebook starts with a short note on this.

Homework 2: the assignment questions and the data-loading code (marked in the file) were provided. The rest of the code and the written answers are mine.

## Contents

| File | What it does |
|---|---|
| `hw1/code/hw1_pt1_solution.ipynb` | **Standard incomplete markets model** with the Kaplan-Moll-Violante (2018) earnings process. Policy functions by the endogenous gridpoint method; stationary distribution by Young's lottery method; MPCs and the wealth-MPC trade-off; calibration with discount-factor and return heterogeneity; wealth inequality against the SCF 2019; MIT shocks in partial equilibrium (intertemporal MPCs, interest-rate shock); general equilibrium with a quasi-Newton solver and a finite-difference Jacobian. |
| `hw1/code/hw1_pt2_solution.ipynb` | **HANK model with sticky wages**, built on the Part 1 household block. Household Jacobians; the natural rate after a TFP shock under a natural-rate rule and a real-rate rule; wage Phillips curve and inflation; fiscal multipliers under tax and deficit financing, the intertemporal Keynesian cross and comparison with representative-agent and two-agent models; monetary policy shocks, fiscal rules and forward guidance. |
| `hw2/code/hw2_solution.qmd` (read it as [`hw2_solution.md`](hw2/code/hw2_solution.md)) | **Firm productivity and misallocation**, in R. Part 1: firm-level TFP from Compustat, TFP persistence, the firm size distribution and Gibrat's law, job reallocation, lumpy investment. Part 2: Hsieh-Klenow misallocation in manufacturing. |

Both Homework 1 notebooks and `hw2_solution.md` are saved with their outputs, so the figures and results can be read on GitHub without running anything.

## Repository structure

```
hw1/
├── code/     notebooks (run from this folder)
├── data/     input files from the course
└── output/   files written by the notebooks
hw2/
├── code/     Quarto source, rendered .md and figures
├── data/     compustat_clean.csv goes here (not included)
└── output/   tables written by the code
renv.lock     R package versions for Homework 2
```

## How to run

### Homework 1

1. Python 3.11, then install the packages:
   ```
   pip install -r requirements.txt
   ```
2. Put the four input files in `hw1/data/`: `calibration_SIM.json`, `earnings_KMV.json`, `calibration_part2.json`, `lorenz_nw_scf_2019.raw`. They are course materials and are not included here.
3. Run `hw1_pt1_solution.ipynb` first: it writes `hw1/output/calibrated_parameters.json`, which Part 2 reads.
4. Run `hw1_pt2_solution.ipynb`. On the first run it computes the household Jacobians (about 8 minutes) and saves them to `hw1/output/jacobians_part2.npz`; later runs load them from there.

Part 1 takes a few minutes in total, most of it for the general-equilibrium Jacobian (about 5 minutes). Every **Check** cell passes in the saved run.

### Homework 2

1. Install R 4.5.2 and Quarto.
2. In R, from the repository root, run `renv::restore()` to install the package versions in `renv.lock`.
3. Put `compustat_clean.csv` in `hw2/data/`. The data (Compustat, via WRDS) are licensed and not included.
4. From the repository root, run `quarto render hw2/code/hw2_solution.qmd`.
