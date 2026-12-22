# Advanced Macroeconomics: Homework 1 (Python)

My solutions to Homework 1 of Advanced Macroeconomics (Prof. Thomas Bourany), RoME Master's in Economics, LUISS - EIEF, 2026/2027.

**Who wrote what.** The assignment text, the set-up code at the start of each notebook (calibration and earnings process) and the **Check** cells are the instructor's. All other functions and the written answers are mine. Each notebook starts with a short note on this.

## Contents

| Notebook | What it does |
|---|---|
| `hw1/code/hw1_pt1_solution.ipynb` | **Standard incomplete markets model** with the Kaplan-Moll-Violante (2018) earnings process. Policy functions by the endogenous gridpoint method; stationary distribution by Young's lottery method; MPCs and the wealth-MPC trade-off; calibration with discount-factor and return heterogeneity; wealth inequality against the SCF 2019; MIT shocks in partial equilibrium (intertemporal MPCs, interest-rate shock); general equilibrium with a quasi-Newton solver and a finite-difference Jacobian. |
| `hw1/code/hw1_pt2_solution.ipynb` | **HANK model with sticky wages**, built on the Part 1 household block. Household Jacobians; the natural rate after a TFP shock under a natural-rate rule and a real-rate rule; wage Phillips curve and inflation; fiscal multipliers under tax and deficit financing, the intertemporal Keynesian cross and comparison with representative-agent and two-agent models; monetary policy shocks, fiscal rules and forward guidance. |

Both notebooks are saved with their outputs, so the figures and results can be read on GitHub without running anything.

## Repository structure

```
hw1/
├── code/     notebooks (run from this folder)
├── data/     input files from the course
└── output/   files written by the notebooks
```

## How to run

1. Python 3.11, then install the packages:
   ```
   pip install -r requirements.txt
   ```
2. Put the four input files in `hw1/data/`: `calibration_SIM.json`, `earnings_KMV.json`, `calibration_part2.json`, `lorenz_nw_scf_2019.raw`. [CHOOSE ONE: They are included with the instructor's permission. / They are course materials and are not included here.]
3. Run `hw1_pt1_solution.ipynb` first: it writes `hw1/output/calibrated_parameters.json`, which Part 2 reads.
4. Run `hw1_pt2_solution.ipynb`. On the first run it computes the household Jacobians (about 8 minutes) and saves them to `hw1/output/jacobians_part2.npz`; later runs load them from there.

Part 1 takes a few minutes in total, most of it for the general-equilibrium Jacobian (about 5 minutes). Every **Check** cell passes in the saved run.
