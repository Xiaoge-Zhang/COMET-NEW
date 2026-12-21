# COMET-NEW

This repository contains two side-by-side versions of the COMET R package:

- **original/COMET**: an upstream snapshot of the original COMET implementation, preserved for baseline behavior and reproducibility.
- **optimized/COMET**: an optimized and extended version (package name: **COMETopt**) with performance improvements and additional functionality, while preserving the original API and outputs.

The purpose of this repository is to enable fair benchmarking (baseline vs optimized), reproducible experimentation, and ongoing development without losing a clean reference implementation.

---

## Repository structure

```
original/COMET/     # baseline snapshot (DO NOT MODIFY)
optimized/COMET/    # optimized fork (COMETopt)
```

### Important rule

**Never modify anything under `original/COMET/`.**  
This folder should be treated as a frozen reference baseline for comparison and reproducibility.

---

## Surrogate search demo

From the repository root, start the app and click **Surrogate Search**. The
first run starts automatically. This demo needs R, `shiny` and `jsonlite`.

```r
shiny::runApp("optimized/COMET/shiny_app")
```

From the optimized RStudio project, use `shiny::runApp("shiny_app")`.
You can also open the [saved interactive report](optimized/surrogate_poc/demo/report.html)
or the [seed 1 comparison](optimized/surrogate_poc/demo/report-seed-1.html)
locally in a browser. Both reports work offline.

1. **Result** shows the selected weights, waitlist deaths per 100 patient-years,
   travel in nautical miles, and total replications. The default travel limit
   is 105% of the default policy's mean run-level median distance.
2. **Weight trajectories** shows all eight weights on the same percentage scale.
   **Batch averages** plots the mean and range for each group of new policies.
   **Every draw** shows the actual proposals in order. **Best so far** tracks
   the lowest observed mortality among candidates passing the travel check at
   each stage of discovery. The selected column shows the independent validation
   decision. Hover over a point to inspect it, click to keep it selected, and use
   **Open draw log** for details. Repeated simulations add no new weight settings.
3. **Review draws** starts at the 75 policies chosen to cover the weight grid.
   Advance one step to see the first eight surrogate proposals and compare
   predictions with observations. The default search evaluates 12 such batches.
4. **Adaptive** shows which policies received extra replications and why.
   **Validation** starts over with fresh seeds for the default and up to two
   challengers. The one-sided 95% upper bound for each challenger's distance
   minus the limit must be at most zero. The lowest passing mortality estimate
   must beat the default. These are individual comparisons.
5. **Replication history** accounts for every draw. Filter by policy ID to see
   the initial sample, extra replications, validation counts and individual seeds.
   Use **Save interactive report** to keep a run before changing settings.

The demo generates independent synthetic samples from the saved mortality and
distance distributions for 387 Amended-CAS policies and default #388. It
checks the historical fitted means only after the recommendation is fixed.
With seed `20261220`, the first surrogate batch finds historical optimum #355.
Its validation bound is just above zero, so the search selects #354. Use the
two **Trace** buttons to follow them through the experiment. Change the seed
to `1` and click **Run search** to see a case where #355 passes validation.
Both demonstrations use the same 5% allowance.

### Command line and R API

From the repository root, use a fresh output directory for every run.

```sh
Rscript optimized/COMET/tools/demo_surrogate.R --seed 20261220 --out comet-demo
```

The script prints progress and saves `run.log`, `stages.csv`, `policy_log.csv`
and `replications.csv`. With `jsonlite`, it also writes `report.html`. Omit
`--out` for a new temporary folder. From the optimized RStudio project,
`source("tools/demo_surrogate.R")` runs the same demo.

For programmatic access, load the updated COMETopt package from the optimized
RStudio project and use the same search engine.

```r
pkgload::load_all(".")
grid <- cas_replay_source("shiny_app")
fit <- optimize_cas(grid)
print(fit, detail = TRUE)
fit$validation
subset(fit$log, id == "355")
```

For live simulation, construct `live <- cas_live_source(grid$policies, grid$baseline)`.
This uses the current CAS23 simulator and its own efficiency scoring rule.
Each replication runs a full simulation, so set a small design and replication
counts explicitly for a pilot. For example, `optimize_cas(live, initial = 4,
batches = 1, batch_size = 2, reps = 2, max_reps = 4, validation_reps = 2)` is
a wiring check only. Search replications per policy are capped at `max_reps`.
Validation replications are additional. See `?optimize_cas` for details.

---

## Working with RStudio projects

For simulation setup, custom policies and repeated runs, see the
[COMETopt S4 usage guide](optimized/COMET/README_OOP.md).

Both folders are independent R package projects (each contains a `.Rproj` file).

To work with both versions simultaneously:

1. Open `original/COMET/COMET.Rproj` in one RStudio session (baseline).
2. Open `optimized/COMET/COMET.Rproj` in a separate RStudio session (optimized).

Running them in separate R sessions avoids namespace conflicts and ensures clean testing.

---

## Dependencies

### System requirements (Windows)

- R (tested with R 4.5.x)
- Rtools (required to compile C++ code in `src/`)

### R packages

All required dependencies are declared in each package’s `DESCRIPTION` file.

In addition, COMET requires the **cometdata** package for full functionality.

Optional parallel execution in COMETopt uses:

- `future`
- `future.apply`

---

## Installation

### Install cometdata (required for both versions)

```r
install.packages("remotes")
remotes::install_github("ClevelandClinicQHS/cometdata", upgrade = "never")
```

### Install baseline COMET

From an R session opened at `original/COMET`:

```r
install.packages("remotes")
remotes::install_local(".", upgrade = "never", force = TRUE)
library(COMET)
```

### Install optimized COMET (COMETopt)

From an R session opened at `optimized/COMET`:

```r
install.packages("remotes")
remotes::install_local(".", upgrade = "never", force = TRUE)
library(COMETopt)
```

> **Note (Windows):** If you modify compiled C++ code (`src/*.cpp`), restart the R session before reinstalling due to DLL locking.

---

## Example: run a short simulation

The following example works in both COMET and COMETopt (run it in the corresponding RStudio session):

```r
r2 <- run_simulation(
  days = 10,
  can_start = 50,
  match_alg = match_cas,
  wl_model = "CAS23",
  post_tx_model = "CAS23",
  wl_weight = 0.25,
  post_tx_weight = 0.25,
  wl_cap = 365,
  post_tx_cap = 1826,
  bio_weight = 0.15,
  pld_weight = 0.05,
  peds_weight = 0.2,
  efficiency_weight = 0.1,
  seed = 26638
)
```

---

## Example: run multiple simulations (COMETopt only)

COMETopt provides a helper function for running multiple independent simulations, optionally in parallel.

### Sequential execution

```r
out <- simulation_parallelization(
  n_runs = 2,
  days = 10,
  can_start = 50,
  match_alg = match_cas,
  wl_model = "CAS23",
  post_tx_model = "CAS23",
  wl_weight = 0.25,
  post_tx_weight = 0.25,
  wl_cap = 365,
  post_tx_cap = 1826,
  bio_weight = 0.15,
  pld_weight = 0.05,
  peds_weight = 0.2,
  efficiency_weight = 0.1
)
```

### Parallel execution

```r
install.packages(c("future", "future.apply"))

out2 <- simulation_parallelization(
  n_runs = 2,
  parallel = TRUE,
  workers = 2,
  days = 10,
  can_start = 50,
  match_alg = match_cas,
  wl_model = "CAS23",
  post_tx_model = "CAS23",
  wl_weight = 0.25,
  post_tx_weight = 0.25,
  wl_cap = 365,
  post_tx_cap = 1826,
  bio_weight = 0.15,
  pld_weight = 0.05,
  peds_weight = 0.2,
  efficiency_weight = 0.1
)
```

---

## Development workflow (important)

### Modifying R code only (`R/*.R`)

You do **not** need to reinstall the package each time. Use:

```r
install.packages("devtools")
devtools::load_all()
```

### Modifying C++ code or package metadata

If you change:

- `src/*.cpp`
- `DESCRIPTION`
- roxygen exports / `NAMESPACE`

You should:

1. Restart the R session
2. Reinstall the package

```r
remotes::install_local(".", upgrade = "never", force = TRUE)
```

### Adding new exported functions

After adding roxygen comments:

```r
install.packages("roxygen2")
roxygen2::roxygenise()
```

Then restart and reinstall.

---

## Adding new dependencies

- Add optional dependencies to `Suggests:` and guard them with `requireNamespace()`.
- Add required runtime dependencies to `Imports:`.

After updating `DESCRIPTION`, run `roxygen2::roxygenise()` and reinstall the package.

---

## Notes

- `original/COMET` is intentionally preserved as a clean, immutable baseline.
- `optimized/COMET` preserves the original public API wherever possible to ensure drop-in compatibility and fair benchmarking.
