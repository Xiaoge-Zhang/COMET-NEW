## 1. Installation

Use R 4.1.0 or later. A working C++ toolchain may be required because COMETopt contains compiled code.

Open R or RStudio and run:

```r
install.packages("remotes")

# Data required by the simulation
remotes::install_github("ClevelandClinicQHS/cometdata")

# Optimized COMET package
remotes::install_github(
  "Xiaoge-Zhang/COMET-NEW",
  ref = "main",
  subdir = "optimized/COMET"
)

library(COMETopt)
```

If installation fails during compilation, check that the appropriate R build tools are installed for your operating system. Consult the package's [DESCRIPTION](https://github.com/Xiaoge-Zhang/COMET-NEW/blob/main/optimized/COMET/DESCRIPTION) for dependency requirements. For reproducible studies, replace `ref = "main"` with the commit SHA used for the analysis.

## 2. How the S4 interface works

| Object | Purpose |
| --- | --- |
| `COMETConfig` | Simulation duration, initial population, seed, and output settings |
| `CASPolicy`, `LASPolicy`, `CustomPolicy` | Matching algorithm and allocation parameters |
| `COMETSimulator` | Combines a configuration and a policy with simulation functions |
| `COMETResult` | Stores the output of a single simulation, including timing and metadata |
| `COMETExperiment` | Defines multiple runs of a simulator, with optional parallel execution |
| `COMETExperimentResult` | Stores results, seeds, and comparison metrics for repeated runs |

The typical workflow is:

```text
COMETConfig + allocation policy
              |
              v
        COMETSimulator
              |
            run()
              |
              v
          COMETResult

COMETSimulator + run count + seeds
              |
              v
        COMETExperiment
              |
        runExperiment()
              |
              v
    COMETExperimentResult
```

## 3. Quick start: run one CAS simulation

The following example defines a 20-day simulation with an initial waiting list of 1,000 candidates and illustrative CAS allocation weights.

### Step 1: Define the simulation configuration

```r
cfg <- COMETConfig(
  days = 20,
  can_start = 1000,
  seed = 101,
  desired = "random",
  include_matches = FALSE,
  return_params = FALSE
)
```

### Step 2: Define the allocation policy

```r
cas_params <- list(
  match_alg = match_cas,
  wl_model = "CAS23",
  post_tx_model = "CAS23",
  wl_weight = 0.25,
  wl_cap = 365,
  post_tx_weight = 0.25,
  post_tx_cap = 1826,
  bio_weight = 0.15,
  peds_weight = 0.20,
  pld_weight = 0.05,
  efficiency_weight = 0.10,
  checks = TRUE
)

cas <- CASPolicy(
  name = "CAS baseline",
  params = cas_params
)
```

The CAS policy constructor fills omitted required keys with `NA`. The matching functions use these values to apply their component-weight defaults, such as splitting biological weight across ABO, height, and CPRA and splitting efficiency weight across cost and distance. Supply explicit values if you intend to override those defaults. Always set `match_alg` and `checks` explicitly: automatic filling is not a substitute for meaningful parameter values.

### Step 3: Create and execute the simulator

```r
sim <- COMETSimulator(config = cfg, policy = cas)

validateConfig(cfg)
validatePolicy(cas)
validateSimulator(sim)

result <- run(sim)
```

`run(sim)` returns a `COMETResult`, not an updated simulator. Use the result object for analysis.

### Step 4: Explore the results

```r
summary(result)
metrics(result)

raw <- getData(result)
names(raw)

head(raw$all_candidates)
head(raw$all_donors)
head(raw$current_candidates)
head(raw$recipient_database)

getTiming(result)
getDecisionLog(result)
```


## 4. Run repeated experiments

A single simulation is stochastic. Use multiple seeds to measure variation across runs.

```r
seeds <- c(101, 102, 103)

exp <- COMETExperiment(
  simulator = sim,
  n_runs = length(seeds),
  seeds = seeds,
  parallel = FALSE
)

exp_result <- runExperiment(exp)

summary(exp_result)
experimentMetrics(exp_result)
getSeeds(exp_result)
getResultTable(exp_result)
```

`runExperiment()` returns a `COMETExperimentResult`. The experiment replaces the base configuration's seed for each run.

### Seed options

- `seeds = NULL`: generate seeds using the current random state.
- `seeds = 123`: use one master seed to deterministically generate run seeds.
- `seeds = c(101, 102, 103)`: use the supplied seeds directly; the vector must have length `n_runs` (for multiple runs).

For exact repeatability, retain the resolved seeds from `getSeeds(exp_result)`, along with the configuration, policy, package revision, and R environment.

### Parallel execution

Each independent simulation can run in its own R worker:

```r
parallel_exp <- COMETExperiment(
  simulator = sim,
  n_runs = length(seeds),
  seeds = seeds,
  parallel = TRUE,
  workers = 2
)

parallel_result <- runExperiment(parallel_exp)
experimentMetrics(parallel_result)
```

Parallel runs use `future` and `future.apply` with a multisession plan. The implementation limits workers to the requested count, the number of runs, and the available cores. Start with a small worker count to avoid excessive memory usage; parallel execution is not necessarily faster for small experiments.


