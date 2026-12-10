# Get started with SticsREval

`SticsREval` evaluates a candidate version of the STICS crop model and
compares it to a reference version. This vignette walks through the full
workflow, from a raw SMS repository to a browsable HTML dashboard.

The code below is not run when the vignette is built: it requires a
STICS executable, an SMS repository and the [Quarto
CLI](https://quarto.org).

``` r

library(SticsREval)
```

## Overview

The workflow has three stages, each handled by plain functions taking
explicit arguments:

1.  **Prepare the data**: build a STICS text workspace from the SMS
    repository with
    [`gen_workspace_from_sms()`](https://sticsrpacks.github.io/SticsREval/reference/gen_workspace_from_sms.md),
    then run each STICS version on it with
    [`run_simulations()`](https://sticsrpacks.github.io/SticsREval/reference/run_simulations.md).
    This produces RDS files of simulations and observations.
2.  **Evaluate**: compare the candidate version against the observations
    and the reference version with
    [`evaluate()`](https://sticsrpacks.github.io/SticsREval/reference/evaluate.md),
    and check water and nitrogen balances with
    [`balance_closure_test()`](https://sticsrpacks.github.io/SticsREval/reference/balance_closure_test.md).
3.  **Report**: render the exported results as an HTML dashboard with
    [`render_report()`](https://sticsrpacks.github.io/SticsREval/reference/render_report.md).

[`evaluate()`](https://sticsrpacks.github.io/SticsREval/reference/evaluate.md)
and
[`balance_closure_test()`](https://sticsrpacks.github.io/SticsREval/reference/balance_closure_test.md)
never run STICS themselves: they only read the RDS files produced by
[`run_simulations()`](https://sticsrpacks.github.io/SticsREval/reference/run_simulations.md).
Simulations can thus be computed once and evaluated many times.

## 1. Prepare the data

### Build the workspace

[`gen_workspace_from_sms()`](https://sticsrpacks.github.io/SticsREval/reference/gen_workspace_from_sms.md)
converts the SMS repository (XML input files) into a STICS text
workspace, with one folder per USM:

``` r

gen_workspace_from_sms(
  sms_path   = "/path/to/sms_repository",
  stics_path = "/path/to/stics_distribution",
  output_dir = "workspace/"
)
```

To restrict the workspace to some USMs, pass their names to `usms`. They
can be read from text files listing one USM per line with
[`read_usms_files()`](https://sticsrpacks.github.io/SticsREval/reference/read_usms_files.md):

``` r

usms <- read_usms_files(c("usms_wheat.txt", "usms_maize.txt"))

gen_workspace_from_sms(
  sms_path   = "/path/to/sms_repository",
  stics_path = "/path/to/stics_distribution",
  output_dir = "workspace/",
  usms       = usms
)
```

### Build the workspace from IDEStics

[`gen_workspace_from_idestics()`](https://sticsrpacks.github.io/SticsREval/reference/gen_workspace_from_idestics.md)
builds the same kind of workspace from data retrieved from the IDEStics
API. The USMs to generate and the STICS version they are extracted for
must be given, and the rotations they belong to are written to
`metadata.csv` in `output_dir`. This file can then be passed as
`metadata_file` to
[`run_simulations()`](https://sticsrpacks.github.io/SticsREval/reference/run_simulations.md):

``` r

gen_workspace_from_idestics(
  idestics_url  = "https://idestics.example.org",
  stics_path    = "/path/to/stics_distribution",
  output_dir    = "workspace/",
  stics_version = "11.0.0",
  usms          = usms
)
```

The IDEStics username and password are read from the `IDESTICS_USERNAME`
and `IDESTICS_PASSWORD` environment variables if they are set, for
instance in your user-level `~/.Renviron`. Otherwise, they are prompted
for in an interactive session.

### Run the simulations

Run the reference version once.
[`run_simulations()`](https://sticsrpacks.github.io/SticsREval/reference/run_simulations.md)
writes `simulations.rds` and `observations.rds` to `output_dir`:

``` r

run_simulations(
  stics_exe      = "/path/to/stics_reference",
  usms_workspace = "workspace/",
  metadata_file  = "metadata.csv",
  output_dir     = "reference/"
)
```

By default, the simulated variables are the observed ones. The balance
closure test needs additional, non-observed variables: use
[`get_var_from_obs()`](https://sticsrpacks.github.io/SticsREval/reference/get_var_from_obs.md)
to combine both sets into a single run of the candidate version.

``` r

balance_vars <- c(
  "init_H2O_balance", "final_H2O_balance",
  "init_plant_N_balance", "final_plant_N_balance",
  "init_soil_mineral_N_balance", "final_soil_mineral_N_balance",
  "init_soil_organic_N_balance", "final_soil_organic_N_balance",
  "init_soil_organic_C_balance", "final_soil_organic_C_balance"
)

obs <- SticsRFiles::get_obs("workspace/")
vars <- c(get_var_from_obs(obs), balance_vars)

run_simulations(
  stics_exe      = "/path/to/stics_candidate",
  usms_workspace = "workspace/",
  metadata_file  = "metadata.csv",
  output_dir     = "outputs/",
  vars           = vars
)
```

## 2. Evaluate

### Statistical evaluation

[`evaluate()`](https://sticsrpacks.github.io/SticsREval/reference/evaluate.md)
runs three evaluations of the candidate version:

- **global**: statistics over all species and USMs combined;
- **per species**: variables whose rRMSE deteriorates by more than
  `percentage` % compared to the reference are flagged;
- **per USM**: USMs where one or more variables are locally degraded
  compared to the reference are flagged.

``` r

evaluate(
  usms_workspace = "workspace/",
  sim_rds        = "outputs/simulations.rds",
  obs_rds        = "outputs/observations.rds",
  ref_sim_rds    = "reference/simulations.rds",
  output_dir     = "outputs/",
  percentage     = 5
)
```

Results (CSV files, and RDS files with the data of the degraded
variables) are written to `output_dir`, and a summary is printed to the
console. Without `ref_sim_rds`, the candidate version is evaluated
against observations only. Set `stop_on_failure = TRUE` to make
[`evaluate()`](https://sticsrpacks.github.io/SticsREval/reference/evaluate.md)
throw an error when an evaluation fails, e.g. in a CI pipeline.

#### Evaluation criteria

In the global and per-species evaluations, each variable gets a status
from the ratio (in %) of the rRMSE increase of the candidate version
over the reference version:

| Status     | Condition                                |
|------------|------------------------------------------|
| Critical   | ratio ≥ `percentage` %                   |
| Warning    | `tolerance` % \< ratio \< `percentage` % |
| Unchanged  | \|ratio\| ≤ `tolerance` %                |
| Improved   | ratio \< -`tolerance` %                  |
| Not tested | fewer than 10 observations               |

`tolerance` (default 1e-3 %) absorbs negligible differences, so that a
variable whose results did not change (e.g. after a refactoring) is
reported as unchanged rather than improved or deteriorated.

An evaluation fails if at least one variable is critical.

In the per-USM evaluation, the following ratio is computed for each
variable and USM:

``` math
\text{ratio} = 100 \times \frac{RMSE_{eval} - RMSE_{ref}}{RMSE_{species}}
```

where $`RMSE_{eval}`$ and $`RMSE_{ref}`$ are the RMSE of the candidate
and reference versions on this USM, and $`RMSE_{species}`$ is the RMSE
of the candidate version over the whole species. A USM fails if one
variable has a ratio above `ratio_threshold` (default 50 %), or if more
than `max_degraded_vars` (default 3) variables have a ratio above
`degraded_threshold` (default 20 %).

The per-USM evaluation has no minimum number of observations: a variable
is tested on a USM even with a single observation there. The only
restriction comes from the species level: a variable that is not tested
for a species (fewer than 10 observations over the whole species) is not
tested on any USM of that species either.

### Balance closure test

[`balance_closure_test()`](https://sticsrpacks.github.io/SticsREval/reference/balance_closure_test.md)
checks, for each USM, that the initial and final values of the water,
plant nitrogen, soil mineral nitrogen, soil organic nitrogen and soil
organic carbon balances differ by at most 1. It stops with an error
listing the USMs where they do not:

``` r

balance_closure_test(
  sim_rds    = "outputs/simulations.rds",
  output_dir = "outputs/"
)
```

## 3. Report

[`render_report()`](https://sticsrpacks.github.io/SticsREval/reference/render_report.md)
turns the files written by
[`evaluate()`](https://sticsrpacks.github.io/SticsREval/reference/evaluate.md)
into an HTML site, with a summary homepage, a global page and one page
per species:

``` r

render_report("outputs/")
```

It can also be triggered directly with `evaluate(..., report = TRUE)`.
The site links to its shared assets through relative paths, so keep it
intact when moving or sharing it.

### Plots outside the report

The plots of the report can also be built from the CSV files exported by
[`evaluate()`](https://sticsrpacks.github.io/SticsREval/reference/evaluate.md),
to explore the results interactively or include them in another
document.

[`plot_rrmse_comparison()`](https://sticsrpacks.github.io/SticsREval/reference/plot_rrmse_comparison.md)
plots the rRMSE of the candidate version against the reference version,
one point per variable, coloured by status:

``` r

comparison <- read.csv("outputs/csv/global_rrmse_comparison.csv")
plot_rrmse_comparison(comparison, percentage = 5)
```

[`overview_heatmap()`](https://sticsrpacks.github.io/SticsREval/reference/overview_heatmap.md)
shows the status of every variable for every species in a single
heatmap, as on the report’s homepage:

``` r

species_comparison <- read.csv("outputs/csv/species_rrmse_comparison.csv")
overview_heatmap(species_comparison)
```

[`usm_ratio_heatmap()`](https://sticsrpacks.github.io/SticsREval/reference/usm_ratio_heatmap.md)
shows, for one species, the ratio used by the USM test for each USM and
variable: (RMSE - reference RMSE) / RMSE of the species over all its
USMs, in %. Cells are coloured according to the `degraded_threshold` and
`ratio_threshold` arguments of
[`evaluate()`](https://sticsrpacks.github.io/SticsREval/reference/evaluate.md):

``` r

per_usm <- read.csv("outputs/csv/rRMSE_per_usm.csv")
species_stats <- read.csv("outputs/csv/species_stats.csv")

sp <- "wheat"
sp_usm <- per_usm[per_usm$species == sp, ]
key <- c("situation", "variable")
usm_ratio <- merge(
  sp_usm[sp_usm$group == "evaluated", c(key, "RMSE")],
  sp_usm[sp_usm$group == "reference", c(key, "RMSE", "n_obs")],
  by = key, suffixes = c("_eval", "_ref")
)
sp_eval <- species_stats[
  species_stats$species == sp & species_stats$group == "evaluated",
]
usm_ratio$RMSE_species <- sp_eval$RMSE[
  match(usm_ratio$variable, sp_eval$variable)
]
usm_ratio$ratio <- 100 * (usm_ratio$RMSE_eval - usm_ratio$RMSE_ref) /
  usm_ratio$RMSE_species
usm_ratio <- usm_ratio[is.finite(usm_ratio$ratio), ]

usm_ratio_heatmap(usm_ratio, degraded_threshold = 20, ratio_threshold = 50)
```

## Parallel execution

All workflow functions accept `parallel` and `cores` arguments:

``` r

evaluate(
  usms_workspace = "workspace/",
  sim_rds        = "outputs/simulations.rds",
  obs_rds        = "outputs/observations.rds",
  ref_sim_rds    = "reference/simulations.rds",
  output_dir     = "outputs/",
  parallel       = TRUE,
  cores          = 4
)
```
