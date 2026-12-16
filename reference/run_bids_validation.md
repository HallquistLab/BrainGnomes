# Run BIDS validation on the project BIDS directory

Submit validation independently for the configured BIDS dataset. Runs
combining conversion and preprocessing also use this function once. By
default validation must succeed before preprocessing starts. With
`preprocessing_start = "per_participant"` the report is informational.

## Usage

``` r
run_bids_validation(
  scfg = getwd(),
  outfile = NULL,
  wait_jobs = NULL,
  sequence_id = NULL
)
```

## Arguments

- scfg:

  A `bg_project_cfg` object, YAML configuration file, or project
  directory containing `project_config.yaml`. Defaults to the current
  working directory.

- outfile:

  The output HTML report path for bids-validator. Relative paths are
  written under `scfg$metadata$log_directory` (to avoid contaminating
  the BIDS dataset); absolute paths are used as provided. If `NULL`, the
  value stored in `scfg$bids_validation$outfile` is used.

- wait_jobs:

  Optional character vector of upstream scheduler job IDs that must
  complete before this validation job starts.

- sequence_id:

  Optional sequence ID used for job tracking. When omitted, BrainGnomes
  creates one so that the validation job still receives a job manifest
  and can be found as one tracked submission.

## Value

The job id returned by the scheduler.

## Examples

``` r
if (FALSE) { # \dontrun{
  run_bids_validation(study_config, outfile = "bids_validator_output.html")
} # }
```
