# Inspect raw DICOM identities and heuristic mappings before conversion

Run on a node with access to the configured HeuDiConv image, scratch and
input data. Full mode runs HeuDiConv grouping and the project heuristic
against a fresh, empty output directory. It checks output templates
without running dcm2niix or writing to BIDS. Sample mode inspects up to
64 evenly spaced files per directory and skips volume-dependent mapping
checks. Warnings for possible repeat T1w scans require manual review.

## Usage

``` r
preflight_dicoms(input = getwd(), subject_filter = NULL, mode = "full")
```

## Arguments

- input:

  Project directory, YAML configuration path or project configuration.

- subject_filter:

  Optional subject IDs or data frame of sub_id and ses_id.

- mode:

  Either "full" (default) or "sample".

## Value

A data frame of selected raw inputs, analyzed group and series counts,
issue codes, heuristic line numbers (0 if unavailable), candidate T1w
scanner series numbers and status (ok, provisional, warning or
quarantine). Treat the input directory column as sensitive. No jobs are
submitted.

## Examples

``` r
if (FALSE) { # \dontrun{
  report <- preflight_dicoms("my_project", subject_filter = c("01", "02"))
  subset(report, status != "ok")
} # }
```
