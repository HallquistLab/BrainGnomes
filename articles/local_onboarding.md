# Local onboarding and prerequisites

## What works without a cluster?

BrainGnomes can be installed and loaded on an ordinary computer.
Configuration inspection, BIDS filename utilities, status-table
handling, and native image helpers do not submit jobs and do not require
SLURM, TORQUE/PBS, or a container runtime. Full project execution is
different:
[`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md)
coordinates HPC jobs and therefore requires a supported scheduler,
shared storage, and the external software for every selected stage.

This walkthrough is evaluated when the vignette is built. It provides a
first successful task without assuming access to study data or a
cluster.

``` r

library(BrainGnomes)
```

## Inspect the installed example configuration

The package includes a miniature YAML configuration whose stages are
disabled and whose paths are explicit placeholders. Load it with
`validate = FALSE` for inspection only; validation is deliberately
deferred because the placeholder paths do not exist.

``` r

example_config_file <- system.file(
  "extdata", "example_project_config.yaml",
  package = "BrainGnomes"
)
stopifnot(nzchar(example_config_file))

example_config <- load_project(example_config_file, validate = FALSE)
c(
  project_name = example_config$metadata$project_name,
  scheduler = example_config$compute_environment$scheduler
)
```

    ##      project_name         scheduler 
    ## "example_project"           "slurm"

``` r

stage_names <- c(
  "flywheel_sync", "bids_conversion", "mriqc", "fmriprep", "aroma",
  "postprocess", "extract_rois"
)
vapply(stage_names, function(stage) isTRUE(example_config[[stage]]$enable), logical(1))
```

    ##   flywheel_sync bids_conversion           mriqc        fmriprep           aroma 
    ##           FALSE           FALSE           FALSE           FALSE           FALSE 
    ##     postprocess    extract_rois 
    ##           FALSE           FALSE

Copy this file before adapting it:

``` r

file.copy(example_config_file, "project_config.yaml")
scfg <- load_project("project_config.yaml", validate = FALSE)
scfg <- edit_project(scfg)
```

Do not submit the unchanged example: its `/path/to/...` values are not
real. Interactive
[`setup_project()`](https://hallquistlab.github.io/BrainGnomes/reference/setup_project.md)
remains the recommended way to create a complete configuration because
it records only the stages and resources you choose.

## Exercise BIDS filename handling locally

These helpers operate on names and require neither image data nor
external software:

``` r

filenames <- c(
  "sub-01_task-rest_space-MNI152NLin6Asym_desc-preproc_bold.nii.gz",
  "sub-02_ses-A_task-nback_run-2_bold.nii.gz"
)
bids_info <- extract_bids_info(filenames, drop_unused = TRUE)
bids_info
```

    ##   subject session  task  run           space description suffix     ext
    ## 1      01    <NA>  rest <NA> MNI152NLin6Asym     preproc   bold .nii.gz
    ## 2      02       A nback    2            <NA>        <NA>   bold .nii.gz
    ##   directory
    ## 1         .
    ## 2         .

``` r

stopifnot(identical(construct_bids_filename(bids_info), filenames))
```

## Exercise a native image helper locally

[`image_quantile()`](https://hallquistlab.github.io/BrainGnomes/reference/image_quantile.md)
is compiled with the package but does not invoke a scheduler or
container. Here it reads a tiny synthetic NIfTI image:

``` r

image_file <- tempfile(fileext = ".nii.gz")
RNifti::writeNifti(
  RNifti::asNifti(array(1:27, dim = c(3, 3, 3))),
  image_file
)
image_quantile(image_file, quantiles = c(0.25, 0.5, 0.75))
```

    ## 25.00% 50.00% 75.00% 
    ##    7.5   14.0   20.5

``` r

unlink(image_file)
```

## Understand dry runs

Once a real configuration exists, a dry run validates accessible paths
and selected stage resources, resolves stream settings, and reports
planned subject/session work without submitting jobs:

``` r

preview <- run_project(
  "/real/project",
  steps = c("postprocess", "extract_rois"),
  dry_run = TRUE
)
preview$submission_preflight$blockers
preview$submission_preflight$scope_deferred
```

The same call accepts `project_config.yaml` or a loaded `bg_project_cfg`
object. If the project root is the current working directory, the first
argument can be omitted.

A dry run is submission-free, but it is not a substitute for
configuration: the selected stages still need real directories, inputs,
containers, and other required files so that validation can describe a
trustworthy plan.

Its submission preflight reads pending tracking metadata without
querying the scheduler, repairing records, or saving a preflight report
file. It can return a plan containing potential blockers, so a dry-run
preview is not proof of live readiness. When Flywheel synchronization
can add data, subject/session checks are explicitly deferred until the
dependent controller discovers the scope.

On a configured cluster, every live
[`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md)
repeats the relevant checks, reports automatic repairs of confirmed
failed/cancelled allocations, and stops on active jobs or uncertain
submissions. `force = TRUE` does not bypass these protections.
Inspection and diagnosis are read-only; explicit recovery uses the
exported
[`reconcile_project_jobs()`](https://hallquistlab.github.io/BrainGnomes/reference/reconcile_project_jobs.md)
and
[`resolve_project_submission()`](https://hallquistlab.github.io/BrainGnomes/reference/resolve_project_submission.md)
functions. The former previews accounting by default; the latter updates
one attempt immediately and requires confirmed acceptance or rejection
evidence. Neither should be run against the placeholder configuration
above. See [Inspecting and Diagnosing Pipeline
Runs](https://hallquistlab.github.io/BrainGnomes/articles/diagnosing_pipeline.md)
for the decision guide and safe recovery examples.

## Stage-specific prerequisites

| Stage | External runtime and inputs |
|----|----|
| Flywheel synchronization | Flywheel CLI (`flyw` or legacy `fw`) and account access |
| DICOM-to-BIDS conversion | HeuDiConv container, DICOM inputs, and Python heuristic |
| BIDS validation | An executable validator is required by default for conversion with downstream processing. Standalone checks are submitted separately through [`run_bids_validation()`](https://hallquistlab.github.io/BrainGnomes/reference/run_bids_validation.md) |
| MRIQC | MRIQC container |
| fMRIPrep | fMRIPrep container, BIDS inputs, TemplateFlow cache, and FreeSurfer license |
| ICA-AROMA | fMRIPost-AROMA container |
| Postprocessing | FSL container; Python with `nibabel`, `nilearn`, and `templateflow` when template masks must be resampled |
| ROI extraction | Postprocessed BOLD inputs and compatible atlas/mask NIfTI files |

Every project-managed stage additionally requires SLURM or TORQUE/PBS,
Bash, shared writable storage, and site-appropriate scheduler settings.
BrainGnomes batch scripts invoke `singularity`; Apptainer is suitable
when it supplies the compatible `singularity` command.
