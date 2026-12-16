# BrainGnomes

![BrainGnomes: a team of distinct gnomes handing off brain models and
working at parallel processing
stations.](reference/figures/braingnomes-header.png)

BrainGnomes is an R package for configuring, submitting, and monitoring
reproducible fMRI workflows on high-performance computing (HPC) systems.
It coordinates containerized neuroimaging tools and scheduler jobs from
one project configuration, while retaining logs and job-tracking
information for each run.

The package supports the parts of a workflow that you need: optional
Flywheel synchronization, DICOM-to-BIDS conversion with HeuDiConv,
MRIQC, fMRIPrep, ICA-AROMA, postprocessing, and ROI
time-series/connectivity extraction. By default, preprocessing waits for
all conversions and one successful BIDS validation. Use
[`run_bids_validation()`](https://hallquistlab.github.io/BrainGnomes/reference/run_bids_validation.md)
for standalone validation. You can begin with raw DICOMs or use it only
for later steps when BIDS or fMRIPrep outputs already exist.

## Is BrainGnomes a good fit?

BrainGnomes is designed for studies run on an HPC cluster with a SLURM
or TORQUE scheduler and containerized imaging software. It is especially
useful when a project needs repeatable per-subject processing,
configured resource requests, dependency-aware job submission, and a
clear record of what completed or failed.

Installing and loading the R package does not require a cluster.
Scheduler and container requirements apply when you submit pipeline
stages. Requirements are stage-specific:

| Capability or stage | Additional requirements |
|----|----|
| Configuration inspection, BIDS filename helpers, status tables, and native image helpers | R 4.1 or later and the R dependencies installed with BrainGnomes; no scheduler or container |
| Any scheduled pipeline stage | SLURM or TORQUE/PBS, Bash, shared readable/writable project storage, and site-specific scheduler settings |
| Flywheel synchronization | Flywheel CLI (`flyw` or legacy `fw`), `base64` and account access |
| DICOM-to-BIDS conversion | Singularity-compatible HeuDiConv image, source DICOMs, and a study-specific Python heuristic |
| BIDS validation | BIDS validator executable for combined runs and standalone checks |
| MRIQC | Singularity-compatible MRIQC image |
| fMRIPrep | Singularity-compatible fMRIPrep image, BIDS inputs, TemplateFlow cache, and a FreeSurfer license |
| ICA-AROMA | Singularity-compatible fMRIPost-AROMA image |
| Postprocessing | Singularity-compatible FSL image; Python 3 with `nibabel`, `nilearn`, and `templateflow` when template-mask resampling is used |
| ROI extraction | Postprocessed BOLD inputs and compatible atlas/mask NIfTI files; direct [`extract_rois()`](https://hallquistlab.github.io/BrainGnomes/reference/extract_rois.md) calls can run locally, while project-managed extraction uses the scheduler |
| QC inventory and TSV/RDS export | Existing project records; no scheduler or container |
| Interactive QC dashboard | Quarto \>= 1.4 and optional R packages `reactable`, `plotly`, `htmltools`, `htmlwidgets`, `knitr`, and `rmarkdown` |

BrainGnomes scripts invoke `singularity`; an Apptainer installation is
suitable when it provides that compatibility command.

See the
[Quickstart](https://hallquistlab.github.io/BrainGnomes/articles/braingnomes_quickstart.html)
for the full configuration workflow, or start with [Local onboarding and
prerequisites](https://hallquistlab.github.io/BrainGnomes/articles/local_onboarding.html)
to inspect a miniature configuration and run examples without a cluster.

## Installation

BrainGnomes is installed from GitHub. In R:

``` r

install.packages("remotes")  # once, if needed
remotes::install_github("HallquistLab/BrainGnomes")

library(BrainGnomes)
```

GitHub installation compiles the native C++ helpers, so your R
installation needs a working C++ build toolchain.

### Install a specific release

To install a particular tagged release rather than the latest
development version, supply its tag with `ref`. For example:

``` r

remotes::install_github("HallquistLab/BrainGnomes", ref = "1.1")
```

See the [available
tags](https://github.com/HallquistLab/BrainGnomes/tags) to choose an
available tag.

### Upgrading from the former 1.01 release

R compares version numbers numerically, so it treats the old `1.01` and
the new `1.1` as equal. If your installed package reports `1.01`, force
a reinstall and check the literal version in the package description.

``` r

remotes::install_github("HallquistLab/BrainGnomes", ref = "1.1", force = TRUE)
packageDescription("BrainGnomes", fields = "Version")  # "1.1"
```

### Use the command-line interface

On Linux or macOS, add the installed package directory to your shell’s
`PATH` after installation. Run this in Bash, using the same R
installation and library as your R session:

``` bash
export PATH="$(Rscript -e 'cat(find.package("BrainGnomes"))'):$PATH"
BrainGnomes --help
```

Add the `export` line to `~/.bashrc` to retain it in future Bash
sessions. You can also run the installed entry point from R without
changing `PATH`:

``` r

system2(file.path(R.home("bin"), "Rscript"),
  shQuote(c(system.file("BrainGnomes", package = "BrainGnomes"), "--help")))
```

### Temporary storage on clusters

When node `/tmp` is small, choose a writable, executable scratch
filesystem with enough space for concurrent runs. Set `TMPDIR`
**before** starting R, Rscript or the BrainGnomes CLI. R creates its
session directory at startup and requires a path without spaces. Replace
the example base with your site’s scratch path.

``` bash
export TMPDIR="/scratch/$USER/braingnomes-submit"
mkdir -p -m 700 "$TMPDIR" || exit 1
Rscript -e 'cat(tempdir(), "\n")'
```

For scheduled project jobs, use an absolute `metadata.scratch_directory`
without spaces. Each worker and array task creates its own `TMPDIR`
under `<scratch_directory>/worker_tmp` before starting R. With a
missing, relative or whitespace-containing scratch path, the wrapper
leaves the scheduler’s environment in place. In that case, arrange for a
suitable `TMPDIR` on each compute node too.

Containers get a separate private directory per launch. The default base
is `<scratch_directory>/container_tmp`. Set
`compute_environment.container_tmp_directory` to select another writable
absolute path available on both submission and compute hosts. Keep the
short mount `compute_environment.container_tmp_mount` at `/ctmp` so
Python can create Unix sockets even when host paths are long. Successful
runs remove their private directories. Inspect retained directories
after failures or interruptions before reclaiming space.

On some NFS mounts Python multiprocessing can report a busy file or a
nonempty directory at shutdown even when the process exits successfully.
If you see these tracebacks, test an adequately sized node-local scratch
volume for container temporary files. Check quotas and concurrent usage
first. Memory-backed filesystems such as `/dev/shm` consume RAM.

## Typical workflow

Start with the R workflow below. Set up a project once, run it directly,
inspect progress while work is active, and diagnose only when a failure
needs investigation.

``` r

library(BrainGnomes)

scfg <- setup_project()
run <- run_project(scfg)
status <- inspect_project(scfg)

# Only when a run needs investigation:
diagnose_project(scfg)
```

Guided setup starts with **what you already have**: DICOMs still on
Flywheel, local DICOMs, a BIDS dataset, or existing fMRIPrep outputs. It
previews the route, skips completed upstream steps, and asks about
optional downstream work. Existing inputs must be readable; Flywheel
download and conversion destinations may be empty or not yet exist.
Existing fMRIPrep inputs also need their corresponding BIDS dataset for
subject/session discovery.

The menu also offers read-only inspection of an existing project and
custom stage-by-stage setup. To preselect an entry point, use
`setup_project(starting_point = "bids")`. Configured projects retain
their selections unless you explicitly choose a different starting
point; use
[`edit_project()`](https://hallquistlab.github.io/BrainGnomes/reference/edit_project.md)
for individual changes. Empty projects created with headless setup
receive the starting-point menu when you open guided setup later.

For automation or a headless starting configuration, provide the project
name and directory explicitly. This creates the standard directories,
writes `project_config.yaml`, and leaves processing stages disabled
until configured:

``` r

scfg <- setup_project(
  project_name = "my_study",
  project_directory = "/project/my_study",
  interactive = FALSE
)
```

The equivalent command-line entry point is
`BrainGnomes init my_study /project/my_study`.

To reuse settings, add `template = existing_project` (a configuration
object, YAML file, or project directory), or CLI
`--template=/project/old/project_config.yaml`. Enabled stages and
processing settings are inherited. Project-owned directories move to the
new root; outputs, logs, scratch space, and tracking are isolated.
External input directories and resource files (containers, atlases,
licenses, and shared TemplateFlow caches) remain shared. To
intentionally reuse the original destinations and database, set
`reuse_template_paths = TRUE` or `--reuse-template-paths`.

For later sessions, pass the project directory or configuration YAML
directly:

``` r

run <- run_project("/project/my_study")
```

Explicit arguments always take precedence over interactive prompts. For
example, `run_project(scfg, dry_run = TRUE)` lets you choose stages
interactively without submitting jobs; only unspecified decisions are
prompted for.

All project lifecycle helpers accept a configuration object,
configuration YAML, or project directory. When the current working
directory is the project root, omit the project input entirely:

``` r

setwd("/project/my_study")
run <- run_project()
inspect_project()
diagnose_project()  # guided browser in an interactive R session
```

Use
[`load_project()`](https://hallquistlab.github.io/BrainGnomes/reference/load_project.md)
when you want to inspect or modify the configuration object itself; it
accepts the same inputs and also defaults to the current directory.

The command-line interface preserves the same workflow. The shorter
`init` and `run` command names are also accepted.

``` bash
# Fully guided setup (prompts for the project name and directory):
BrainGnomes setup_project

# Prompt-free setup for scripts and automation:
BrainGnomes setup_project my_study /project/my_study
BrainGnomes run_project /project/my_study
BrainGnomes status /project/my_study

# Only when a run needs investigation:
BrainGnomes diagnose /project/my_study --interactive
```

All project CLI commands also default to the current working directory.
For an existing project, that directory must contain
`project_config.yaml`; BrainGnomes does not search parent directories.
Options are unchanged when the path is omitted:

``` bash
cd /project/my_study
BrainGnomes run --steps=fmriprep --dry-run
BrainGnomes status
BrainGnomes diagnose --interactive
BrainGnomes config validate --steps=fmriprep --format=json
```

To create a project in the current directory without prompts, use
`BrainGnomes init my_study`. Omit the project name to open guided setup.
Replacing an existing configuration requires `--overwrite`. Pass an
explicit directory or configuration YAML to work elsewhere. Saved plans
always need an explicit path: `BrainGnomes run run.yaml`.

### Optional inspection and automation tools

None of the following is a prerequisite for
[`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md):

- **Config**
  ([`validate_project_config()`](https://hallquistlab.github.io/BrainGnomes/reference/validate_project_config.md)
  or `BrainGnomes config`) provides a non-interactive way to show,
  validate, or edit YAML. It is useful in scripts, CI, and configuration
  review. Direct runs retain their existing selected-stage checks.
- **Doctor**
  ([`doctor_project()`](https://hallquistlab.github.io/BrainGnomes/reference/doctor_project.md)
  or `BrainGnomes doctor`) performs a broader, non-mutating
  submission-host preflight. It is valuable on a new cluster, after
  modules, containers, or storage have changed, or before an expensive
  run when an up-front environment report is desirable.
- **Plan**
  ([`plan_project()`](https://hallquistlab.github.io/BrainGnomes/reference/plan_project.md)
  or `BrainGnomes plan`) exposes the stages, streams, known
  subject/session scope, resources, dependencies, and implicit setup
  work for a request. It is useful for review, persistence, and
  automated approval workflows. A plan is not a pre-rendered scheduler
  job list. When Flywheel may add data, it says that scope is deferred
  and the run records the subjects and sessions found after
  synchronization.
  [`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md)
  resolves this same request model internally, so users do not need to
  create or submit a plan first.

For example, an optional review-and-submit workflow is:

``` r

validation <- validate_project_config(scfg)
preflight <- doctor_project(scfg)
plan <- plan_project(scfg, steps = "all")
write_project_plan(plan, "run.yaml")
run <- submit_project_plan(plan)
```

To preview the direct workflow without creating folders, changing
permissions, or submitting jobs:

``` r

preview <- run_project(scfg, steps = "all", dry_run = TRUE)
preview$preview$work
```

Dry runs now return a `bg_project_plan`, not `TRUE`. The preview shows
concrete subjects/sessions, stages/streams, input and output locations,
log directories, dependencies, resources, and whether existing
completion markers would skip work. `force = TRUE` shows that work as
included. Console output is bounded; the returned table and JSON retain
every row. These are work-unit counts, not an exact scheduler job list
or a runtime/cost estimate: setup reuse and postprocessing job expansion
are decided later, and Flywheel scope can remain unknown until
synchronization.

Plans, direct dry runs, and submission use the same checks for the
selected stages and streams. Missing licenses and invalid resource
settings fail before project files are written or jobs submitted;
unrelated stages and streams do not block the selection. Inspect these
checks with `validate_project_config(scfg, steps = "fmriprep")` or
`BrainGnomes config validate /project/my_study --steps=fmriprep --format=json`.
Configured future output directories can remain absent during previews.
Saved plans are revalidated when submitted. `allow_invalid = TRUE` is
only for exploratory plans, whose validation failures are retained in
the result.

CLI machine output is one JSON document on **stdout**; progress,
warnings, errors, and requested log tails go to **stderr**. Do not merge
the two streams when parsing JSON. For example:

``` sh
BrainGnomes run_project /project/my_study --steps=all --dry-run --format=json > preview.json
```

JSON runs require explicit `--steps` (or a saved plan) to avoid
interactive prompts. `status --watch` and `diagnose --interactive` are
table-only; poll `status --format=json` for individual machine-readable
snapshots. Invalid formats are rejected before work starts. Usage errors
exit with status 2; execution errors exit with status 1 and empty
stdout. Validation/doctor reports can return a valid JSON result with
status 1 when their checks fail.

### Optional run operations

Every submitted run records a provenance bundle beneath
`<log_directory>/runs/<run_id>/`. It contains the exact configuration
and resolved subject scope plus a JSON record of the request, resources,
dependencies, BrainGnomes/R/platform versions, submission host,
scheduler, and checksummed containers and other execution-driving files.
Read it with `get_run_provenance(scfg, run$run_id)` or
`BrainGnomes provenance <project>`. Before jobs are submitted,
[`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md)
reports when it is finding subjects and saving this run record. The
first use of a large container in a project can take a minute because
BrainGnomes reads the complete file to identify the exact copy used;
later runs reuse the project’s saved result while the file is unchanged.

The run record distinguishes intended work from work actually sent to
the scheduler. Immediately before each managed `sbatch` or `qsub`
submission, BrainGnomes writes an immutable job manifest beneath
`<log_directory>/runs/<run_id>/jobs/`. It records the stage,
subject/session, resources, dependencies, command, relevant environment,
logs, and checksums of the scripts, configuration, containers, and other
files that control that job. When the scheduler starts the job, a
runtime receipt records the compute host and verifies those checksums. A
missing or changed manifest or execution-driving file stops the job with
a pointer to its receipt. These paths also appear in
`inspect_project(scfg)$jobs` and the run provenance.

Workers bind the scheduler ID and record `STARTED` directly in
`job_tracking` in one SQLite transaction before launching the payload
(after verifying runtime checksums outside the database lock). Status
updates and the final exit code commit directly to SQLite, so readers
can see them without a running controller. For a busy or locked
database, each operation waits up to 250 ms for a lock. Between attempts
the worker sleeps for a random duration from zero to 0.5 seconds,
doubling the upper bound to a maximum of four seconds (clamped to the
remaining budget). Each update has a retry budget of 40 seconds and at
most 40 attempts. Signal handlers cap database retries at five seconds.
Scheduler termination can still interrupt the reporter. Set
`BG_SQLITE_RETRY_SECONDS` to a smaller value to shorten the worker
budget.

If delivery or bootstrap fails, the worker tries to save one emergency
JSON file per failed update under `<sqlite_db>.fallback/`. Tracking
failures leave the payload’s exit code intact. Inspection and read-only
status queries show committed rows and warn about pending updates. Live
preflight reconciles matching work. To reconcile the whole project, run
`reconcile_project_jobs(scfg, dry_run = FALSE)`. Reconciliation removes
files after commit and keeps the directory available for concurrent
writers. Bootstrap diagnostics are retained beside the job manifest.

Scheduler repairs check the observed execution and restart before
applying changes. A postprocessing sentinel owns the aggregate outcome
independently of the controller’s exit code. Conflicting results from
the same execution appear as `STATUS_CONFLICT`. If both delivery paths
fail, SQLite may lag until scheduler and output checks establish the
outcome.

### Check DICOM identities and repeated T1w scans

On a compute node with Singularity or Apptainer, run the check before
submitting a cohort. It uses the project’s HeuDiConv image, grouping
options, subject and session selection, and Python heuristic. It submits
no jobs.

``` r

report <- preflight_dicoms("my_project", mode = "full")
subset(report, status != "ok",
       select = c(sub_id, ses_id, status, issue, line, series, t1w_series))
```

Full mode examines every selected raw directory, including previously
converted inputs. Many slices or series sharing a study UID are normal.
A `duplicate_study_session` means distinct analyzed groups resolved to
the same HeuDiConv identity. Other blocking findings include no usable
series, exceptions in the heuristic, no mapped outputs, and multiple
mappings to one output. The report includes the heuristic line number
when available.

A **repeat T1w warning** lists candidate scanner series numbers,
including possible repeats that the heuristic silently discarded.
Compare the scans and the heuristic before choosing what to keep. Two
intentional acquisitions can use distinct run labels. The check never
selects or deletes a scan. The name-based screen can miss unusual
protocol names or flag other sequences. Use `mode = "sample"` for a
provisional screen of up to 64 evenly spaced files per directory.
Archives can expand to many files. Sampling skips output mapping because
partial volumes can change the heuristic’s decisions.

To screen pending conversions automatically, set the following project
YAML option. The default is `"off"`.

``` yaml
bids_conversion:
  enable: true
  dicom_preflight: "full"
```

The `submit_subjects` controller runs on a compute node after any
Flywheel sync. It inspects one directory at a time. Increase the
top-level `submit_subjects.nhours` from its 30-minute default for large
cohorts. Dry runs and debug runs skip header inspection. Check the
controller log and the owner-only `runs/<run_id>/dicom-preflight.json`
under the configured log directory. Treat the paths in both the
standalone result and run report as sensitive.

Full-mode failures withhold the affected conversion. When downstream
work is requested the whole participant is withheld to avoid consuming
stale sessions. Other participants proceed. Sample findings and repeat
warnings alone do not block submission. Two actual input directories
resolving to the same configured subject and session are blocked in
either mode.

Use `inspect_project(scfg, run_id)$withheld` or
`BrainGnomes status /project/my_study --view=withheld` to see excluded
sessions and their issue codes. The overview counts affected
participants in `n_withheld`. A withheld session has no scheduler job.
The current project view follows subsequent conversion attempts, while
the original run retains its exclusions.
[`diagnose_project()`](https://hallquistlab.github.io/BrainGnomes/reference/diagnose_project.md)
includes the same table.

After correcting the inputs or heuristic, preview the original run with
`retry_project_run(scfg, run_id, include_withheld = TRUE)` or
`BrainGnomes retry /project/my_study --run=RUN_ID --include-withheld --dry-run`.
This adds unresolved exclusions to ordinary failed-job retries. It
repeats full screening and restores the affected downstream work. Check
the scope before submitting, especially if the run also had unrelated
job failures.

Existing BIDS data never automatically replaces a failed raw input. To
allow a matching existing session for specific participants, set
`bids_conversion.preflight_existing_bids: ["01", "02"]` with quoted
subject IDs. This requires the default `after_all` schedule with
downstream processing. The report records the existing directory.
Validation must pass before processing. Exact retries and duplicate
directory identities cannot use this fallback.

The check runs the trusted project heuristic against an empty output
directory. It cannot predict decisions based on existing BIDS files or
cached conversions, or detect failures during dcm2niix conversion.
Input, identity and anonymization overrides in extra CLI options are
unsupported.

### When should preprocessing start?

When a run combines DICOM conversion with MRIQC, fMRIPrep, ICA-AROMA,
postprocessing or ROI extraction, setup offers two choices. **Both
convert participants in parallel.** You can change the choice under BIDS
Conversion in
[`edit_project()`](https://hallquistlab.github.io/BrainGnomes/reference/edit_project.md)
and preview the schedule with `run_project(..., dry_run = TRUE)`.

| Choose | When preprocessing can start | Best suited to |
|----|----|----|
| `after_all` (default) | After all conversions finish and the combined BIDS dataset passes validation | New datasets and studies that need a consistent, validated view |
| `per_participant` | After that participant’s selected sessions succeed, while others may still be converting | Existing datasets where you maintain the shared metadata |

For example, to start preprocessing each participant as soon as
possible:

``` yaml
bids_conversion:
  enable: true
  preprocessing_start: per_participant
```

**After all conversions.** BrainGnomes converts in private directories,
excludes participants with failed sessions, merges the successful
outputs and validates the resulting snapshot once. A validation failure
stops all downstream work. Shared metadata conflicts, such as different
descriptions of the same task, require review. The run directory
contains `bids-generation.rds` with conversion attempts and
`publication.json` with eligible and excluded participants. A staged
conversion needs a matching publication marker before it can be reused
as a published input.

An excluded participant appears in the `withheld` view with the issue
`publication_rejected` even if their conversion job succeeded. Review
`publication.json` in the run directory, correct the cause and use
[`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md)
with the affected selection. A later publication decision supersedes the
earlier one in the project view. The `include_withheld` retry option
applies only to DICOM preflight exclusions.

**Per participant.** BrainGnomes writes directly to each participant’s
BIDS directory and leaves shared metadata alone. Prepare
`dataset_description.json` with `Name` and `BIDSVersion` first. Maintain
any `participants.tsv` and shared task descriptions yourself. Use a
heuristic that writes only the requested participant’s files. Sessions
for the same participant share a lock. A failed conversion blocks that
participant’s dependent jobs and may leave partial output. Other
participants can start even though the dataset is changing. BrainGnomes
checks the whole dataset once after conversion, including when a
conversion fails. Check `logs/runs/<run-id>/bids-validation.html` before
using results. Errors may be discovered after preprocessing starts.

BrainGnomes sets the conversion and fMRIPrep options for you. Both
schedules require an executable `compute_environment.bids_validator`,
even when you decline standalone validation. It must accept the dataset
path and `--outfile` and exit unsuccessfully on validation errors. Use
[`run_bids_validation()`](https://hallquistlab.github.io/BrainGnomes/reference/run_bids_validation.md)
for a separate check. The default schedule also needs Python 3.9 or
later with POSIX `fcntl` on submission and worker hosts.

**Upgrading an existing project.** Finish active runs before replacing
the package used by their workers. Combined runs now default to
`after_all`. Check your validator and Python setup, then preview the
selected workflow before submitting it. Conversion alone keeps its
dataset-wide write lock. Runs without conversion do not use this
setting.

The hidden sibling directory `.<bids-directory-name>.braingnomes/` must
be shared and on the same filesystem as the canonical BIDS directory.
Budget space for private conversions, changed files and directory
entries. Reader views and reusable stages share unchanged files through
hard links. Keep them through consumption and recovery. Switching to
direct conversion requires Python 3.9 or later and space to copy linked
files before editing them. The per-participant schedule copies only the
affected participant’s files. A restarted publisher replays an
interrupted swap before opening a new generation. Conflicting metadata
and symbolic links require review.

External dataset writers must take an exclusive `flock` on the sibling
directory’s `lock` file, respect an outstanding `publication.json`
journal and replace files by rename. In-place edits change active views
even under the lock. Use a separate root for such writers. For
multi-user datasets, provision the coordination directory and lock with
group access before submission.

For a Flywheel run, the initial plan and run record mark subject scope
as deferred. After synchronization succeeds, BrainGnomes saves
`scope-realization.json` with the subjects and sessions it found, then
creates the downstream job manifests. This permits new Flywheel data to
enter the run without treating the earlier plan as an exact job roster.

`inspect_project(scfg)` reports the current effective project state
across runs, using the newest attempt for each subject, stage, and
stream. Its `overview`, `active`, `reconciliation`, `stages`,
`subjects`, `subject_stages`, `runs`, `attempts`, `submissions`, and
`jobs` elements are ordinary data frames. Supply `subject_id` to focus
every view on one subject, or `run_id = "latest"`/an explicit ID to
restrict inspection to one submission. The default uses stored tracking
state and saved preflight evidence without contacting the scheduler;
`refresh = TRUE` adds a read-only scheduler comparison for jobs recorded
as queued or running.

Outstanding older attempts and dependency-blocked allocations remain
visible in `$active` until their termination is confirmed; newer
successful work cannot silently clear them. Successful cancellation
commands return `cancellation_requested` and leave tracking unchanged
until accounting confirms termination. Uncertain legacy states, missing
session scope, and inconsistent accepted bindings continue to block
relevant duplicate launches.

Every live
[`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md)
call also performs a scoped submission preflight before preparing
directories, fingerprinting containers, or submitting jobs. It reads
pending tracking metadata and batches accounting requests for relevant
active jobs. Confirmed failures and cancellations are repaired and
reported; active jobs and uncertain submissions block the request even
with `force = TRUE` or existing completion markers. For a terminated
worker with a missing exit record, recovery checks its sealed contract,
attempt-specific completion marker and stage outputs. Dry runs report
pending metadata without contacting the scheduler or repairing records.
[`doctor_project()`](https://hallquistlab.github.io/BrainGnomes/reference/doctor_project.md)
remains an optional, read-only review of configuration and the
submission environment.

Dependent Slurm jobs use `--kill-on-invalid-dep=yes` by default. If a
parent fails, Slurm can cancel an `afterok` child while an `afterany`
controller can still run. Set `--kill-on-invalid-dep=no` in `sched_args`
to manage cancellation yourself. BrainGnomes records that choice for new
submissions.

For a job stuck in `DependencyNeverSatisfied`, live preflight and
applied reconciliation can request cancellation after checking the
pending Slurm job against its tracked worker. An explicit opt-out, mixed
array states or missing identity evidence prevents automatic
cancellation. The retry gate stays closed until the scheduler confirms
termination.

With Flywheel synchronization, project checks run first and
subject/session checks are explicitly deferred. The controller checks
the discovered scope before submitting any subject jobs, including new
subjects or sessions. Its final report is saved with the run and exposed
as `submission_preflight` through
[`inspect_project()`](https://hallquistlab.github.io/BrainGnomes/reference/inspect_project.md)
and
[`get_run_provenance()`](https://hallquistlab.github.io/BrainGnomes/reference/get_run_provenance.md).
Saved reports describe the assessment at its recorded time; live
submission issues are reported separately.

``` r

subject_status <- inspect_project(scfg, subject_id = "540294")
active_status <- inspect_project(scfg, refresh = TRUE)
active_status$active
active_status$reconciliation
active_status$submission_preflight
get_run_provenance(scfg, run$run_id)$submission_preflight
```

Two recovery actions handle different evidence:

| Function | Use | Effect |
|----|----|----|
| [`reconcile_project_jobs()`](https://hallquistlab.github.io/BrainGnomes/reference/reconcile_project_jobs.md) | A known scheduler job has stale tracking status | Preview recovery. With `dry_run = FALSE`, request eligible Slurm cancellations and repair confirmed outcomes. |
| [`resolve_project_submission()`](https://hallquistlab.github.io/BrainGnomes/reference/resolve_project_submission.md) | Acceptance of one submission was never confirmed | Bind a confirmed allocation ID, or record evidence that the scheduler rejected the request. |

``` r

diagnosis <- diagnose_project(active_status, interactive = FALSE)
diagnosis$submission_issues
diagnosis$active_issues
diagnosis$submission_preflight

# Preview first. Applying the plan can cancel verified impossible dependencies.
reconcile_project_jobs(scfg)
reconcile_project_jobs(scfg, dry_run = FALSE)

# Only after confirming acceptance of this exact attempt:
contract_id <- "REPLACE_WITH_EXACT_CONTRACT_UUID"
resolve_project_submission(scfg, contract_id, scheduler_job_id = "12345")
```

Alternatively, only after authoritative confirmation that **no job was
accepted**, record rejection instead of binding an allocation:

``` r

resolve_project_submission(scfg, contract_id,
  rejection_reason = "Scheduler administrator confirmed rejection.")
```

Queue absence, elapsed time, and missing logs cannot establish
rejection. Scheduler completion alone also does not verify required
outputs. Keep `logs/runs` together with SQLite when backing up or moving
a project. Guided
[`diagnose_project()`](https://hallquistlab.github.io/BrainGnomes/reference/diagnose_project.md)
exposes submission issues and saved assessments before opening the
tracked-job browser; reviewing them makes no recovery changes.
[`resolve_project_submission()`](https://hallquistlab.github.io/BrainGnomes/reference/resolve_project_submission.md)
has no dry-run mode and updates one attempt immediately. A run-based
retry may not select an unbound attempt; after confirming rejection and
fixing the cause, repeat the intended
[`run_project()`](https://hallquistlab.github.io/BrainGnomes/reference/run_project.md)
request. See [Inspecting and Diagnosing Pipeline
Runs](https://hallquistlab.github.io/BrainGnomes/articles/diagnosing_pipeline.html)
for the recovery decision guide, deferred Flywheel reports, and handling
a blocked unattended submission. The same guide is available with
[`vignette("diagnosing_pipeline", package = "BrainGnomes")`](https://hallquistlab.github.io/BrainGnomes/articles/diagnosing_pipeline.md)
when vignettes are installed.

If work fails, first inspect the failed jobs and logs, correct the
underlying problem, and then preview the retry:

``` r

status <- inspect_project(scfg)
diagnosis <- diagnose_project(status, interactive = FALSE)
failed_logs <- find_run_logs(scfg, run$run_id, failed_only = TRUE)
retry_plan <- retry_project_run(scfg, run$run_id, dry_run = TRUE)

# This submits a new run; it does not change the original run.
retry_run <- retry_project_run(scfg, run$run_id, dry_run = FALSE)
```

In an interactive session, `diagnose_project(scfg)` starts with current
unresolved problems and carries each stage, subject, or run selection
forward until a specific job and its logs are reached. Skip directly to
a known subject or scheduler job when useful:

``` r

diagnose_project(scfg, subject_id = "540294")
diagnose_project(scfg, job_id = "66273010")
```

By default, retry includes jobs that failed or were cancelled. Set
`include_blocked = TRUE` only when the new run should also include
downstream jobs that could not start because an earlier job failed. The
new run records the source run ID in provenance. Retries retain exact
subject/session/stage/stream combinations, including after saving and
reloading a plan. Required setup jobs are shown separately; array or
sentinel failures retry their owning work unit. If only setup jobs
failed, include blocked work to recover its scope or start a direct run
with an explicit selection. Ambiguous legacy records or missing inputs
stop the retry instead of expanding it.

The CLI requires an explicit choice between a preview and action:

``` bash
# Replace this value with the run ID reported by BrainGnomes status.
run_id="REPLACE_WITH_RUN_ID"
BrainGnomes retry /project/my_study --run="$run_id" --dry-run
BrainGnomes retry /project/my_study --run="$run_id" --yes
```

Cancellation follows the same preview-first pattern and affects only
queued or running scheduler jobs; it does not delete project data or
outputs. BIDS validation remains independently schedulable with
[`run_bids_validation()`](https://hallquistlab.github.io/BrainGnomes/reference/run_bids_validation.md)
or `BrainGnomes validate-bids`. The
[Quickstart](https://hallquistlab.github.io/BrainGnomes/articles/braingnomes_quickstart.html)
shows the primary workflow and these optional tools.

## Study QC dashboard

Collect existing workflow records and diagnostic files into a study
snapshot:

``` r

qc <- collect_qc_inventory(scfg)
qc$inventory  # derivative availability and QC summaries
qc$workflow  # expected work and recorded execution states
write_qc_inventory(qc, "reports/qc-tables-snapshot-01")
render_qc_dashboard(qc, "reports/qc-dashboard-snapshot-01")
```

The Quarto dashboard includes searchable React tables, interactive
metric plots, regional coverage, and links to existing reports and logs.
Each output directory contains one snapshot; use a new directory to
refresh it. Collection does not change workflow state or make inclusion
decisions. See the [study QC
vignette](https://hallquistlab.github.io/BrainGnomes/articles/study_qc.html)
for dependencies and interpretation.

![Study QC dashboard showing synthetic
data](reference/figures/qc-dashboard.png)

Study QC dashboard showing synthetic data

## Documentation

The [package website](https://hallquistlab.github.io/BrainGnomes/)
includes function reference pages, release notes, and the following
guides:

- [BrainGnomes
  Quickstart](https://hallquistlab.github.io/BrainGnomes/articles/braingnomes_quickstart.html)
  — set up a project and run an end-to-end workflow.
- [Local onboarding and
  prerequisites](https://hallquistlab.github.io/BrainGnomes/articles/local_onboarding.html)
  — inspect an installed example configuration and run a first task
  without scheduler or container access.
- [Building Singularity containers for
  BrainGnomes](https://hallquistlab.github.io/BrainGnomes/articles/building_containers.html)
  — create the container images used by pipeline stages.
- [Postprocessing
  Walkthrough](https://hallquistlab.github.io/BrainGnomes/articles/postprocessing.html)
  — configure masking, smoothing, AROMA, filtering, scrubbing, intensity
  normalization, and confound regression.
- [Motion Quality Control and Framewise Displacement
  Summaries](https://hallquistlab.github.io/BrainGnomes/articles/motion_qc.html)
  — compare raw and filtered FD, summarize thresholds, export run-level
  QC decisions, and connect those decisions to scrubbing.
- [Extracting ROI Timeseries and
  Connectivity](https://hallquistlab.github.io/BrainGnomes/articles/extract_rois.html)
  — configure atlas/mask ROI extraction and connectivity outputs.
- [Diagnosing Pipeline
  Runs](https://hallquistlab.github.io/BrainGnomes/articles/diagnosing_pipeline.html)
  — triage project or subject status and investigate failures from
  job-tracking records and logs.
- [Portable derivative provenance and methods
  text](https://hallquistlab.github.io/BrainGnomes/articles/derivative_provenance.html)
  — inspect derivative sidecars, export their companions, and review
  generated methods and citations.
- [Study QC inventory and
  dashboard](https://hallquistlab.github.io/BrainGnomes/articles/study_qc.html)
  — collect existing QC evidence, export tables, and render study
  snapshots.
- [Run-wise Intensity
  Normalization](https://hallquistlab.github.io/BrainGnomes/articles/intensity_normalization.html)
  — understand the robust reference-core approach, targets, provenance,
  quality checks, and troubleshooting.

## Getting help and contributing

Please [open an
issue](https://github.com/HallquistLab/BrainGnomes/issues) for bugs,
questions, or feature requests. Contributions are welcome; see
[CONTRIBUTING.md](https://hallquistlab.github.io/BrainGnomes/CONTRIBUTING.md)
for the development workflow.
