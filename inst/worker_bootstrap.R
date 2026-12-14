#!/usr/bin/env Rscript
# Verify execution inputs once. Reuse this sealed entry point on wrapper exit
# so shell, R and arbitrary command payloads report their actual exit code.
source(Sys.getenv("BG_RUNTIME_LOADER"))
args <- commandArgs(trailingOnly = TRUE)
job <- Sys.getenv("BG_WORKER_JOB_ID")
if (!length(args)) {
  BrainGnomes:::record_job_runtime_receipt("", job, Sys.getenv("BG_JOB_MANIFEST"))
  BrainGnomes:::write_worker_status(job, "STARTED")
} else {
  stopifnot(length(args) == 2L)
  BrainGnomes:::write_worker_status(job, "EXIT", code = args[1L], signal = args[2L])
}
