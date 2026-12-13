#!/usr/bin/env Rscript
# Verify sealed inputs before invoking the payload, independently of the tracker.
source(Sys.getenv("BG_RUNTIME_LOADER"))
manifest <- Sys.getenv("BG_JOB_MANIFEST")
BrainGnomes:::record_job_runtime_receipt("", Sys.getenv("BG_WORKER_JOB_ID"), manifest)
