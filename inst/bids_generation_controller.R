#!/usr/bin/env Rscript
# Scheduled after its dependencies settle. Read the submitter's frozen work units.
BrainGnomes:::run_generation_controller(readRDS(Sys.getenv("generation_plan")),
  Sys.getenv("generation_phase"))
