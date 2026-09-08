#!/usr/bin/env Rscript

# Regression: a failed rerun must not promote the preceding same-name object.
root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "fit_provenance.R"))

# A provenance receipt must contain a verified commit SHA.  The old bootstrap
# driver accepted git's literal error token ("HEAD") when the staged directory
# was not a checkout, making a failed revision lookup appear valid.
stopifnot(grepl("^[0-9a-f]{40}$", git_commit_sha(root)))
fake_git <- tempfile("git-head-token-")
writeLines(c("#!/bin/sh", "printf 'HEAD\\n'", "exit 128"), fake_git)
Sys.chmod(fake_git, mode = "0755")
stopifnot(inherits(try(git_commit_sha(root, git_bin = fake_git), silent = TRUE), "try-error"))

scratch <- tempfile("fit-provenance-")
dir.create(scratch)
on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)
atomic_save_rds(list(schema_version = 1L, run_id = "test-full-run"),
                file.path(scratch, "analysis", "cache", "current_run.rds"))

candidate <- begin_candidate(scratch, "charr", "glmmTMB_W_dispersion")
saveRDS(list(old = TRUE), candidate$fit_path)
mark_candidate_succeeded(candidate, list(old = TRUE))
stopifnot(is_current_candidate(candidate))
stopifnot(identical(current_candidate_receipt(candidate)$run_id, "test-full-run"))

# This is the reported failure mode: an old healthy RDS exists before a rerun.
rerun <- begin_candidate(scratch, "charr", "glmmTMB_W_dispersion")
stopifnot(!file.exists(rerun$fit_path))
mark_candidate_failed(rerun, "forced failure")
stopifnot(!is_current_candidate(rerun))

# Even if a stale object is copied back, the failed current receipt blocks it.
saveRDS(list(old = TRUE), rerun$fit_path)
stopifnot(!is_current_candidate(rerun))
stopifnot(is.null(read_current_candidate(rerun)))
stopifnot(length(list.files(file.path(scratch, "analysis", "cache", "archive"), recursive = TRUE)) >= 1L)

cat("fit provenance forced-failure regression: PASS\n")
