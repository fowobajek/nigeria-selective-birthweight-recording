# Source this file in Positron. Each invocation writes to a new directory.
(function(repo) {
  project <- normalizePath(Sys.getenv("DHS_PROJECT_ROOT", dirname(repo)), mustWork = TRUE)
  sap <- file.path(project, "SAP", "priority_outcomes_review_2026-12-04")
  study <- "03_birthweight_selection"
  fold_dir <- file.path(sap, "refit_2026-12-05", "original_folds", study)
  fold_file <- file.path(fold_dir, "nuisance_folds_2008.csv")
  if (!file.exists(fold_file) || unname(tools::md5sum(fold_file)) != "7bb708fabdee299b990233306cb1da49") {
    stop("Expected the archived 2008 SAP 3 five-fold assignment at ", fold_file)
  }
  stamp <- paste(format(Sys.time(), "%Y%m%dT%H%M%S"), Sys.getpid(), sep = "_")
  batch <- file.path(sap, "output", paste0("sap3_2008_74strata_", stamp))
  if (dir.exists(batch) || !dir.create(batch, recursive = TRUE)) stop("Cannot create new run directory: ", batch)
  out <- file.path(batch, study)
  log <- file.path(batch, "2008_refit.log")
  code <- file.path(batch, "code")
  dir.create(code)
  if (!all(file.copy(list.files(file.path(repo, "analysis"), full.names = TRUE), code))) {
    stop("Could not save an analysis-code snapshot in ", code)
  }
  args <- c("--vanilla", file.path(code, paste0(study, ".R")), "--years=2008",
            "--mode=run", "--bootstrap=1000", "--spatial=true",
            paste0("--root=", project), paste0("--fold-source=", fold_dir), paste0("--output=", out))
  message("SAP 3, 2008 only. Starting 1,000 rescaled PSU bootstrap replicates.\nLog: ", log)
  status <- system2(file.path(R.home("bin"), "Rscript"), vapply(args, shQuote, character(1)),
                    env = c("DHS_SAP_TEST=0", paste0("DHS_SAP_COMMON=", shQuote(file.path(code, "common.R")))),
                    stdout = log, stderr = log)
  if (status != 0L) stop("2008 refit stopped. See ", log, call. = FALSE)
  strata <- read.csv(file.path(out, "stratum_psu_support.csv"))
  stopifnot(nrow(strata) == 74L, all(startsWith(strata$stratum, "2008:")), sum(strata$psus) == 886L)
  estimates <- read.csv(file.path(out, "selection_estimates_2008.csv"))
  coverage <- read.csv(file.path(out, "recording_prevalence.csv"))
  stopifnot(nrow(estimates) == 342L, nrow(coverage) == 38L, all(coverage$year == 2008L))
  print(estimates[estimates$term == "national:aipw", c("term", "estimate", "lower", "upper", "success_fraction", "inference_released")], row.names = FALSE)
  if (file.exists(file.path(out, "INFERENCE_HOLD.txt"))) message("Term-specific interval holds are listed in INFERENCE_HOLD.txt.")
  message("2008 results: ", out)
  invisible(out)
})(dirname(normalizePath(sys.frame(1)$ofile, mustWork = TRUE)))
