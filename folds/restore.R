# Link the published random labels to the authorised DHS sample locally.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript folds/restore.R DHS_PROJECT_ROOT LOCAL_FOLD_DIRECTORY", call. = FALSE)
}
source_file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
labels_file <- file.path(dirname(normalizePath(source_file)), "randomisation.tsv")
plans <- read.delim(labels_file, colClasses = "character", check.names = FALSE)
root <- normalizePath(args[1], mustWork = TRUE)
out <- args[2]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(out)) stop("Unable to create the local fold directory.")
canon <- function(x) {
  x <- tolower(gsub("[^a-zA-Z0-9]", "", x))
  x[grepl("abuja|^fct", x)] <- "fct"
  x
}
for (i in seq_len(nrow(plans))) {
  year <- plans$year[i]
  candidates <- list.files(file.path(root, "data", "unpacked", year), pattern = "[.]sav$",
                           recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  path <- candidates[substr(toupper(basename(candidates)), 3, 4) == "KR"]
  if (length(path) != 1L) stop("Expected one KR file for ", year)
  meta <- names(haven::read_sav(path, n_max = 0))
  keep <- meta[tolower(meta) %in% c("v021", "v024")]
  if (length(keep) != 2L) stop("Design columns v021 and v024 are required.")
  sample <- haven::read_sav(path, col_select = tidyselect::all_of(keep))
  names(sample) <- tolower(names(sample))
  frame <- unique(data.frame(
    psu = paste(year, as.numeric(haven::zap_labels(sample$v021)), sep = ":"),
    zone = canon(as.character(haven::as_factor(sample$v024)))
  ))
  random_fold <- strsplit(plans$random_labels[i], "", fixed = TRUE)[[1]]
  if (length(random_fold) != nrow(frame)) stop("Sample frame size mismatch in ", year)
  rows <- sprintf('"%s","%s",%s', frame$psu, frame$zone, random_fold)
  staged <- tempfile(pattern = "folds-", tmpdir = out)
  writeBin(charToRaw(paste0(paste(c("psu,zone,fold", rows), collapse = "\n"), "\n")), staged)
  if (unname(tools::md5sum(staged)) != plans$assignment_md5[i]) {
    unlink(staged)
    stop("Original fold assignment could not be reproduced for ", year,
         ". Verify the source recode version and its original row order.")
  }
  target <- file.path(out, paste0("nuisance_folds_", year, ".csv"))
  if (file.exists(target)) {
    unlink(staged)
    if (unname(tools::md5sum(target)) != plans$assignment_md5[i]) {
      stop("A different fold file already exists at ", target)
    }
  } else if (!file.rename(staged, target)) {
    unlink(staged)
    stop("Unable to save ", target)
  }
  message("Verified original fold assignment for ", year)
}
