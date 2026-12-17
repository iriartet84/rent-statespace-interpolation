# Set the input frequency and series
model_frequency <- 12L
regions <- NULL
q_ind <- character() # Sale-price indicators
g_ind <- character() # Rent-gap indicators
regressors <- character() # Rent and GAM covariates
no_log <- character() # Rates in original units

read_rent_data <- function(input_file) {
  long <- read.csv(input_file, encoding = "UTF-8", check.names = FALSE,
                   colClasses = c(region = "character", series = "character"))
  names(long)[1] <- sub("^\ufeff", "", names(long)[1])
  prepare_rent_data(long, model_frequency, regions, q_ind, g_ind, regressors, no_log)
}

# Preserve UTF-8 kraj names in CSVs
write_rent_csv <- function(rows, file) {
  rows$region <- enc2utf8(rows$region)
  Encoding(rows$region) <- "unknown"
  write.csv(rows, file, row.names = FALSE, na = "")
}

# Estimate rents for the target year
if (sys.nframe() == 0L) {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
  root <- dirname(dirname(normalizePath(script, mustWork = TRUE)))
  source(file.path(root, "R", "rpackage_statespace.R"))

  args <- commandArgs(trailingOnly = TRUE)
  if (!length(args) || length(args) > 2L) {
    stop("Usage: Rscript R/run_ssrent.R input.csv [target_year]")
  }
  target <- if (length(args) == 2L) suppressWarnings(as.numeric(args[2])) else 2018L
  dat <- read_rent_data(args[1])
  res <- fit_target_year(dat, target)
  unbracketed <- sum(!res$rent_used & !res$bracketed)
  if (unbracketed) {
    warning(unbracketed, " missing rent cells have no observed rent on one or both sides.")
  }

  out <- file.path(root, "output")
  dir.create(out, showWarnings = FALSE)
  output_file <- file.path(out, paste0("rent_estimates_", target, ".csv"))
  write_rent_csv(res, output_file)
  message("Wrote ", output_file)
}
