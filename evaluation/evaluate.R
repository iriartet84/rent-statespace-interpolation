script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
root <- dirname(dirname(normalizePath(script, mustWork = TRUE)))
source(file.path(root, "R", "rpackage_statespace.R"))
source(file.path(root, "R", "run_ssrent.R"))
source(file.path(root, "evaluation", "R", "evaluation_report.R"))

# Read the input and holdout year
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: Rscript estimate/evaluate.R input.csv holdout_year")
dat <- read_rent_data(args[1])
target <- suppressWarnings(as.numeric(args[2]))
k <- target_periods(dat, target)
rent <- seq_len(dat$N)

# Save observed rents and mask the holdout
reference <- as.vector(dat$Y[k, rent, drop = FALSE])
reference_se <- as.vector(dat$SR[k, , drop = FALSE])
if (!any(is.finite(reference))) stop("No observed rents in the holdout year.")
dat$Y[k, rent] <- NA_real_
dat$SR[k, ] <- NA_real_

# Refit and score the observed cells
res <- fit_target_year(dat, target)
res$reference <- reference
res$reference_se <- reference_se
res$error <- res$log_rent - res$reference
res$covered <- abs(res$error) <= qnorm(.975) * sqrt(res$sd^2 + res$reference_se^2)
scored <- res[is.finite(res$reference), , drop = FALSE]
rmse <- function(error) sqrt(mean(error^2))
summary <- data.frame(year = target, frequency = dat$freq, n = nrow(scored),
                      n_bracketed = sum(scored$bracketed), bias = mean(scored$error),
                      rmse = rmse(scored$error),
                      rmse_bracketed = if (any(scored$bracketed)) rmse(scored$error[scored$bracketed]) else NA_real_,
                      coverage = mean(scored$covered), convergence = res$convergence[1])

# Write the results and PDF
out <- file.path(root, "output")
dir.create(out, showWarnings = FALSE)
prefix <- file.path(out, paste0("holdout_", target))
write_rent_csv(res, paste0(prefix, "_detail.csv"))
write.csv(summary, paste0(prefix, "_summary.csv"), row.names = FALSE, na = "")
write_evaluation_report(paste0(prefix, ".pdf"), scored, summary)
message("Wrote the ", target, " holdout report and CSVs to ", out)
