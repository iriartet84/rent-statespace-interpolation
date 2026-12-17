# Observed-rent RMSE report
write_evaluation_report <- function(file, scored, summary) {
  title <- paste("Observed-rent holdout", summary$year)
  pdf(file, width = 8, height = 7, title = title)
  on.exit(dev.off())
  par(mar = c(5, 5, 6, 2))
  limits <- range(c(scored$reference, scored$log_rent))
  col <- ifelse(scored$bracketed, "#2563A4", "#A64E24")
  plot(scored$reference, scored$log_rent, xlim = limits, ylim = limits, asp = 1,
       pch = 19, col = col, xlab = "Observed log rent relative",
       ylab = "Estimated log rent relative", main = title)
  abline(0, 1, col = "grey60", lty = 2)
  legend("topleft", c("Observed rents on both sides", "Missing an observed rent on one or both sides"),
         col = c("#2563A4", "#A64E24"), pch = 19, bty = "n", cex = 0.8)
  mtext(sprintf("RMSE %.4f  |  Bias %+.4f  |  95%% coverage %.0f%%", summary$rmse,
                summary$bias, 100 * summary$coverage), line = 2.4, cex = 0.88)
  bracketed_rmse <- if (summary$n_bracketed) {
    sprintf("  |  Bracketed RMSE %.4f", summary$rmse_bracketed)
  } else ""
  mtext(sprintf("%d observed cells  |  %d bracketed%s  |  Convergence code %d",
                summary$n, summary$n_bracketed, bracketed_rmse, summary$convergence),
        line = 1.1, cex = 0.8)
}
