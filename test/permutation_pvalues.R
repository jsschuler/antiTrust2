suppressPackageStartupMessages({
  script_arg <- grep("^--file=", commandArgs(), value = TRUE)
  repo_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg))))
  source(file.path(repo_root, "analysisFunctions.R"))
})

# All ties must give p=1, including an observed statistic of zero.
for (value in c(0, 2, -2)) {
  p <- perm_pvals(value, rep(value, 100))
  stopifnot(p$p_plus1 == 1, p$p_rank == 1, p$p_floor == "= 1.000")
}

# Absolute differences count both tails and include ties at either sign.
p <- perm_pvals(2, c(-3, -2, -1, 0, 1, 2, 3))
stopifnot(p$p_plus1 == 5 / 8, p$p_rank == 5 / 8,
          identical(p, perm_pvals(-2, c(-3, -2, -1, 0, 1, 2, 3))))

# No exceedances give the attainable Monte Carlo minimum, never zero.
p <- perm_pvals(2, rep(0, 1000))
stopifnot(p$p_approx == 0, p$p_plus1 == 1 / 1001,
          p$p_rank == 1 / 1001, p$p_floor == "< 0.001")

# The audited 14/500 exceedances must report 15/501, not 14/500.
row <- effectRow("audited example", 2, c(rep(3, 14), rep(0, 486)))
stopifnot(row$p_approx == 14 / 500, row$p_plus1 == 15 / 501,
          row$p_rank == 15 / 501, row$p_report == "= 0.030")

# Diagram rounding must not erase small values or affect the exact report.
stopifnot(identical(formatPlotP(c(0.0009, 0.001, 0.0096)),
                    c("< 0.001", "= 0.001", "= 0.010")))
reportDir <- tempfile("pvalue-report-")
dir.create(reportDir)
report <- writePValueReport(row, reportDir, printReport = FALSE)
stopifnot(report$n_extreme == 14, report$exact_fraction == "15/501",
          isTRUE(all.equal(as.numeric(report$p_value), 15 / 501, tolerance = .Machine$double.eps)),
          report$plot_label == "p = 0.030")
legacy <- row[, setdiff(names(row), "n_extreme")]
stopifnot(isTRUE(all.equal(report, writePValueReport(legacy, reportDir, printReport = FALSE))))
stopifnot(file.exists(file.path(reportDir, "p_value_report.txt")),
          file.exists(file.path(reportDir, "p_value_report.csv")))
unlink(reportDir, recursive = TRUE)

cat("Passed: permutation ties, both tails, zero exceedances, rounded labels and exact reports.\n")
