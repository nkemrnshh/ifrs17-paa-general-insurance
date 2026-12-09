# Project 5, step 6: the claims development table that IFRS 17 asks insurers to disclose.
#
# IFRS 17 requires a table showing how the estimates of claims for each accident year have changed over
# time, reconciled to the carrying amount of the liability. A real insurer would use the estimates it
# actually booked. Here they are rebuilt: at each past year-end, the chain-ladder is refitted on the data
# that existed then (volume-weighted factors, tail 1.00 beyond the latest year), and the ultimate claims
# are re-estimated for every origin year. Year-ends 5 to 10 are shown, because earlier triangles are too
# short to estimate sensibly.
#
# Caution: with a tail of 1.00 beyond each shorter triangle, the early estimates assume no development after
# the latest observed year. That can understate them, so some of the development below is an effect of the
# method as well as of the claims.
#
# Also in this step: the development in each year (prior-year development), a rolling one-year-ahead back-test
# over five diagonals (the reserving project tested one), and the reconciliation of the claims figures to the
# liability for incurred claims.
#
# Run from the project folder:
#   setwd("path/to/your/project/folder")
#   source("scripts/06_claims_development.R")
# Needs the output files from steps 1 to 5. Output: output/step6_log.txt, four CSV tables, two PNG charts.

source("scripts/assumptions.R")
if (!dir.exists("output")) dir.create("output")
sink("output/step6_log.txt", split = TRUE)
options(scipen = 10)

tryCatch({
  for (f in c("output/01_setup.rds", "output/02_payments.rds", "output/03_lic.rds")) {
    if (!file.exists(f)) stop("Run the earlier steps first: ", f, " is missing.", call. = FALSE)
  }
  check_assumptions(A)
  S <- readRDS("output/01_setup.rds")
  P <- readRDS("output/02_payments.rds")
  L <- readRDS("output/03_lic.rds")
  if (!isTRUE(all.equal(S$A, A))) stop("scripts/assumptions.R has changed since step 1. Re-run steps 1 to 5.", call. = FALSE)
  x <- S$x
  n <- nrow(x)
  h <- A$claims_handling_ratio
  vmin <- 5
  vs <- vmin:n
  fmt <- function(v) format(round(v), big.mark = ",")

  # ---- the triangle as it stood at the end of year v, and a chain-ladder fit to it -------------------
  fit_at <- function(v) {
    tr <- x[1:v, 1:v]
    tr[!outer(1:v, 1:v, function(i, j) i + j <= v + 1)] <- NA
    f <- vapply(1:(v - 1), function(j) {
      ok <- !is.na(tr[, j + 1])
      sum(tr[ok, j + 1]) / sum(tr[ok, j])
    }, numeric(1))
    cdf <- rev(cumprod(rev(c(f, A$tail_factor))))
    dev_now <- v + 1 - (1:v)
    latest <- vapply(1:v, function(i) tr[i, dev_now[i]], numeric(1))
    list(f = f, dev_now = dev_now, latest = latest, ult = latest * cdf[dev_now])
  }
  fits <- lapply(vs, fit_at)
  names(fits) <- as.character(vs)
  U <- matrix(NA_real_, n, length(vs), dimnames = list(origin = 1:n, year_end = vs))
  for (v in vs) U[1:v, as.character(v)] <- fits[[as.character(v)]]$ult

  # ---- 1. Claims development table ---------------------------------------------------------------------
  cat("== 1. Estimate of ultimate claims for each origin year at each year-end (undiscounted, before handling costs) ==\n")
  fin <- fits[[as.character(n)]]
  tab <- data.frame(origin = 1:n, round(U), check.names = FALSE)
  names(tab) <- c("origin", paste0("end_year_", vs))
  tab$paid_to_date <- fin$latest
  tab$liability <- round(U[, as.character(n)] - fin$latest)
  print(tab, row.names = FALSE)
  write.csv(tab, "output/06_ultimate_estimates.csv", row.names = FALSE)
  cat("\nOrigin years not yet in the portfolio at a year-end are blank. Paid to date is the latest cumulative amount.\n")

  # ---- 2. Development in each year ---------------------------------------------------------------------
  cat("\n== 2. Prior-year development: how much the estimates for existing origin years changed in each year ==\n")
  dev_tab <- do.call(rbind, lapply(vs[-length(vs)], function(v) {
    cur <- U[1:v, as.character(v)]
    nxt <- U[1:v, as.character(v + 1)]
    data.frame(calendar_year = v + 1, opening_estimate = round(sum(cur)),
               development = round(sum(nxt - cur)), pct_of_opening = round(sum(nxt - cur) / sum(cur) * 100, 2))
  }))
  print(dev_tab, row.names = FALSE)
  write.csv(dev_tab, "output/06_development_by_year.csv", row.names = FALSE)
  cat("A positive figure means the estimates went up (adverse).",
      sum(dev_tab$development > 0), "of", nrow(dev_tab), "years were adverse.\n")

  # ---- 3. Rolling one-year-ahead back-test --------------------------------------------------------------
  cat("\n== 3. Rolling back-test: claims paid in the next year, actual against expected ==\n")
  bt <- do.call(rbind, lapply(vs[-length(vs)], function(v) {
    fv <- fits[[as.character(v)]]
    exp_inc <- fv$latest * (c(fv$f, A$tail_factor)[fv$dev_now] - 1)
    act_inc <- vapply(1:v, function(i) x[i, fv$dev_now[i] + 1] - x[i, fv$dev_now[i]], numeric(1))
    data.frame(valuation_year = v, test_year = v + 1, expected = round(sum(exp_inc)), actual = round(sum(act_inc)),
               actual_over_expected = round(sum(act_inc) / sum(exp_inc), 3))
  }))
  print(bt, row.names = FALSE)
  write.csv(bt, "output/06_rolling_backtest.csv", row.names = FALSE)
  pooled <- sum(bt$actual) / sum(bt$expected)
  cat("\nPooled over the five years:", round(pooled, 3), " range:", min(bt$actual_over_expected), "to",
      max(bt$actual_over_expected), "\n")
  cat("The reserving project tested only the last of these (", bt$actual_over_expected[nrow(bt)],
      "). Across five diagonals the picture is mixed, which is what one diagonal could not show.\n", sep = "")

  # ---- 4. Reconciliation to the liability for incurred claims -------------------------------------------
  cat("\n== 4. Reconciliation of the claims figures to the liability for incurred claims ==\n")
  und <- sum(S$reserve)
  rec <- data.frame(item = c("Undiscounted claims (liability column above)", "Claims handling costs",
                             "Undiscounted cash flows", "Effect of discounting", "Present value of cash flows",
                             "Risk adjustment for non-financial risk", "Liability for incurred claims"),
                    amount = round(c(und, und * h, und * (1 + h), P$pv_total - und * (1 + h), P$pv_total,
                                     L$ra, P$pv_total + L$ra)))
  print(rec, row.names = FALSE)

  # ---- 5. Checks ----------------------------------------------------------------------------------------------
  cat("\n== 5. Checks ==\n")
  cat("Latest estimates agree with step 1:", max(abs(U[, as.character(n)] - S$ult)) < 1e-6, "\n")
  cat("Estimates at year-end 9 total 45,028,357 (the reserving project's 9 x 9 fit):",
      abs(sum(U[1:(n - 1), as.character(n - 1)]) - 45028357) < 1, "\n")
  if (file.exists("output/05_results.rds")) {
    R5 <- readRDS("output/05_results.rds")
    cat("Year 10 actual / expected agrees with step 5:",
        abs(bt$actual_over_expected[nrow(bt)] - round(R5$paid9 / R5$exp_paid9, 3)) < 1e-9, "\n")
  }
  cat("Reconciliation ends at the step 3 liability:", abs(P$pv_total + L$ra - L$lic) < 1e-6, "\n")
  cat("Liability column adds up to the undiscounted reserve:", abs(sum(tab$liability) - und) < 5, "\n")

  # ---- 6. Charts ------------------------------------------------------------------------------------------------
  png("output/06_estimates_over_time.png", width = 1600, height = 1000, res = 150)
  ratio <- U / U[, as.character(n)]
  cols <- hcl.colors(n, "viridis")
  matplot(vs, t(ratio), type = "b", pch = 16, lty = 1, col = cols, ylim = range(ratio, na.rm = TRUE),
          xlab = "Year-end of the estimate", ylab = "Estimate as a share of the latest estimate",
          main = "How each origin year's ultimate estimate changed over time")
  abline(h = 1, lty = 2)
  legend("bottomright", legend = paste("Origin", 1:n), col = cols, pch = 16, lty = 1, ncol = 2, cex = 0.75)
  dev.off()

  png("output/06_development_and_backtest.png", width = 1800, height = 900, res = 150)
  par(mfrow = c(1, 2))
  bp <- barplot(dev_tab$pct_of_opening, names.arg = dev_tab$calendar_year, col = "grey70",
                ylim = c(min(0, min(dev_tab$pct_of_opening)) * 1.5, max(dev_tab$pct_of_opening) * 1.15),
                xlab = "Calendar year", ylab = "Development as % of the opening estimate",
                main = "Prior-year development (positive = adverse)")
  text(bp, dev_tab$pct_of_opening, labels = dev_tab$pct_of_opening, pos = ifelse(dev_tab$pct_of_opening >= 0, 3, 1), cex = 0.8)
  abline(h = 0)
  bp2 <- barplot(bt$actual_over_expected, names.arg = bt$test_year, col = "grey70", ylim = c(0, 1.4),
                 xlab = "Test year", ylab = "Actual / expected claims paid", main = "Rolling back-test")
  text(bp2, bt$actual_over_expected, labels = bt$actual_over_expected, pos = 3, cex = 0.8)
  abline(h = 1, lty = 2)
  dev.off()

  cat("\nDone. Please send output/step6_log.txt and the two PNG files in output/.\n")
}, error = function(err) {
  cat("\nERROR:", conditionMessage(err), "\n")
}, finally = {
  sink()
})
