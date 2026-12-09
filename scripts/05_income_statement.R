# Project 5, step 5: the latest year's income statement and the roll-forward of both liabilities.
#
# The reporting year is the latest calendar year (year 10). Opening position = end of year 9, valued
# on the 9 x 9 triangle with the same rules (this is the same triangle that the reserving project
# used for its back-test). Closing position = end of year 10, from steps 2 to 4.
#
# Liability for incurred claims (LIC) roll-forward:
#   opening + claims incurred in the year (current service) + changes relating to past service
#   + insurance finance expense (unwinding of the discount) - claims and handling costs paid = closing
# Liability for remaining coverage (LRC) roll-forward: opening + premiums received - insurance revenue = closing.
#
# Simplifications: last year's premium equals this year's; current-year claims are shown on the closing
# discount basis, so the unwinding of the discount within the year is only calculated on the opening
# liability; the opening risk adjustment comes from a bootstrap of the 9 x 9 triangle; no investment income.
#
# Run from the project folder:
#   setwd("path/to/your/project/folder")
#   source("scripts/05_income_statement.R")
# Needs the output files from steps 1 to 4. Output: output/step5_log.txt, three CSV tables,
#   output/05_results.rds and two PNG charts.

if (!requireNamespace("ChainLadder", quietly = TRUE)) install.packages("ChainLadder")
library(ChainLadder)
source("scripts/assumptions.R")
if (!dir.exists("output")) dir.create("output")
sink("output/step5_log.txt", split = TRUE)
options(scipen = 10)

tryCatch({
  for (f in c("output/01_setup.rds", "output/02_payments.rds", "output/03_lic.rds", "output/04_lrc.rds")) {
    if (!file.exists(f)) stop("Run steps 1 to 4 first: ", f, " is missing.", call. = FALSE)
  }
  check_assumptions(A)
  S <- readRDS("output/01_setup.rds")
  P <- readRDS("output/02_payments.rds")
  L <- readRDS("output/03_lic.rds")
  Q <- readRDS("output/04_lrc.rds")
  if (!isTRUE(all.equal(S$A, A))) stop("scripts/assumptions.R has changed since step 1. Re-run steps 1 to 4.", call. = FALSE)
  x <- S$x
  n <- nrow(x)
  h <- A$claims_handling_ratio
  r <- A$discount_rate
  tau <- A$payment_timing
  kf <- (1 + r)^(1 - tau)            # growth from a payment date to the end of the year
  fmt <- function(v) format(round(v), big.mark = ",")

  # ---- valuation of the liability for incurred claims at a date ---------------------------------------
  valuation <- function(tri) {
    m <- nrow(tri)
    f <- vapply(1:(m - 1), function(j) {
      ok <- !is.na(tri[, j + 1])
      sum(tri[ok, j + 1]) / sum(tri[ok, j])
    }, numeric(1))
    cdf <- rev(cumprod(rev(c(f, A$tail_factor))))
    share_ext <- c(1 / cdf, 1)
    dev_now <- m + 1 - (1:m)
    latest <- vapply(1:m, function(i) tri[i, dev_now[i]], numeric(1))
    reserve <- latest * cdf[dev_now] - latest
    pay <- matrix(0, m, m)
    for (i in 1:m) {
      if (reserve[i] > 0) {
        d <- dev_now[i]
        for (j in (d + 1):(m + 1)) {
          pay[i, i + j - 1 - m] <- reserve[i] * (share_ext[j] - share_ext[j - 1]) / (1 - share_ext[d])
        }
      }
    }
    v <- (1 + r)^(-((0:(m - 1)) + tau))
    list(reserve = reserve, pay = pay, pv = as.vector(pay %*% v))
  }

  # ---- 1. Opening position: end of year 9 -------------------------------------------------------------
  cat("== 1. Opening position (end of year ", n - 1, ") ==\n", sep = "")
  train_full <- x
  for (i in 1:n) train_full[i, n + 1 - i] <- NA
  train <- train_full[1:(n - 1), 1:(n - 1)]
  V0 <- valuation(train)
  V1 <- valuation(x)
  cat("Undiscounted reserve on the 9 x 9 triangle:", fmt(sum(V0$reserve)),
      "(the reserving project's back-test fitted the same triangle: 16,663,812)\n")
  cat("Running the bootstrap on the 9 x 9 triangle for the opening risk adjustment...\n")
  B0 <- BootChainLadder(as.triangle(train), R = A$n_sims, process.distr = A$process_dist, seed = A$seed)
  by0 <- matrix(B0$IBNR.ByOrigin, nrow = n - 1)
  if (ncol(by0) != A$n_sims) stop("Unexpected layout of IBNR.ByOrigin", call. = FALSE)
  ratio0 <- ifelse(V0$reserve > 0, V0$pv / V0$reserve, 1)
  disc0 <- colSums(by0 * ratio0)
  ra_open <- max(0, (unname(quantile(disc0, A$confidence_level)) - mean(disc0)) * (1 + h))
  o_pv <- sum(V0$pv) * (1 + h)
  o_total <- o_pv + ra_open
  cat("Opening present value of cash flows (claims and handling):", fmt(o_pv), "\n")
  cat("Opening risk adjustment:", fmt(ra_open), "\n")
  cat("Opening liability for incurred claims:", fmt(o_total), "\n")

  # ---- 2. Closing position: end of year 10 ------------------------------------------------------------
  cat("\n== 2. Closing position (end of year ", n, ") ==\n", sep = "")
  ra10 <- L$by_origin$risk_adjustment[n]
  c10 <- V1$pv[n] * (1 + h) + ra10                  # origin year 10 (current service)
  c9_pv <- sum(V1$pv[1:(n - 1)]) * (1 + h)          # origin years 1 to 9 (past service)
  c9_ra <- L$ra - ra10
  c9 <- c9_pv + c9_ra
  c_total <- c9 + c10
  cat("Closing liability for incurred claims:", fmt(c_total), "(origin years 1 to 9:", fmt(c9),
      " origin year 10:", fmt(c10), ")\n")

  # ---- 3. Claims paid in the year ------------------------------------------------------------------------
  paid9 <- sum(vapply(1:(n - 1), function(i) x[i, n + 1 - i] - x[i, n - i], numeric(1)))
  paid10 <- x[n, 1]
  exp_paid9 <- sum(V0$pay[, 1])
  paid9_cash <- paid9 * (1 + h)
  exp_cash <- exp_paid9 * (1 + h)
  paid10_cash <- paid10 * (1 + h)
  cat("\n== 3. Claims paid in the year ==\n")
  cat("Origin years 1 to 9: actual", fmt(paid9), " expected at the start of the year", fmt(exp_paid9),
      " (actual / expected", round(paid9 / exp_paid9, 3), ")\n")
  cat("Origin year 10:", fmt(paid10), "\n")
  cat("Including claims handling costs:", fmt(paid9_cash + paid10_cash), "\n")

  # ---- 4. Liability for remaining coverage -------------------------------------------------------------
  cat("\n== 4. Liability for remaining coverage ==\n")
  u <- A$unearned_share
  lrc_open <- S$premium * u
  received <- S$premium
  revenue <- lrc_open + S$premium * (1 - u)
  lrc_close <- lrc_open + received - revenue
  lrc_tab <- data.frame(item = c("Opening liability for remaining coverage", "Premiums received",
                                 "Insurance revenue", "Closing liability for remaining coverage"),
                        amount = round(c(lrc_open, received, -revenue, lrc_close)))
  print(lrc_tab, row.names = FALSE)
  write.csv(lrc_tab, "output/05_lrc_reconciliation.csv", row.names = FALSE)

  # ---- 5. Liability for incurred claims: roll-forward -----------------------------------------------------
  cat("\n== 5. Liability for incurred claims: roll-forward ==\n")
  ife <- r * o_total - paid9_cash * (kf - 1)              # unwinding of the discount on the opening liability
  a_cur <- c10 + paid10_cash                              # claims incurred in the year, current service
  b_bal <- c9 - (o_total + ife - paid9_cash)              # changes relating to past service (balancing figure)
  e_pv <- o_pv * (1 + r) - exp_cash * kf                  # expected closing present value, claims paid as expected
  b_exp <- (paid9_cash - exp_cash) * kf                   # more (or less) claims paid than expected
  b_est <- c9_pv - e_pv                                   # change in the estimate of future cash flows
  b_ra <- c9_ra - ra_open * (1 + r)                       # change in the risk adjustment
  b_sum <- b_exp + b_est + b_ra
  paid_all <- paid9_cash + paid10_cash
  lic_tab <- data.frame(item = c("Opening liability for incurred claims",
                                 "Claims incurred in the year (current service, origin year 10)",
                                 "Changes relating to past service (origin years 1 to 9)",
                                 "Insurance finance expense (unwinding of the discount)",
                                 "Claims and handling costs paid",
                                 "Closing liability for incurred claims"),
                        amount = round(c(o_total, a_cur, b_bal, ife, -paid_all, c_total)))
  print(lic_tab, row.names = FALSE)
  write.csv(lic_tab, "output/05_lic_reconciliation.csv", row.names = FALSE)
  cat("\nChanges relating to past service, split:\n")
  split_tab <- data.frame(item = c("Claims paid above (below) expectation", "Change in the estimate of future cash flows",
                                   "Change in the risk adjustment (release and re-estimate)", "Total"),
                          amount = round(c(b_exp, b_est, b_ra, b_sum)))
  print(split_tab, row.names = FALSE)
  cat("A positive figure is an adverse change (an expense). The risk adjustment falls as the opening risk expires.\n")

  # ---- 6. Income statement ------------------------------------------------------------------------------------
  cat("\n== 6. Income statement for year ", n, " ==\n", sep = "")
  acq <- A$acquisition_cost_ratio * S$premium
  other <- A$other_expense_ratio * revenue
  expenses <- a_cur + b_bal + acq + other
  service_result <- revenue - expenses
  result <- service_result - ife
  is_tab <- data.frame(item = c("Insurance revenue",
                                "Claims and handling costs incurred, current year",
                                "Acquisition costs", "Other expenses",
                                "Changes relating to past service",
                                "Insurance service expenses",
                                "Insurance service result",
                                "Insurance finance expense",
                                "Result before investment income and tax"),
                       amount = round(c(revenue, -a_cur, -acq, -other, -b_bal, -expenses, service_result, -ife, result)))
  print(is_tab, row.names = FALSE)
  write.csv(is_tab, "output/05_income_statement.csv", row.names = FALSE)
  cat("\nRatios to insurance revenue:\n")
  ratios <- data.frame(ratio = c("Current-year claims", "Acquisition and other expenses", "Past service",
                                 "Combined ratio", "Combined ratio before past service"),
                       value = round(c(a_cur / revenue, (acq + other) / revenue, b_bal / revenue,
                                       expenses / revenue, (expenses - b_bal) / revenue), 3))
  print(ratios, row.names = FALSE)
  cat("Adverse past-service development as a share of the opening liability:", round(b_bal / o_total * 100, 1), "%\n")
  cat("The back-test in the reserving project found claims 17% above expectation. Here that shows up as\n")
  cat("adverse development on past years, and it turns a year that is profitable on current claims into a loss.\n")

  # ---- 7. Checks ----------------------------------------------------------------------------------------------------
  cat("\n== 7. Checks ==\n")
  net_cash <- received - paid_all - acq - other
  delta_liab <- (c_total + lrc_close) - (o_total + lrc_open)
  cat("Closing present value agrees with step 2:", abs(sum(V1$pv) - P$pv_claims) < 1, "\n")
  cat("Closing liability for incurred claims agrees with step 3:", abs(c_total - L$lic) < 1, "\n")
  cat("Closing liability for remaining coverage agrees with step 4:", abs(lrc_close - Q$upr) < 1e-6, "\n")
  cat("Opening reserve agrees with the reserving project's 9 x 9 fit:", abs(sum(V0$reserve) - 16663812) < 1, "\n")
  cat("Past-service components add up to the balancing figure:", abs(b_sum - b_bal) < 1e-6, "\n")
  cat("Liability roll-forward closes:", abs(o_total + a_cur + b_bal + ife - paid_all - c_total) < 1e-6, "\n")
  cat("Result equals net cash flow less the change in the liabilities:", abs(result - (net_cash - delta_liab)) < 1e-6, "\n")

  saveRDS(list(o_total = o_total, ra_open = ra_open, c_total = c_total, a_cur = a_cur, b_bal = b_bal,
               b_exp = b_exp, b_est = b_est, b_ra = b_ra, ife = ife, revenue = revenue, acq = acq, other = other,
               expenses = expenses, service_result = service_result, result = result,
               paid9 = paid9, exp_paid9 = exp_paid9), "output/05_results.rds")

  # ---- 8. Charts -------------------------------------------------------------------------------------------------------
  png("output/05_income_statement.png", width = 1600, height = 1000, res = 150)
  vals <- c(revenue, -a_cur, -acq, -other, -b_bal, -ife, result) / 1e6
  labs <- c("Revenue", "Current-year\nclaims", "Acquisition\ncosts", "Other\nexpenses", "Past\nservice", "Finance\nexpense", "Result")
  cols <- c("grey60", rep("grey85", 5), ifelse(result >= 0, "grey60", "grey35"))
  bp <- barplot(vals, names.arg = labs, col = cols, ylab = "Millions, units as in the package data",
                main = paste("Income statement for year", n), ylim = c(min(0, min(vals)) * 1.25, max(vals) * 1.15))
  text(bp, vals, labels = round(vals, 2), pos = ifelse(vals >= 0, 3, 1))
  abline(h = 0)
  dev.off()

  png("output/05_past_service.png", width = 1600, height = 1000, res = 150)
  pv <- c(b_exp, b_est, b_ra, b_sum) / 1e6
  bp2 <- barplot(pv, names.arg = c("Claims paid\nabove expectation", "Change in future\ncash flows", "Risk adjustment", "Total"),
                 col = c("grey70", "grey70", "grey70", "grey35"), ylab = "Millions, units as in the package data",
                 main = "Changes relating to past service (positive = adverse)",
                 ylim = c(min(0, min(pv)) * 1.3, max(pv) * 1.15))
  text(bp2, pv, labels = round(pv, 2), pos = ifelse(pv >= 0, 3, 1))
  abline(h = 0)
  dev.off()

  cat("\nDone. Please send output/step5_log.txt and the two PNG files in output/.\n")
}, error = function(err) {
  cat("\nERROR:", conditionMessage(err), "\n")
}, finally = {
  sink()
})
