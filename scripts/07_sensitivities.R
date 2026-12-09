# Project 5, step 7: how much do the main assumptions matter?
#
# One assumption is changed at a time, plus one combined adverse case. For each scenario the script
# recomputes the opening and closing liability for incurred claims, the risk adjustment, the onerous test
# on the remaining coverage and the result for the latest year, using the same methods as steps 2 to 5.
# The base case must reproduce those steps exactly (checked at the end).
#
# Scenarios: discount rate +/- 1%, confidence level 60%, 90% and 95%, tail factor 1.02 and 1.05,
# an expected loss ratio of 85% on the remaining coverage, and a combined adverse case
# (rate - 1%, 90% confidence, tail 1.05, loss ratio 85%).
#
# Simplification for the tail scenarios: the bootstrap has no tail factor, so each origin year's
# simulated reserve is scaled by the ratio of its reserve with the tail to its reserve without it.
# The premium is held at its base value in every scenario.
#
# Run from the project folder:
#   setwd("path/to/your/project/folder")
#   source("scripts/07_sensitivities.R")
# Needs the output files from steps 1 to 5. Runs two bootstraps (about two minutes).
# Output: output/step7_log.txt, output/07_sensitivities.csv and two PNG charts.

if (!requireNamespace("ChainLadder", quietly = TRUE)) install.packages("ChainLadder")
library(ChainLadder)
source("scripts/assumptions.R")
if (!dir.exists("output")) dir.create("output")
sink("output/step7_log.txt", split = TRUE)
options(scipen = 10)

tryCatch({
  for (f in c("output/01_setup.rds", "output/03_lic.rds", "output/04_lrc.rds", "output/05_results.rds")) {
    if (!file.exists(f)) stop("Run steps 1 to 5 first: ", f, " is missing.", call. = FALSE)
  }
  check_assumptions(A)
  S <- readRDS("output/01_setup.rds")
  L <- readRDS("output/03_lic.rds")
  Q <- readRDS("output/04_lrc.rds")
  R5 <- readRDS("output/05_results.rds")
  if (!isTRUE(all.equal(S$A, A))) stop("scripts/assumptions.R has changed since step 1. Re-run steps 1 to 5.", call. = FALSE)
  x <- S$x
  n <- nrow(x)
  h <- A$claims_handling_ratio
  tau <- A$payment_timing
  fmt <- function(v) format(round(v), big.mark = ",")

  train_full <- x
  for (i in 1:n) train_full[i, n + 1 - i] <- NA
  train <- train_full[1:(n - 1), 1:(n - 1)]

  # ---- bootstrap simulations (same seed as before) ---------------------------------------------------
  cat("Running the two bootstraps (full triangle and 9 x 9 triangle)...\n")
  data("GenIns", package = "ChainLadder")
  B1 <- BootChainLadder(GenIns, R = A$n_sims, process.distr = A$process_dist, seed = A$seed)
  sims1 <- matrix(B1$IBNR.ByOrigin, nrow = n)
  B0 <- BootChainLadder(as.triangle(train), R = A$n_sims, process.distr = A$process_dist, seed = A$seed)
  sims0 <- matrix(B0$IBNR.ByOrigin, nrow = n - 1)
  if (ncol(sims1) != A$n_sims || ncol(sims0) != A$n_sims) stop("Unexpected layout of IBNR.ByOrigin", call. = FALSE)
  cat("Same simulations as step 1:", isTRUE(all.equal(colSums(sims1), S$sims)), "\n\n")

  # ---- valuation of the claims liability at a date -----------------------------------------------------
  valuation_gen <- function(tri, r, tail) {
    m <- nrow(tri)
    f <- vapply(1:(m - 1), function(j) {
      ok <- !is.na(tri[, j + 1])
      sum(tri[ok, j + 1]) / sum(tri[ok, j])
    }, numeric(1))
    cdf <- rev(cumprod(rev(c(f, tail))))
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
    list(reserve = reserve, pay = pay, pv = as.vector(pay %*% v), share_ext = share_ext)
  }
  V1_base <- valuation_gen(x, A$discount_rate, A$tail_factor)
  V0_base <- valuation_gen(train, A$discount_rate, A$tail_factor)

  ra_calc <- function(sims, V, V_base, conf) {
    scale <- ifelse(V_base$reserve > 0, V$reserve / V_base$reserve, 1)
    ratio <- ifelse(V$reserve > 0, V$pv / V$reserve, 1)
    d <- sims * (scale * ratio)                       # each origin year's row scaled
    disc <- colSums(d)
    ra <- max(0, (unname(quantile(disc, conf)) - mean(disc)) * (1 + h)) 
    sdv <- apply(d, 1, sd)
    list(ra = ra, alloc = if (sum(sdv) > 0) ra * sdv / sum(sdv) else rep(0, nrow(sims)))
  }

  # ---- fixed quantities that do not depend on the scenario -----------------------------------------------
  paid9 <- sum(vapply(1:(n - 1), function(i) x[i, n + 1 - i] - x[i, n - i], numeric(1)))
  paid10 <- x[n, 1]
  revenue <- S$premium
  acq <- A$acquisition_cost_ratio * S$premium
  other <- A$other_expense_ratio * revenue
  upr <- S$upr

  scenario <- function(r, conf, tail, elr) {
    kf <- (1 + r)^(1 - tau)
    V1 <- valuation_gen(x, r, tail)
    V0 <- valuation_gen(train, r, tail)
    R1 <- ra_calc(sims1, V1, V1_base, conf)
    R0 <- ra_calc(sims0, V0, V0_base, conf)
    pv_close <- sum(V1$pv) * (1 + h)
    lic_close <- pv_close + R1$ra
    c10 <- V1$pv[n] * (1 + h) + R1$alloc[n]
    c9 <- lic_close - c10
    lic_open <- sum(V0$pv) * (1 + h) + R0$ra
    paid9_cash <- paid9 * (1 + h)
    paid10_cash <- paid10 * (1 + h)
    ife <- r * lic_open - paid9_cash * (kf - 1)
    a_cur <- c10 + paid10_cash
    past <- c9 - (lic_open + ife - paid9_cash)
    expenses <- a_cur + past + acq + other
    result <- revenue - expenses - ife
    inc <- diff(c(0, V1$share_ext))
    vj <- (1 + r)^(-((0:n) + tau))
    pvf <- sum(inc * vj)
    ra_pct <- R1$alloc[n] / (V1$pv[n] * (1 + h))
    fcf <- elr * upr * pvf * (1 + h) * (1 + ra_pct) + A$other_expense_ratio * upr * vj[1]
    c(pv_cash_flows = pv_close, risk_adjustment = R1$ra, lic_close = lic_close, lic_open = lic_open,
      past_service = past, finance_expense = ife, result = result, combined_ratio = expenses / revenue,
      remaining_cover_cost_share = fcf / upr, loss_component = max(0, fcf - upr))
  }

  b <- list(r = A$discount_rate, conf = A$confidence_level, tail = A$tail_factor, elr = A$expected_loss_ratio)
  scen <- data.frame(
    scenario = c("Base case", "Discount rate -1%", "Discount rate +1%", "Confidence 60%", "Confidence 90%",
                 "Confidence 95%", "Tail 1.02", "Tail 1.05", "Loss ratio 85%", "Combined adverse"),
    r = c(b$r, b$r - 0.01, b$r + 0.01, rep(b$r, 6), b$r - 0.01),
    conf = c(b$conf, b$conf, b$conf, 0.60, 0.90, 0.95, rep(b$conf, 3), 0.90),
    tail = c(rep(b$tail, 6), 1.02, 1.05, b$tail, 1.05),
    elr = c(rep(b$elr, 8), 0.85, 0.85), stringsAsFactors = FALSE)
  res <- t(sapply(1:nrow(scen), function(k) scenario(scen$r[k], scen$conf[k], scen$tail[k], scen$elr[k])))
  out <- data.frame(scenario = scen$scenario, round(res, 4), check.names = FALSE)
  out$lic_change <- round(out$lic_close / out$lic_close[1] - 1, 4)
  out$result_change <- round(out$result - out$result[1])

  # ---- 1. Results ---------------------------------------------------------------------------------------------------
  cat("== 1. Closing liability for incurred claims and its parts ==\n")
  t1 <- data.frame(scenario = out$scenario, pv_cash_flows = round(out$pv_cash_flows),
                   risk_adjustment = round(out$risk_adjustment), liability = round(out$lic_close),
                   change = out$lic_change)
  print(t1, row.names = FALSE)

  cat("\n== 2. Onerous test on the remaining coverage ==\n")
  t2 <- data.frame(scenario = out$scenario, expected_cost_share_of_unearned_premium = round(out$remaining_cover_cost_share, 3),
                   loss_component = round(out$loss_component))
  print(t2, row.names = FALSE)

  cat("\n== 3. Result for the latest year ==\n")
  t3 <- data.frame(scenario = out$scenario, past_service = round(out$past_service),
                   finance_expense = round(out$finance_expense), combined_ratio = round(out$combined_ratio, 3),
                   result = round(out$result), change_vs_base = out$result_change)
  print(t3, row.names = FALSE)
  write.csv(out, "output/07_sensitivities.csv", row.names = FALSE)

  # ---- 4. Checks ------------------------------------------------------------------------------------------------------
  cat("\n== 4. Checks ==\n")
  cat("Base liability agrees with step 3:", abs(out$lic_close[1] - L$lic) < 1, "\n")
  cat("Base result agrees with step 5:", abs(out$result[1] - R5$result) < 1, "\n")
  cat("Base onerous test agrees with step 4:", abs(res[1, "remaining_cover_cost_share"] - Q$fcf / Q$upr) < 1e-9, "\n")
  cat("A lower discount rate raises the liability:", out$lic_close[2] > out$lic_close[1], "\n")
  cat("A higher confidence level raises the risk adjustment:",
      all(diff(out$risk_adjustment[c(4, 1, 5, 6)]) > 0), "\n")
  cat("A higher tail raises the liability:", out$lic_close[7] > out$lic_close[1] && out$lic_close[8] > out$lic_close[7], "\n")

  cat("\nThe tail scenarios scale the bootstrap, so their risk adjustments are approximate. The premium is held at its\n")
  cat("base value throughout. Each scenario changes assumptions, not data: none is a forecast.\n")

  # ---- 5. Charts ------------------------------------------------------------------------------------------------------
  png("output/07_liability_sensitivity.png", width = 1600, height = 1000, res = 150)
  par(mar = c(5, 11, 4, 2))
  vals <- out$lic_change * 100
  bp <- barplot(rev(vals), names.arg = rev(out$scenario), horiz = TRUE, las = 1, col = "grey70",
                xlim = c(min(0, min(vals)) * 1.3 - 1, max(vals) * 1.25 + 1),
                xlab = "Change in the liability for incurred claims (%)",
                main = "Sensitivity of the liability for incurred claims")
  text(rev(vals), bp, labels = paste0(round(rev(vals), 1), "%"), pos = ifelse(rev(vals) >= 0, 4, 2), cex = 0.8)
  abline(v = 0)
  dev.off()

  png("output/07_result_sensitivity.png", width = 1600, height = 1000, res = 150)
  par(mar = c(5, 11, 4, 2))
  rv <- out$result / 1e6
  bp2 <- barplot(rev(rv), names.arg = rev(out$scenario), horiz = TRUE, las = 1, col = "grey70",
                 xlim = c(min(rv) * 1.3, max(0, max(rv)) * 1.3 + 0.2),
                 xlab = paste("Result for year", n, "(millions, units as in the package data)"),
                 main = "Sensitivity of the latest year's result")
  text(rev(rv), bp2, labels = round(rev(rv), 2), pos = ifelse(rev(rv) >= 0, 4, 2), cex = 0.8)
  abline(v = 0)
  dev.off()

  cat("\nDone. Please send output/step7_log.txt and the two PNG files in output/.\n")
}, error = function(err) {
  cat("\nERROR:", conditionMessage(err), "\n")
}, finally = {
  sink()
})
