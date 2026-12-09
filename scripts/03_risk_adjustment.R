# Project 5, step 3: risk adjustment for non-financial risk and the liability for incurred claims.
#
# Method (confidence level technique): rerun the bootstrap from step 1 (same seed, so the same simulations),
# discount each origin year's simulated reserve with the payment pattern from step 2, and take the amount
# between the mean and the chosen percentile as the risk adjustment. Claims handling costs are included by
# scaling with (1 + handling ratio). The risk adjustment is added to the chain-ladder present value.
# IFRS 17 asks the insurer to disclose the confidence level that corresponds to its risk adjustment.
#
# Run from the project folder:
#   setwd("path/to/your/project/folder")
#   source("scripts/03_risk_adjustment.R")
# Needs output/01_setup.rds and output/02_payments.rds. Output: output/step3_log.txt, two CSV tables,
#   output/03_lic.rds and two PNG charts.

if (!requireNamespace("ChainLadder", quietly = TRUE)) install.packages("ChainLadder")
library(ChainLadder)
source("scripts/assumptions.R")
if (!dir.exists("output")) dir.create("output")
sink("output/step3_log.txt", split = TRUE)
options(scipen = 10)

tryCatch({
  for (f in c("output/01_setup.rds", "output/02_payments.rds")) {
    if (!file.exists(f)) stop("Run steps 1 and 2 first: ", f, " is missing.", call. = FALSE)
  }
  check_assumptions(A)
  S <- readRDS("output/01_setup.rds")
  P <- readRDS("output/02_payments.rds")
  if (!isTRUE(all.equal(S$A, A))) stop("scripts/assumptions.R has changed since step 1. Re-run steps 1 and 2.", call. = FALSE)
  n <- nrow(S$x)
  h <- A$claims_handling_ratio
  reserve <- S$reserve

  # ---- 1. Bootstrap, discounted -------------------------------------------------------------------
  cat("== 1. Bootstrap simulations, discounted with the step 2 payment pattern ==\n")
  pv_origin <- as.vector(P$pay %*% P$v)                  # present value of each origin year's reserve
  ratio <- ifelse(reserve > 0, pv_origin / reserve, 1)   # discount ratio by origin year
  cat("Discount ratio by origin year (present value / undiscounted):\n")
  print(round(ratio, 4))
  data("GenIns", package = "ChainLadder")
  cat("Running the bootstrap again (same seed as step 1)...\n")
  B <- BootChainLadder(GenIns, R = A$n_sims, process.distr = A$process_dist, seed = A$seed)
  by_sim <- matrix(B$IBNR.ByOrigin, nrow = n)
  if (ncol(by_sim) != A$n_sims) stop("Unexpected layout of IBNR.ByOrigin", call. = FALSE)
  sims <- colSums(by_sim)
  disc_by_origin <- by_sim * ratio                       # each row scaled by its origin year's ratio
  disc <- colSums(disc_by_origin)
  cat("Same simulations as step 1:", isTRUE(all.equal(sims, S$sims)), "\n")
  cat("Mean undiscounted:", format(round(mean(sims)), big.mark = ","),
      " mean discounted:", format(round(mean(disc)), big.mark = ","), "\n")
  cat("Chain-ladder present value of claims (step 2):", format(round(P$pv_claims), big.mark = ","),
      "(the bootstrap mean sits slightly above the chain-ladder figure)\n")

  # ---- 2. Risk adjustment at different confidence levels ---------------------------------------
  cat("\n== 2. Risk adjustment at different confidence levels ==\n")
  levels <- c(0.5, 0.6, 0.75, 0.9, 0.95, 0.995)
  q_und <- unname(quantile(sims, levels))
  q_dis <- unname(quantile(disc, levels))
  ra_tab <- data.frame(confidence_level = levels,
                       ra_undiscounted_claims = round(q_und - mean(sims)),
                       ra_discounted_claims = round(q_dis - mean(disc)),
                       ra_with_handling = round((q_dis - mean(disc)) * (1 + h)))
  ra_tab$ra_share_of_pv <- round(ra_tab$ra_with_handling / P$pv_total, 4)
  print(ra_tab, row.names = FALSE)
  cat("At the 50th percentile the margin is slightly negative because the distribution is skewed to the right.\n")
  cat("A risk adjustment would not be set below zero.\n")
  write.csv(ra_tab, "output/03_risk_adjustment_levels.csv", row.names = FALSE)

  ra <- max(0, (unname(quantile(disc, A$confidence_level)) - mean(disc)) * (1 + h))
  cat("\nSelected confidence level:", A$confidence_level * 100, "%\n")
  cat("Risk adjustment:", format(round(ra), big.mark = ","), "(", round(ra / P$pv_total * 100, 1),
      "% of the present value of the cash flows)\n")

  # ---- 3. Liability for incurred claims ------------------------------------------------------------
  cat("\n== 3. Liability for incurred claims ==\n")
  lic <- P$pv_total + ra
  lic_tab <- data.frame(item = c("Present value of claims", "Present value of claims handling costs",
                                 "Present value of future cash flows", "Risk adjustment for non-financial risk",
                                 "Liability for incurred claims"),
                        amount = round(c(P$pv_claims, P$pv_handling, P$pv_total, ra, lic)))
  print(lic_tab, row.names = FALSE)
  cat("\nFor comparison, the undiscounted chain-ladder reserve is", format(round(sum(reserve)), big.mark = ","), "\n")
  cat("Disclosure: the risk adjustment corresponds to the", A$confidence_level * 100,
      "th percentile of the bootstrap distribution of the discounted claims.\n", sep = " ")

  # ---- 4. Where the risk sits ---------------------------------------------------------------------
  cat("\n== 4. Allocation of the risk adjustment to origin years ==\n")
  cat("In proportion to the standard deviation of each origin year's discounted simulated reserve.\n")
  sd_i <- apply(disc_by_origin, 1, sd)
  alloc <- if (sum(sd_i) > 0) ra * sd_i / sum(sd_i) else rep(0, n)
  by_origin <- data.frame(origin = 1:n, pv_cash_flows = round(pv_origin * (1 + h)),
                          risk_adjustment = round(alloc))
  by_origin$liability <- by_origin$pv_cash_flows + by_origin$risk_adjustment
  by_origin$ra_share_of_pv <- ifelse(by_origin$pv_cash_flows > 0,
                                     round(by_origin$risk_adjustment / by_origin$pv_cash_flows, 3), NA)
  print(by_origin, row.names = FALSE)
  write.csv(by_origin, "output/03_lic_by_origin.csv", row.names = FALSE)
  cat("This is a simple allocation for presentation. IFRS 17 does not require one for the balance sheet.\n")

  # ---- 5. Checks ----------------------------------------------------------------------------------
  cat("\n== 5. Checks ==\n")
  cat("Allocated risk adjustment adds up to the total (within rounding):", abs(sum(alloc) - ra) < 1e-6, "\n")
  cat("Discounted mean is below the undiscounted mean:", mean(disc) < mean(sims), "\n")
  cat("Liability equals present value plus risk adjustment:", abs(lic - (P$pv_total + ra)) < 1e-6, "\n")
  cat("Risk adjustment rises with the confidence level:", all(diff(ra_tab$ra_discounted_claims) > 0), "\n")

  saveRDS(list(ra = ra, lic = lic, pv_total = P$pv_total, ra_tab = ra_tab, by_origin = by_origin,
               disc = disc, ra_margin_pct = ra / P$pv_total), "output/03_lic.rds")

  # ---- 6. Charts -----------------------------------------------------------------------------------
  png("output/03_discounted_distribution.png", width = 1600, height = 1000, res = 150)
  hist(disc / 1e6, breaks = 60, freq = FALSE, col = "grey85", border = "white",
       xlab = "Present value of the claims reserve (millions, units as in the package data)", ylab = "Density",
       main = "Bootstrap distribution of the discounted claims reserve")
  abline(v = mean(disc) / 1e6, lwd = 2)
  abline(v = unname(quantile(disc, A$confidence_level)) / 1e6, lty = 2, lwd = 2)
  legend("topright", legend = c("Bootstrap mean", paste0("Chosen confidence level (", A$confidence_level * 100, "th percentile)")),
         lty = c(1, 2), lwd = 2)
  dev.off()

  png("output/03_ra_by_confidence.png", width = 1600, height = 1000, res = 150)
  bp <- barplot(ra_tab$ra_with_handling / 1e6, names.arg = paste0(ra_tab$confidence_level * 100, "th"),
                ylim = c(min(0, min(ra_tab$ra_with_handling) / 1e6 * 1.6), max(ra_tab$ra_with_handling) / 1e6 * 1.12),
                col = "grey70", xlab = "Confidence level", ylab = "Risk adjustment (millions, units as in the package data)",
                main = "Risk adjustment at different confidence levels")
  text(bp, pmax(ra_tab$ra_with_handling, 0) / 1e6, labels = round(ra_tab$ra_with_handling / 1e6, 2), pos = 3)
  dev.off()

  cat("\nDone. Please send output/step3_log.txt and the two PNG files in output/.\n")
}, error = function(err) {
  cat("\nERROR:", conditionMessage(err), "\n")
}, finally = {
  sink()
})
