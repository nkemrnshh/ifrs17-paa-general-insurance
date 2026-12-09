# Project 5, step 1: assumptions and setup.
#
# This script makes the project self-contained. It reloads the GenIns triangle, recomputes the chain-ladder
# reserve and the bootstrap (the same methods as the reserving project), derives the premium implied by
# the assumptions, and saves everything the later steps need.
#
# Run from the project folder (forward slashes work on Windows):
#   setwd("path/to/your/project/folder")
#   source("scripts/01_setup_reserve.R")
# Needs scripts/assumptions.R. Output: output/step1_log.txt, output/01_assumptions.csv,
#   output/01_reserve_by_origin.csv and output/01_setup.rds.

if (!requireNamespace("ChainLadder", quietly = TRUE)) install.packages("ChainLadder")
library(ChainLadder)
source("scripts/assumptions.R")

if (!dir.exists("output")) dir.create("output")
sink("output/step1_log.txt", split = TRUE)
options(scipen = 10)

tryCatch({
  check_assumptions(A)
  cat("R version:", R.version.string, "\n")
  cat("ChainLadder version:", as.character(packageVersion("ChainLadder")), "\n\n")

  # ---- 1. Assumptions ---------------------------------------------------------------------------
  cat("== 1. Assumptions (all inputs are in scripts/assumptions.R) ==\n")
  at <- assumption_table(A)
  print(at, row.names = FALSE, right = FALSE)
  write.csv(at, "output/01_assumptions.csv", row.names = FALSE)

  # ---- 2. The triangle -------------------------------------------------------------------------
  cat("\n== 2. GenIns triangle checks ==\n")
  data("GenIns", package = "ChainLadder")
  n <- nrow(GenIns)
  x <- matrix(as.numeric(GenIns), n, n, dimnames = dimnames(GenIns))
  observed <- outer(1:n, 1:n, function(i, j) i + j <= n + 1)
  cat("Size:", n, "x", ncol(x), "\n")
  cat("Cells inside the triangle filled:", all(!is.na(x[observed])), "\n")
  cat("Cells outside the triangle empty:", all(is.na(x[!observed])), "\n")
  incr <- x
  incr[, 2:n] <- x[, 2:n] - x[, 1:(n - 1)]
  cat("Negative incremental amounts:", sum(incr < 0, na.rm = TRUE), "\n")
  cat("The triangle does not say whether the amounts are paid or incurred, or which line of business or\n")
  cat("currency. This project treats the amounts as paid claims for the payment pattern.\n")

  # ---- 3. Chain-ladder reserve -------------------------------------------------------------------
  cat("\n== 3. Chain-ladder (volume-weighted, tail", A$tail_factor, ") ==\n")
  f <- vapply(1:(n - 1), function(j) {
    ok <- !is.na(x[, j + 1])
    sum(x[ok, j + 1]) / sum(x[ok, j])
  }, numeric(1))
  cdf <- rev(cumprod(rev(c(f, A$tail_factor))))      # development to ultimate, by development year
  share <- 1 / cdf                                    # share of ultimate reported, by development year
  dev_now <- n + 1 - (1:n)                            # latest development year of each origin year
  latest <- vapply(1:n, function(i) x[i, dev_now[i]], numeric(1))
  ult <- latest * cdf[dev_now]
  reserve <- ult - latest
  by_origin <- data.frame(origin = 1:n, dev_year = dev_now, latest = latest,
                          share_reported = round(share[dev_now], 4),
                          ultimate = round(ult), reserve = round(reserve))
  print(by_origin, row.names = FALSE)
  total_reserve <- sum(reserve)
  cat("\nTotal undiscounted reserve:", format(round(total_reserve), big.mark = ","), "\n")
  if (A$tail_factor == 1) {
    cat("Matches the reserving project (18,680,856):", abs(total_reserve - 18680856) < 1, "\n")
  }
  write.csv(by_origin, "output/01_reserve_by_origin.csv", row.names = FALSE)

  # ---- 4. Bootstrap ------------------------------------------------------------------------------
  cat("\n== 4. Bootstrap of the total reserve (", format(A$n_sims, big.mark = ","), " simulations, seed ",
      A$seed, ") ==\n", sep = "")
  cat("Running...\n")
  B <- BootChainLadder(GenIns, R = A$n_sims, process.distr = A$process_dist, seed = A$seed)
  by_sim <- matrix(B$IBNR.ByOrigin, nrow = n)
  if (ncol(by_sim) != A$n_sims) stop("Unexpected layout of IBNR.ByOrigin", call. = FALSE)
  sims <- colSums(by_sim)
  qs <- c(0.5, 0.75, 0.9, 0.95, 0.995)
  qv <- quantile(sims, qs, names = FALSE)
  cat("Mean:", format(round(mean(sims)), big.mark = ","), " standard deviation:",
      format(round(sd(sims)), big.mark = ","), "\n")
  cat("Same as the reserving project (mean 18,853,748; 75th percentile 20,697,117) if the R and package versions match.\n")
  marg <- data.frame(percentile = paste0(qs * 100, "th"), total_reserve = round(qv),
                     margin_over_mean = round(qv / mean(sims) - 1, 4))
  print(marg, row.names = FALSE)
  ra_margin <- unname(quantile(sims, A$confidence_level) / mean(sims) - 1)
  cat("\nRisk adjustment margin at the chosen", A$confidence_level * 100, "th percentile:",
      round(ra_margin * 100, 1), "% above the mean\n")
  cat("(The bootstrap has no tail factor, so with a tail above 1.00 it no longer matches the chain-ladder reserve.)\n")

  # ---- 5. Premium implied by the assumptions ---------------------------------------------------
  cat("\n== 5. Premium and unearned premium implied by the assumptions ==\n")
  prior_ult <- mean(ult[1:4])                       # same rule as the reserving project
  premium <- prior_ult / A$expected_loss_ratio      # written premium per year, held constant
  upr <- premium * A$unearned_share
  cat("A priori ultimate (mean of origin years 1 to 4):", format(round(prior_ult), big.mark = ","), "\n")
  cat("Written premium per year (a priori ultimate / expected loss ratio):", format(round(premium), big.mark = ","), "\n")
  cat("Unearned premium at the valuation date:", format(round(upr), big.mark = ","),
      "(", A$unearned_share * 100, "% of the latest year's premium)\n")
  cr <- A$expected_loss_ratio * (1 + A$claims_handling_ratio) + A$acquisition_cost_ratio + A$other_expense_ratio
  cat("Expected combined ratio before discounting and the risk adjustment:", round(cr * 100, 1), "%\n")
  cat("The premium is a modelling choice made so that the expected loss ratio holds. It is not data.\n")

  saveRDS(list(A = A, x = x, f = f, cdf = cdf, share = share, dev_now = dev_now, latest = latest, ult = ult,
               reserve = reserve, sims = sims, ra_margin = ra_margin, prior_ult = prior_ult,
               premium = premium, upr = upr), "output/01_setup.rds")
  cat("\nDone. Please send output/step1_log.txt.\n")
}, error = function(err) {
  cat("\nERROR:", conditionMessage(err), "\n")
}, finally = {
  sink()
})
