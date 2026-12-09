# Project 5, step 4: liability for remaining coverage (LRC) and the onerous contract test.
#
# Under the Premium Allocation Approach the liability for remaining coverage is the premium received
# less the part already earned. Acquisition costs are expensed when incurred (the election allowed for
# coverage of one year or less), so nothing is deducted for them here.
# The onerous test compares the unearned premium with the expected cost of the unexpired coverage:
# expected claims (discounted), claims handling costs, other expenses and a risk adjustment.
# If the expected cost is higher, the difference is a loss component.
#
# The claims on the unexpired coverage are treated like a new accident year: they follow the same
# development pattern as the GenIns origin years, paid on the mid-year convention from step 2. The risk
# adjustment uses the share of the present value that origin year 10 carried in step 3, because a new
# accident year has the same relative uncertainty. These are simplifications, and the first is
# roughly neutral.
#
# Run from the project folder:
#   setwd("path/to/your/project/folder")
#   source("scripts/04_lrc_onerous.R")
# Needs the output files from steps 1 to 3. Output: output/step4_log.txt, two CSV tables,
#   output/04_lrc.rds and two PNG charts.

source("scripts/assumptions.R")
if (!dir.exists("output")) dir.create("output")
sink("output/step4_log.txt", split = TRUE)
options(scipen = 10)

tryCatch({
  for (f in c("output/01_setup.rds", "output/03_lic.rds")) {
    if (!file.exists(f)) stop("Run steps 1 to 3 first: ", f, " is missing.", call. = FALSE)
  }
  check_assumptions(A)
  S <- readRDS("output/01_setup.rds")
  L <- readRDS("output/03_lic.rds")
  if (!isTRUE(all.equal(S$A, A))) stop("scripts/assumptions.R has changed since step 1. Re-run steps 1 to 3.", call. = FALSE)
  n <- nrow(S$x)
  h <- A$claims_handling_ratio
  premium <- S$premium
  upr <- S$upr

  # ---- 1. Liability for remaining coverage ------------------------------------------------------------
  cat("== 1. Liability for remaining coverage ==\n")
  cat("Written premium per year:", format(round(premium), big.mark = ","), "\n")
  cat("Policies are written evenly through the year with a", A$policy_term_months,
      "month term, so", A$unearned_share * 100, "% of the latest year's premium is unearned at the valuation date.\n")
  cat("Liability for remaining coverage (unearned premium):", format(round(upr), big.mark = ","), "\n")
  cat("Acquisition costs paid on the latest year's premium (expensed when incurred):",
      format(round(premium * A$acquisition_cost_ratio), big.mark = ","), "\n")

  # ---- 2. Expected cost of the unexpired coverage ------------------------------------------------------
  cat("\n== 2. Expected cost of the unexpired coverage ==\n")
  share_ext <- c(S$share, 1)                       # development years 1 to n+1
  inc <- diff(c(0, share_ext))                     # share of ultimate paid in each development year
  t <- (0:n) + A$payment_timing                    # years from the valuation date to each payment
  v <- (1 + A$discount_rate)^(-t)
  pvf <- sum(inc * v)                              # present value of 1 of ultimate claims
  cat("Present value factor for a new accident year's claims:", round(pvf, 4), "\n")
  ra_pct <- L$by_origin$risk_adjustment[n] / L$by_origin$pv_cash_flows[n]
  cat("Risk adjustment as a share of the present value (origin year 10 in step 3):", round(ra_pct * 100, 1), "%\n")

  cost_of <- function(elr) {
    claims <- elr * upr                            # expected undiscounted claims on the unexpired coverage
    pv_claims <- claims * pvf
    pv_handling <- h * pv_claims
    pv_other <- A$other_expense_ratio * upr * v[1]
    ra <- ra_pct * (pv_claims + pv_handling)
    c(claims = claims, pv_claims = pv_claims, pv_handling = pv_handling, pv_other = pv_other,
      risk_adjustment = ra, fulfilment_cash_flows = pv_claims + pv_handling + pv_other + ra)
  }
  base <- cost_of(A$expected_loss_ratio)
  cost_tab <- data.frame(item = c("Expected claims on the unexpired coverage (undiscounted)",
                                  "Present value of claims", "Present value of claims handling costs",
                                  "Present value of other expenses", "Risk adjustment",
                                  "Fulfilment cash flows for the remaining coverage"),
                         amount = round(unname(base)))
  print(cost_tab, row.names = FALSE)
  write.csv(cost_tab, "output/04_remaining_coverage_cost.csv", row.names = FALSE)

  # ---- 3. Onerous contract test ----------------------------------------------------------------------
  cat("\n== 3. Onerous contract test ==\n")
  fcf <- unname(base["fulfilment_cash_flows"])
  loss_component <- max(0, fcf - upr)
  cat("Liability for remaining coverage (unearned premium):", format(round(upr), big.mark = ","), "\n")
  cat("Fulfilment cash flows for the remaining coverage:   ", format(round(fcf), big.mark = ","), "\n")
  cat("Fulfilment cash flows as a share of the unearned premium:", round(fcf / upr * 100, 1), "%\n")
  cat("Onerous:", fcf > upr, "  Loss component:", format(round(loss_component), big.mark = ","), "\n")
  be <- unname((upr - base["pv_other"]) / (upr * pvf * (1 + h) * (1 + ra_pct)))
  cat("\nBreak-even expected loss ratio (where the unexpired coverage turns onerous):", round(unname(be) * 100, 1), "%\n")
  cat("That is", round((unname(be) / A$expected_loss_ratio - 1) * 100, 0), "% above the assumed loss ratio of",
      A$expected_loss_ratio * 100, "%.\n")
  cat("Acquisition costs are already spent and expensed, so only the cost of the remaining cover is tested.\n")

  # ---- 4. Test at other loss ratios ---------------------------------------------------------------------
  cat("\n== 4. The test at other expected loss ratios ==\n")
  elrs <- seq(0.5, 1.2, by = 0.1)
  sens <- do.call(rbind, lapply(elrs, function(e) {
    cf <- unname(cost_of(e)["fulfilment_cash_flows"])
    data.frame(expected_loss_ratio = e, fulfilment_cash_flows = round(cf),
               share_of_unearned_premium = round(cf / upr, 3), onerous = cf > upr,
               loss_component = round(max(0, cf - upr)))
  }))
  print(sens, row.names = FALSE)
  write.csv(sens, "output/04_onerous_test_by_loss_ratio.csv", row.names = FALSE)

  # ---- 5. Checks ----------------------------------------------------------------------------------------
  cat("\n== 5. Checks ==\n")
  chk <- cost_of(0)
  cat("With a zero loss ratio only the other expenses remain:", abs(chk["fulfilment_cash_flows"] - chk["pv_other"]) < 1e-6, "\n")
  cat("Fulfilment cash flows equal the sum of their parts:",
      abs(fcf - sum(base[c("pv_claims", "pv_handling", "pv_other", "risk_adjustment")])) < 1e-6, "\n")
  cat("Cost equals the unearned premium at the break-even ratio:",
      abs(unname(cost_of(be)["fulfilment_cash_flows"]) - upr) < 1e-6, "\n")
  cat("Present value factor is below 1:", pvf < 1, "\n")

  saveRDS(list(upr = upr, fcf = fcf, loss_component = loss_component, breakeven_elr = unname(be),
               pvf = pvf, ra_pct = ra_pct, cost = base), "output/04_lrc.rds")

  # ---- 6. Charts ------------------------------------------------------------------------------------------
  png("output/04_remaining_coverage.png", width = 1600, height = 1000, res = 150)
  parts <- c(base["pv_claims"], base["pv_handling"], base["pv_other"], base["risk_adjustment"]) / 1e6
  mat <- cbind("Expected cost" = parts, "Unearned premium" = c(upr / 1e6, 0, 0, 0))
  barplot(mat, col = c("grey25", "grey50", "grey75", "grey92"), ylab = "Millions, units as in the package data",
          main = "Remaining coverage: unearned premium and expected cost", ylim = c(0, upr / 1e6 * 1.15))
  legend("topleft", legend = c("Present value of claims", "Claims handling", "Other expenses", "Risk adjustment"),
         fill = c("grey25", "grey50", "grey75", "grey92"))
  dev.off()

  png("output/04_onerous_test.png", width = 1600, height = 1000, res = 150)
  plot(sens$expected_loss_ratio * 100, sens$share_of_unearned_premium * 100, type = "b", pch = 16,
       xlab = "Expected loss ratio (%)", ylab = "Expected cost of remaining cover as % of unearned premium",
       main = "Onerous contract test at different expected loss ratios")
  abline(h = 100, lty = 2)
  abline(v = A$expected_loss_ratio * 100, lty = 3)
  legend("topleft", legend = c("Expected cost", "Onerous above this line", "Assumed loss ratio"),
         lty = c(1, 2, 3), pch = c(16, NA, NA))
  dev.off()

  cat("\nDone. Please send output/step4_log.txt and the two PNG files in output/.\n")
}, error = function(err) {
  cat("\nERROR:", conditionMessage(err), "\n")
}, finally = {
  sink()
})
