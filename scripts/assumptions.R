# Project 5: IFRS 17 (Premium Allocation Approach) for a general insurer.
# All inputs live here. Every later script reads this file with source("scripts/assumptions.R").
# Change a value here and re-run the scripts to see its effect.
#
# IMPORTANT: GenIns has no premiums, expenses or interest rates. Everything marked "Assumption" below
# is made up for the exercise. It is not data and not taken from any real insurer.

A <- list(
  # Portfolio
  policy_term_months = 12,        # Assumption. PAA needs coverage of 12 months or less
  expected_loss_ratio = 0.70,     # Assumption. Premium = a priori ultimate / this ratio
  acquisition_cost_ratio = 0.15,  # Assumption. Share of premium, expensed when incurred (PAA election)
  claims_handling_ratio = 0.04,   # Assumption. Share of claims, part of the cash flows for incurred claims
  other_expense_ratio = 0.05,     # Assumption. Share of premium, other costs of the contracts
  # Interest and timing
  discount_rate = 0.039,          # Assumption. Flat rate, the same as the IFRS 17 life project
  payment_timing = 0.5,           # Modelling choice. Claims paid on average mid-year
  # Risk adjustment
  confidence_level = 0.75,        # Assumption. Percentile of the bootstrap used for the risk adjustment
  # Reserving (from the reserving project)
  tail_factor = 1.00,             # Modelling choice. Usual treatment for this triangle
  n_sims = 10000,                 # Modelling choice
  seed = 2026,                    # Modelling choice
  process_dist = "od.pois"        # Modelling choice
)

# Share of one year's written premium that is still unearned at the end of that year,
# for policies written evenly through the year: term / 2 (a 12-month term gives one half).
A$unearned_share <- A$policy_term_months / 24

need <- function(cond, msg) if (!isTRUE(cond)) stop(msg, call. = FALSE)

check_assumptions <- function(A) {
  need(A$policy_term_months > 0 && A$policy_term_months <= 12,
       "Policy term must be between 1 and 12 months: the Premium Allocation Approach is for contracts with coverage of one year or less.")
  for (nm in c("expected_loss_ratio", "acquisition_cost_ratio", "claims_handling_ratio", "other_expense_ratio",
               "discount_rate", "payment_timing", "confidence_level")) {
    need(is.numeric(A[[nm]]) && A[[nm]] >= 0 && A[[nm]] < 1, paste(nm, "must be a number from 0 up to (but not including) 1."))
  }
  need(A$expected_loss_ratio > 0, "Expected loss ratio must be above 0.")
  need(A$confidence_level >= 0.5, "Confidence level should be 50% or higher.")
  need(A$tail_factor >= 1, "Tail factor must be 1 or more.")
  need(A$n_sims >= 1000, "Use at least 1,000 bootstrap simulations.")
  invisible(TRUE)
}

assumption_table <- function(A) {
  data.frame(
    item = c("Policy term (months)", "Unearned share of the latest year's premium",
             "Expected loss ratio", "Acquisition costs (share of premium)",
             "Claims handling costs (share of claims)", "Other expenses (share of premium)",
             "Discount rate (flat)", "Timing of claim payments within a year",
             "Confidence level for the risk adjustment", "Tail factor beyond development year 10",
             "Bootstrap simulations", "Random seed", "Bootstrap process distribution"),
    value = as.character(c(A$policy_term_months, A$unearned_share, A$expected_loss_ratio, A$acquisition_cost_ratio,
                           A$claims_handling_ratio, A$other_expense_ratio, A$discount_rate, A$payment_timing,
                           A$confidence_level, A$tail_factor, A$n_sims, A$seed, A$process_dist)),
    basis = c("Assumption", "Worked out from the policy term", "Assumption", "Assumption", "Assumption",
              "Assumption", "Assumption", "Modelling choice", "Assumption", "Modelling choice",
              "Modelling choice", "Modelling choice", "Modelling choice"),
    stringsAsFactors = FALSE)
}
