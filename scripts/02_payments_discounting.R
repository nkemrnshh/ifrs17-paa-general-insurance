# Project 5, step 2: spread the claims reserve over future years and discount it.
#
# For each origin year, the reserve is paid over the remaining development years in proportion to the
# chain-ladder development pattern. Payments are assumed to fall at mid-year. They are discounted back
# to the valuation date (the end of the latest year) at the flat rate in scripts/assumptions.R.
# Claims handling costs are added as a share of claims.
#
# Run from the project folder:
#   setwd("path/to/your/project/folder")
#   source("scripts/02_payments_discounting.R")
# Needs output/01_setup.rds from step 1. Output: output/step2_log.txt, two CSV tables,
#   output/02_payments.rds and two PNG charts.

source("scripts/assumptions.R")
if (!dir.exists("output")) dir.create("output")
sink("output/step2_log.txt", split = TRUE)
options(scipen = 10)

tryCatch({
  if (!file.exists("output/01_setup.rds")) stop("Run step 1 first: output/01_setup.rds is missing.", call. = FALSE)
  check_assumptions(A)
  S <- readRDS("output/01_setup.rds")
  if (!isTRUE(all.equal(S$A, A))) {
    stop("scripts/assumptions.R has changed since step 1. Re-run step 1 first.", call. = FALSE)
  }
  n <- nrow(S$x)
  share_ext <- c(S$share, 1)          # share of ultimate reported, development years 1 to n+1
  dev_now <- S$dev_now
  reserve <- S$reserve

  # ---- 1. Payment pattern -----------------------------------------------------------------------
  cat("== 1. Payment pattern ==\n")
  cat("Each origin year's reserve is spread over its remaining development years in proportion to the\n")
  cat("chain-ladder pattern. Calendar year k after the valuation date = origin + development year - 1 - ", n, ".\n", sep = "")
  pay <- matrix(0, nrow = n, ncol = n, dimnames = list(origin = 1:n, years_after_valuation = 1:n))
  for (i in 1:n) {
    d <- dev_now[i]
    if (reserve[i] > 0) {
      for (j in (d + 1):(n + 1)) {
        inc <- share_ext[j] - share_ext[j - 1]
        k <- i + j - 1 - n
        pay[i, k] <- reserve[i] * inc / (1 - share_ext[d])
      }
    }
  }
  cat("Largest difference between payments and reserve, by origin year:",
      max(abs(rowSums(pay) - reserve)), "(should be about 0)\n")

  # ---- 2. Discounting ----------------------------------------------------------------------------
  cat("\n== 2. Discounting at", A$discount_rate * 100, "% with payments at", A$payment_timing, "of the way through each year ==\n")
  k <- 1:n
  t <- (k - 1) + A$payment_timing                  # years from the valuation date to the payment
  v <- (1 + A$discount_rate)^(-t)
  h <- A$claims_handling_ratio
  by_year <- data.frame(years_after_valuation = k, years_to_payment = t,
                        claims = round(colSums(pay)), handling_costs = round(colSums(pay) * h),
                        discount_factor = round(v, 4),
                        pv_claims = round(colSums(pay) * v), pv_handling = round(colSums(pay) * h * v))
  by_year$pv_total <- by_year$pv_claims + by_year$pv_handling
  print(by_year, row.names = FALSE)
  write.csv(by_year, "output/02_payments_by_year.csv", row.names = FALSE)

  pv_claims_origin <- as.vector(pay %*% v)
  by_origin <- data.frame(origin = 1:n, undiscounted_claims = round(reserve),
                          pv_claims = round(pv_claims_origin), pv_handling = round(pv_claims_origin * h),
                          pv_total = round(pv_claims_origin * (1 + h)))
  by_origin$discount_effect <- ifelse(reserve > 0, round(1 - pv_claims_origin / reserve, 4), NA)
  cat("\nBy origin year:\n")
  print(by_origin, row.names = FALSE)
  write.csv(by_origin, "output/02_pv_by_origin.csv", row.names = FALSE)

  pv_claims <- sum(pv_claims_origin)
  cat("\nUndiscounted claims reserve:                 ", format(round(sum(reserve)), big.mark = ","), "\n")
  cat("Present value of claims:                     ", format(round(pv_claims), big.mark = ","), "\n")
  cat("Present value of claims handling costs:      ", format(round(pv_claims * h), big.mark = ","), "\n")
  cat("Present value of cash flows for incurred claims:", format(round(pv_claims * (1 + h)), big.mark = ","),
      "(before the risk adjustment)\n")
  cat("Discount effect:", round((1 - pv_claims / sum(reserve)) * 100, 2), "% of the undiscounted reserve\n")
  cat("Average time to payment:", round(sum(colSums(pay) * t) / sum(pay), 2), "years\n")

  # ---- 3. Checks -----------------------------------------------------------------------------------
  cat("\n== 3. Checks ==\n")
  pv0 <- sum(pay %*% (1 + 0)^(-t)) * (1 + h)
  cat("At a 0% discount rate the total equals undiscounted claims plus handling costs:",
      abs(pv0 - sum(reserve) * (1 + h)) < 1e-6, "\n")
  cat("Present value is below the undiscounted amount:", pv_claims < sum(reserve), "\n")
  cat("Payments by year add up to the reserve:", abs(sum(pay) - sum(reserve)) < 1e-6, "\n")

  cat("\nQuick look at the discount rate (full sensitivities come in step 7):\n")
  rates <- c(0, A$discount_rate - 0.01, A$discount_rate, A$discount_rate + 0.01)
  sens <- data.frame(discount_rate = rates,
                     pv_with_handling = round(sapply(rates, function(r) sum(pay %*% ((1 + r)^(-t))) * (1 + h))))
  sens$change_vs_base <- round(sens$pv_with_handling / sens$pv_with_handling[3] - 1, 4)
  print(sens, row.names = FALSE)

  saveRDS(list(pay = pay, t = t, v = v, by_year = by_year, by_origin = by_origin,
               pv_claims = pv_claims, pv_handling = pv_claims * h, pv_total = pv_claims * (1 + h)),
          "output/02_payments.rds")

  # ---- 4. Charts -------------------------------------------------------------------------------------
  png("output/02_payments_by_year.png", width = 1600, height = 1000, res = 150)
  bars <- rbind(colSums(pay), colSums(pay) * v) / 1e6
  barplot(bars, beside = TRUE, names.arg = k, col = c("grey35", "grey80"),
          xlab = "Years after the valuation date", ylab = "Claims (millions, units as in the package data)",
          main = "Expected claim payments by future year: undiscounted and present value")
  legend("topright", legend = c("Undiscounted", "Present value"), fill = c("grey35", "grey80"))
  dev.off()

  png("output/02_pv_by_origin.png", width = 1600, height = 1000, res = 150)
  idx <- 2:n
  bars2 <- rbind(reserve[idx], pv_claims_origin[idx]) / 1e6
  barplot(bars2, beside = TRUE, names.arg = idx, col = c("grey35", "grey80"),
          xlab = "Origin year", ylab = "Claims reserve (millions, units as in the package data)",
          main = "Claims reserve by origin year: undiscounted and present value")
  legend("topleft", legend = c("Undiscounted", "Present value"), fill = c("grey35", "grey80"))
  dev.off()

  cat("\nDone. Please send output/step2_log.txt and the two PNG files in output/.\n")
}, error = function(err) {
  cat("\nERROR:", conditionMessage(err), "\n")
}, finally = {
  sink()
})
