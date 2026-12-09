# IFRS 17 for a general insurer: Premium Allocation Approach in R

An R model of how a general insurer would report under IFRS 17 using the Premium Allocation Approach (PAA), the simpler method for contracts with coverage of up to one year. It is built on a claims reserving model: the chain-ladder reserve becomes the liability for incurred claims, and a bootstrap sets the risk adjustment.

The claims come from the `GenIns` triangle that ships with the `ChainLadder` package (see `?GenIns` in R for its source). The triangle has no premiums, expenses or interest rates, so those are assumptions I made up and labelled as such. The data is not copied into this repository: the scripts load it from the package. Nothing here describes a real insurer, and the model is educational and not for reporting.

My earlier IFRS 17 project covered life insurance on the general measurement model. This one covers the other half: short-term general insurance on the PAA.

![Income statement for the latest year](output/05_income_statement.png)

## What I did

| Script | What it does |
|---|---|
| `assumptions.R` | Every input in one place, with a check that stops the scripts if a value is not allowed (for example a policy term over 12 months) |
| `01_setup_reserve.R` | Reloads GenIns, recomputes the chain-ladder reserve and the bootstrap, and works out the premium implied by the assumptions |
| `02_payments_discounting.R` | Spreads the reserve over future years with the development pattern and discounts it |
| `03_risk_adjustment.R` | Risk adjustment from the bootstrap at a chosen confidence level, and the liability for incurred claims |
| `04_lrc_onerous.R` | Liability for remaining coverage (unearned premium) and the onerous contract test |
| `05_income_statement.R` | Opening position, roll-forwards of both liabilities and the income statement for the latest year |
| `06_claims_development.R` | The claims development table, prior-year development, a rolling back-test and the reconciliation to the liability |
| `07_sensitivities.R` | Effect of the discount rate, confidence level, tail factor and loss ratio, plus a combined adverse case |

## Assumptions

All of these are assumptions or modelling choices, not data, and each can be changed in `assumptions.R`.

| Item | Value |
|---|---|
| Policy term | 12 months, written evenly through the year |
| Expected loss ratio | 70% (premium = a priori ultimate / loss ratio, which gives 7,147,112 a year) |
| Acquisition costs | 15% of premium, expensed when incurred |
| Claims handling costs | 4% of claims |
| Other expenses | 5% of premium |
| Discount rate | 3.9% flat, claims paid mid-year |
| Risk adjustment | 75th percentile of the bootstrap |
| Tail factor | 1.00 |

## Results

Amounts are in the units of the package data.

- **Liability for incurred claims: 19,455,381.** The undiscounted chain-ladder reserve of 18,680,856 becomes a present value of cash flows of 17,708,003 after discounting (8.85% off) and adding 4% claims handling costs. The risk adjustment adds 1,747,378, which is 9.9% of the present value.
- **Liability for remaining coverage: 3,573,556** (half of a year's premium). The expected cost of the unexpired cover is 77% of it, so the group is not onerous. It would turn onerous at an expected loss ratio of about 93%, which is 32% above the assumed 70%.
- **Income statement for the latest year:** revenue of 7,147,112 and current-year claims, acquisition costs and other expenses of 6,674,334 give a combined ratio of 93.4% before past service. Earlier years then developed adversely by 2,195,195, so the combined ratio is 124.1% and the result is a loss of 2,298,179. Of the past-service change, 856,981 is claims paid above expectation and 2,066,253 is a higher estimate of future cash flows, partly offset by a release of the risk adjustment of 728,039.
- **Claims development:** the estimates for existing origin years went up in four of the five most recent years, by between 3.5% and 10.9% of the opening estimate, and down by 3.5% in the other. A rolling back-test over five diagonals gives actual-to-expected ratios from 0.78 to 1.17 (pooled 1.03). The reserving project tested only the latest diagonal (1.17), which was the highest of the five.
- **Sensitivities:** the liability moves by about 2% for a 1% change in the discount rate, from 6% lower at a 60% confidence level to 16% higher at 95%, and by 5% to 13% higher for a tail of 1.02 to 1.05. A combined adverse case (discount rate down 1%, 90% confidence, tail 1.05, loss ratio 85%) raises it by 27% and makes the remaining cover onerous (loss component 196,921). A higher confidence level improves the latest year's result, because a larger opening risk adjustment is released as the risk expires.

## Limitations

- The premium, expense ratios, loss ratio, discount rate and confidence level are assumptions. The triangle does not say which line of business or currency it covers, or whether the amounts are paid or incurred. I treated them as paid claims for the payment pattern.
- The discount rate is flat, with no yield curve and no illiquidity premium.
- The risk adjustment is a simple bootstrap percentile for one portfolio, with no diversification between portfolios and one payment pattern for every simulation.
- The model has one portfolio with no reinsurance held and no grouping into onerous and profitable sets.
- Last year's premium is assumed to equal this year's. Current-year claims are shown on the closing discount basis, so unwinding within the year is calculated only on the opening liability. There is no investment income or tax.
- The unexpired claims in the onerous test are treated like a new accident year paid on the mid-year convention. In the tail scenarios the bootstrap is scaled, because it has no tail factor, so their risk adjustments are approximate. Holding the loss ratio fixed means a higher tail only slows the payments on the remaining cover.
- The estimates in the claims development table are rebuilt from the triangle by refitting at each year-end with a tail of 1.00. That can understate early estimates, so some of the adverse development comes from the method as well as the claims.
- I have not quoted paragraph numbers from the standard. Check the wording against IFRS 17 before relying on any of it.

## How to run

You need R 4.x. I used R 4.6.2 and `ChainLadder` 0.2.21. The scripts install the package if it is missing.

```r
setwd("path/to/your/project/folder")
source("scripts/01_setup_reserve.R")
source("scripts/02_payments_discounting.R")
source("scripts/03_risk_adjustment.R")
source("scripts/04_lrc_onerous.R")
source("scripts/05_income_statement.R")
source("scripts/06_claims_development.R")
source("scripts/07_sensitivities.R")
```

Run them in this order, with `scripts/assumptions.R` in the same folder. Steps 1, 3, 5 and 7 run bootstraps and take one to two minutes. The seed is fixed (2026), so the results are the same each time. If you change `assumptions.R`, re-run from step 1: the later scripts stop and tell you if the assumptions have changed since step 1.

## Files

```
scripts/                          assumptions.R and the seven R scripts
output/                           logs, CSV tables and PNG charts from each step
README.md
IFRS17_PAA_Writeup.pdf            short write-up of method, results and limitations
```
