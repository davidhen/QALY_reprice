# Reproduce the Saville et al. (2026) Table 3 base case and over-80s rows
# from the published inputs, at the original 2021/22 prices.

library(tidyverse)

inputs    <- read_csv("data/inputs_original.csv", show_col_types = FALSE)
published <- read_csv("data/published_results.csv", show_col_types = FALSE)

# Inputs as a one-row table, so each value can be referred to as inp$name
inp <- pivot_wider(select(inputs, parameter, value), names_from = parameter, values_from = value)

# Extra staff cost per admission:
# mean LOS x share of low-staffing days x (RN shortfall x RN cost + NA shortfall x NA cost)
rn_part <- inp$shortfall_rn_hppd * inp$cost_rn_hour
na_part <- inp$shortfall_na_hppd * inp$cost_na_hour
staff_cost <- inp$mean_los * inp$share_low_days * (rn_part + na_part)

# Share of the extra staff cost that is RN time (used later for weighting pay indices)
rn_share <- rn_part / (rn_part + na_part)

# Cost per QALY, gross and net of each saving in turn.
# Savings are taken as published shares of staff cost (Table 3), so the net
# rows reproduce the published arithmetic rather than independently re-estimate the savings.
s_sick  <- inp$saving_share_sickness
s_readm <- inp$saving_share_readmission
s_los   <- inp$saving_share_los

icers <- function(scenario, qalys_total) {
  q <- qalys_total / inp$n_admissions
  tibble(
    scenario = scenario,
    measure = c("icer_staff_only", "icer_net_sickness",
                "icer_net_sickness_readmission", "icer_net_sickness_readmission_los"),
    reproduced = staff_cost * c(1,
                                1 - s_sick,
                                1 - s_sick - s_readm,
                                1 - s_sick - s_readm - s_los) / q
  )
}

reproduced <- bind_rows(
  tibble(scenario = "base", measure = "staff_cost_per_admission", reproduced = staff_cost),
  icers("base",   inp$qalys_base),
  icers("over80", inp$qalys_over80)
)

check <- published |>
  select(scenario, measure, published = value) |>
  inner_join(reproduced, by = c("scenario", "measure")) |>
  mutate(difference = round(reproduced - published, 1),
         reproduced = round(reproduced, 1))

print(check)
cat("\nNet cost per admission after all savings (base):",
    round(staff_cost * (1 - s_sick - s_readm - s_los), 1), "\n")
cat("RN share of extra staff cost:", round(rn_share, 3), "\n")

write_csv(check, "output/01_reproduce_base.csv")
