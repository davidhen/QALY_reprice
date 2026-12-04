# Re-price the published cost-effectiveness rows (Saville et al. 2026, Tables 3-5)
# from 2021/22 to 2024/25 prices.
#
# For each row, extra staff cost and each saving (GBP per admission, 2021/22) are
# recovered from the published cost per QALY figures and QALYs per admission.
# Staff cost and avoided sickness absence are uprated by a pay index;
# avoided readmissions and bed-days are uprated by the long-stay payment index.
# QALYs are unchanged by prices.
#
# Pay index routes:
#   A (main): Unit Costs like-for-like hourly cost ratios (R/02), weighted by each
#             row's RN and NA shares of staff cost.
#   B (sensitivity): NHS Cost Inflation Index, pay (R/02).
#
# Costing bases for the RN and NA hourly costs (Griffiths et al. Table 33):
#   central: RN 75% band 5 / 25% band 6, NA band 4
#   low:     RN band 5, NA band 2 entry point
#   high:    RN band 6, NA band 4 maximum
#   rn_only: RN understaffing only, so all extra staff cost is RN time
#   na_low:  RN central, NA band 2 entry point (derived row, not published)

library(tidyverse)

inputs <- read_csv("data/inputs_original.csv", show_col_types = FALSE)
inp      <- pivot_wider(select(inputs, parameter, value), names_from = parameter, values_from = value)
rows   <- read_csv("data/published_rows.csv", show_col_types = FALSE)
hourly <- read_csv("output/02_hourly_costs.csv", show_col_types = FALSE)
pay    <- read_csv("output/02_pay_index.csv", show_col_types = FALSE)
bed    <- read_csv("output/04_bed_day_index.csv", show_col_types = FALSE)

# Indices
hc <- function(ed, b) hourly |> filter(edition == ed, band == b) |> pull(cost_per_hour)
pay_a <- function(s) pay |> filter(route == "A_unit_costs", staff == s) |> pull(index)

na_index  <- pay_a("nursing_assistant")
nhscii    <- pay |> filter(route == "B_nhscii_pay") |> pull(index)
bed_index <- bed |> filter(main) |> pull(index)

# One row per costing basis: RN pay index and RN share of extra staff cost.
# The NA index is band 4 throughout (the manual does not report band 2).
costing <- tibble(
  costing  = c("central", "low", "high", "rn_only", "na_low"),
  rn_index = c(pay_a("RN"), hc(2025, 5) / hc(2022, 5), hc(2025, 6) / hc(2022, 6),
               pay_a("RN"), pay_a("RN")),
  rn_hour  = c(inp$cost_rn_hour, inp$cost_rn_hour_low, inp$cost_rn_hour_high,
               NA, inp$cost_rn_hour),
  na_hour  = c(inp$cost_na_hour, inp$cost_na_hour_low, inp$cost_na_hour_high,
               NA, inp$cost_na_hour_low)
) |>
  mutate(rn_part  = inp$shortfall_rn_hppd * rn_hour,
         na_part  = inp$shortfall_na_hppd * na_hour,
         rn_share = if_else(costing == "rn_only", 1, rn_part / (rn_part + na_part))) |>
  select(costing, rn_index, rn_share)

# Recover GBP per admission at 2021/22 prices from the published rows
rows <- rows |>
  mutate(q         = qalys / inp$n_admissions,
         staff     = icer_staff_only * q,
         sav_sick  = (icer_staff_only - icer_net_sickness) * q,
         sav_readm = (icer_net_sickness - icer_net_sickness_readmission) * q,
         sav_los   = (icer_net_sickness_readmission - icer_net_sickness_readmission_los) * q)

# Derived row: base case with NA costed at the band 2 entry point.
# Savings are the same GBP amounts as the base case; only staff cost changes.
na_low <- rows |>
  filter(scenario == "base") |>
  mutate(scenario = "na_band2_entry_derived",
         table    = NA,
         location = "Derived: base case, NA at Griffiths Table 33 low value",
         costing  = "na_low",
         staff    = inp$mean_los * inp$share_low_days *
           (inp$shortfall_rn_hppd * inp$cost_rn_hour +
            inp$shortfall_na_hppd * inp$cost_na_hour_low),
         across(c(staff_cost_per_admission, icer_staff_only, icer_net_sickness,
                  icer_net_sickness_readmission, icer_net_sickness_readmission_los),
                ~ NA_real_))
rows <- bind_rows(rows, na_low)

# Re-price every row under each pricing basis
bases <- c("original_2122", "A_2425", "B_2425")

repriced <- rows |>
  left_join(costing, by = "costing") |>
  expand_grid(price_basis = bases) |>
  mutate(
    pay_idx = case_when(
      price_basis == "original_2122" ~ 1,
      price_basis == "A_2425"        ~ rn_share * rn_index + (1 - rn_share) * na_index,
      price_basis == "B_2425"        ~ nhscii),
    bed_idx = if_else(price_basis == "original_2122", 1, bed_index),
    staff_r = staff * pay_idx,
    sick_r  = sav_sick * pay_idx,
    readm_r = sav_readm * bed_idx,
    los_r   = sav_los * bed_idx,
    net     = staff_r - sick_r - readm_r - los_r
  ) |>
  transmute(
    scenario, table, costing, price_basis,
    pay_index = round(pay_idx, 4),
    bed_day_index = round(bed_idx, 4),
    staff_cost_per_admission = round(staff_r, 2),
    icer_staff_only = round(staff_r / q),
    icer_net_sickness = round((staff_r - sick_r) / q),
    icer_net_sickness_readmission = round((staff_r - sick_r - readm_r) / q),
    net_cost_per_admission = round(net, 2),
    dominant = !is.na(net) & net < 0
  )

write_csv(repriced, "output/05_repriced.csv")

# Summary of the main rows by pricing basis
key_rows <- c("base", "rn_only", "over80_saved", "unit_costs_low", "unit_costs_high",
              "na_band2_entry_derived", "agency_150pc", "agency_150pc_reduced_effect")

summary_by_basis <- function(measure) {
  repriced |>
    filter(scenario %in% key_rows) |>
    select(scenario, price_basis, all_of(measure)) |>
    pivot_wider(names_from = price_basis, values_from = all_of(measure)) |>
    arrange(match(scenario, key_rows))
}

cat("Staff-only cost per QALY (GBP)\n")
print(summary_by_basis("icer_staff_only"))
cat("\nNet cost per admission after all savings (GBP; negative = net saving)\n")
print(summary_by_basis("net_cost_per_admission"))
