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

inputs <- read.csv("data/inputs_original.csv")
p <- setNames(inputs$value, inputs$parameter)
rows   <- read.csv("data/published_rows.csv")
hourly <- read.csv("output/02_hourly_costs.csv")
pay    <- read.csv("output/02_pay_index.csv")
bed    <- read.csv("output/04_bed_day_index.csv")

# Indices
hc <- function(ed, band) hourly$cost_per_hour[hourly$edition == ed & hourly$band == band]
rn_index <- c(central = pay$index[pay$route == "A_unit_costs" & pay$staff == "RN"],
              low     = hc(2025, 5) / hc(2022, 5),
              high    = hc(2025, 6) / hc(2022, 6))
rn_index["rn_only"] <- rn_index["central"]
rn_index["na_low"]  <- rn_index["central"]
na_index  <- pay$index[pay$route == "A_unit_costs" & pay$staff == "nursing_assistant"]
nhscii    <- pay$index[pay$route == "B_nhscii_pay"]
bed_index <- bed$index[bed$main]

# RN share of extra staff cost under each costing basis
rn_hour <- c(central = p[["cost_rn_hour"]], low = p[["cost_rn_hour_low"]],
             high = p[["cost_rn_hour_high"]], na_low = p[["cost_rn_hour"]])
na_hour <- c(central = p[["cost_na_hour"]], low = p[["cost_na_hour_low"]],
             high = p[["cost_na_hour_high"]], na_low = p[["cost_na_hour_low"]])
rn_part <- p[["shortfall_rn_hppd"]] * rn_hour
na_part <- p[["shortfall_na_hppd"]] * na_hour
rn_share <- c(rn_part / (rn_part + na_part), rn_only = 1)

# Recover GBP per admission at 2021/22 prices from the published rows
rows$q          <- rows$qalys / p[["n_admissions"]]
rows$staff      <- rows$icer_staff_only * rows$q
rows$sav_sick   <- (rows$icer_staff_only - rows$icer_net_sickness) * rows$q
rows$sav_readm  <- (rows$icer_net_sickness - rows$icer_net_sickness_readmission) * rows$q
rows$sav_los    <- (rows$icer_net_sickness_readmission - rows$icer_net_sickness_readmission_los) * rows$q

# Derived row: base case with NA costed at the band 2 entry point.
# Savings are the same GBP amounts as the base case; only staff cost changes.
base <- rows[rows$scenario == "base", ]
na_low <- base
na_low$scenario <- "na_band2_entry_derived"
na_low$table    <- NA
na_low$location <- "Derived: base case, NA at Griffiths Table 33 low value"
na_low$costing  <- "na_low"
na_low$staff    <- p[["mean_los"]] * p[["share_low_days"]] *
  (p[["shortfall_rn_hppd"]] * p[["cost_rn_hour"]] +
   p[["shortfall_na_hppd"]] * p[["cost_na_hour_low"]])
na_low[, c("staff_cost_per_admission", "icer_staff_only", "icer_net_sickness",
           "icer_net_sickness_readmission", "icer_net_sickness_readmission_los")] <- NA
rows <- rbind(rows, na_low)

# Re-price under one pricing basis
reprice <- function(r, basis) {
  share <- rn_share[[r$costing]]
  pay_idx <- switch(basis,
    original_2122 = 1,
    A_2425        = share * rn_index[[r$costing]] + (1 - share) * na_index,
    B_2425        = nhscii)
  bed_idx <- if (basis == "original_2122") 1 else bed_index

  staff <- r$staff * pay_idx
  sick  <- r$sav_sick * pay_idx
  readm <- r$sav_readm * bed_idx
  los   <- r$sav_los * bed_idx
  net   <- staff - sick - readm - los

  data.frame(
    scenario = r$scenario, table = r$table, costing = r$costing, price_basis = basis,
    pay_index = round(pay_idx, 4), bed_day_index = round(bed_idx, 4),
    staff_cost_per_admission = round(staff, 2),
    icer_staff_only = round(staff / r$q),
    icer_net_sickness = round((staff - sick) / r$q),
    icer_net_sickness_readmission = round((staff - sick - readm) / r$q),
    net_cost_per_admission = round(net, 2),
    dominant = !is.na(net) & net < 0
  )
}

bases <- c("original_2122", "A_2425", "B_2425")
repriced <- do.call(rbind, lapply(seq_len(nrow(rows)), function(i)
  do.call(rbind, lapply(bases, function(b) reprice(rows[i, ], b)))))

write.csv(repriced, "output/05_repriced.csv", row.names = FALSE)

# Summary of the main rows: staff-only cost per QALY by pricing basis
key_rows <- c("base", "rn_only", "over80_saved", "unit_costs_low", "unit_costs_high",
              "na_band2_entry_derived", "agency_150pc", "agency_150pc_reduced_effect")
summary_wide <- reshape(
  repriced[repriced$scenario %in% key_rows,
           c("scenario", "price_basis", "icer_staff_only")],
  idvar = "scenario", timevar = "price_basis", direction = "wide")
summary_wide <- summary_wide[match(key_rows, summary_wide$scenario), ]
names(summary_wide) <- sub("icer_staff_only.", "", names(summary_wide))
cat("Staff-only cost per QALY (GBP)\n")
print(summary_wide, row.names = FALSE)

net_wide <- reshape(
  repriced[repriced$scenario %in% key_rows,
           c("scenario", "price_basis", "net_cost_per_admission")],
  idvar = "scenario", timevar = "price_basis", direction = "wide")
net_wide <- net_wide[match(key_rows, net_wide$scenario), ]
names(net_wide) <- sub("net_cost_per_admission.", "", names(net_wide))
cat("\nNet cost per admission after all savings (GBP; negative = net saving)\n")
print(net_wide, row.names = FALSE)
