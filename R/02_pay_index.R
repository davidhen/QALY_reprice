# Pay uplift from 2021/22 to 2024/25 prices, by two routes:
#   A (main): ratio of like-for-like hourly costs, Unit Costs 2022 and 2025 manuals,
#             Table 11.2.2, excluding qualifications and including overheads.
#   B (sensitivity): NHS Cost Inflation Index (pay), cumulative 2022/23 to 2024/25.
# RN cost is 75% band 5 and 25% band 6; NA cost is band 4 (as in Griffiths et al. Table 33).
# The two staff groups are weighted by their share of the extra staff cost in the base case.

uc     <- read.csv("data/unit_costs_hospital_nurses.csv")
nhscii <- read.csv("data/nhscii.csv")
inputs <- read.csv("data/inputs_original.csv")
p <- setNames(inputs$value, inputs$parameter)

# Route A: hourly cost per band and edition
cost_components <- c("salary", "salary_oncosts", "overheads_management",
                     "overheads_non_staff", "capital_overheads")

hourly_cost <- function(ed, band) {
  rows  <- uc[uc$edition == ed & uc$band == band, ]
  annual <- sum(rows$value[rows$component %in% cost_components])
  hours  <- rows$value[rows$component == "working_hours_per_year"]
  annual / hours
}

hourly <- expand.grid(edition = c(2022, 2025), band = c(4, 5, 6))
hourly$cost_per_hour <- mapply(hourly_cost, hourly$edition, hourly$band)

get_cost <- function(ed, band) hourly$cost_per_hour[hourly$edition == ed & hourly$band == band]

rn_cost <- function(ed) 0.75 * get_cost(ed, 5) + 0.25 * get_cost(ed, 6)
na_cost <- function(ed) get_cost(ed, 4)

ratio_rn <- rn_cost(2025) / rn_cost(2022)
ratio_na <- na_cost(2025) / na_cost(2022)

# Weight RN and NA by their share of the base-case extra staff cost (published inputs, 2021/22 prices)
rn_part <- p["shortfall_rn_hppd"] * p["cost_rn_hour"]
na_part <- p["shortfall_na_hppd"] * p["cost_na_hour"]
w_rn <- unname(rn_part / (rn_part + na_part))
w_na <- 1 - w_rn

index_a_combined <- w_rn * ratio_rn + w_na * ratio_na

# Route B: cumulative NHSCII pay from 2021/22 to 2024/25
years_b <- c("2022/23", "2023/24", "2024/25")
index_b <- prod(1 + nhscii$nhscii_pay_pct[nhscii$year %in% years_b] / 100)

pay_index <- data.frame(
  route     = c("A_unit_costs", "A_unit_costs", "A_unit_costs", "B_nhscii_pay"),
  staff     = c("RN", "nursing_assistant", "combined", "all"),
  index     = c(ratio_rn, ratio_na, index_a_combined, index_b)
)
pay_index$index <- round(pay_index$index, 4)

hourly$cost_per_hour <- round(hourly$cost_per_hour, 2)
print(hourly)
cat("\nRN blended hourly cost: 2022 manual", round(rn_cost(2022), 2),
    "| 2025 manual", round(rn_cost(2025), 2), "\n")
cat("Weights: RN", round(w_rn, 3), "| NA", round(w_na, 3), "\n\n")
print(pay_index)
cat("\nNote: NHSCII 2024/25 is provisional.\n")

write.csv(hourly, "output/02_hourly_costs.csv", row.names = FALSE)
write.csv(pay_index, "output/02_pay_index.csv", row.names = FALSE)
