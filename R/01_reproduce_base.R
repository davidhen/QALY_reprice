# Reproduce the Saville et al. (2026) Table 3 base case and over-80s rows
# from the published inputs, at the original 2021/22 prices.

inputs    <- read.csv("data/inputs_original.csv")
published <- read.csv("data/published_results.csv")

p <- setNames(inputs$value, inputs$parameter)

# Extra staff cost per admission:
# mean LOS x share of low-staffing days x (RN shortfall x RN cost + NA shortfall x NA cost)
staff_cost <- p["mean_los"] * p["share_low_days"] *
  (p["shortfall_rn_hppd"] * p["cost_rn_hour"] +
   p["shortfall_na_hppd"] * p["cost_na_hour"])
staff_cost <- unname(staff_cost)

# Share of the extra staff cost that is RN and NA time (used later for weighting pay indices)
rn_share <- unname(p["shortfall_rn_hppd"] * p["cost_rn_hour"] /
  (p["shortfall_rn_hppd"] * p["cost_rn_hour"] + p["shortfall_na_hppd"] * p["cost_na_hour"]))

# Cost per QALY, gross and net of each saving in turn.
# Savings are taken as published shares of staff cost (Table 3), so the net
# rows reproduce the published arithmetic rather than independently re-estimate the savings.
icers <- function(qalys_total) {
  q <- qalys_total / p["n_admissions"]
  s_sick <- p["saving_share_sickness"]
  s_readm <- p["saving_share_readmission"]
  s_los <- p["saving_share_los"]
  c(
    icer_staff_only                   = staff_cost / q,
    icer_net_sickness                 = staff_cost * (1 - s_sick) / q,
    icer_net_sickness_readmission     = staff_cost * (1 - s_sick - s_readm) / q,
    icer_net_sickness_readmission_los = staff_cost * (1 - s_sick - s_readm - s_los) / q
  )
}

reproduced <- rbind(
  data.frame(scenario = "base", measure = "staff_cost_per_admission", reproduced = staff_cost),
  data.frame(scenario = "base",   measure = names(icers(p["qalys_base"])),   reproduced = unname(icers(p["qalys_base"]))),
  data.frame(scenario = "over80", measure = names(icers(p["qalys_over80"])), reproduced = unname(icers(p["qalys_over80"])))
)
reproduced$measure <- sub("\\..*$", "", reproduced$measure)

check <- merge(published[, c("scenario", "measure", "value")], reproduced,
               by = c("scenario", "measure"), sort = FALSE)
names(check)[names(check) == "value"] <- "published"
check$difference <- round(check$reproduced - check$published, 1)
check$reproduced <- round(check$reproduced, 1)

print(check)
cat("\nNet cost per admission after all savings (base):",
    round(staff_cost * (1 - p["saving_share_sickness"] - p["saving_share_readmission"] - p["saving_share_los"]), 1), "\n")
cat("RN share of extra staff cost:", round(rn_share, 3), "\n")

write.csv(check, "output/01_reproduce_base.csv", row.names = FALSE)
