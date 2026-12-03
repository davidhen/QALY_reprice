# Bring comparator cost per QALY values to 2024/25 prices where that is meaningful.
#
# Main index: HCHS pay and prices index (Unit Costs manuals) to 2014/15, chained to
# the NHS Cost Inflation Index (overall) from 2015/16 (Unit Costs 2025, Table 12.1.1).
# Check: HM Treasury GDP deflator.
#
# Treatment by comparator group:
#   nhs_marginal_productivity: shown at the source price year; inflated values are
#     an illustration only (a marginal cost per QALY is not a price).
#   consumption_value (Green Book): uprated with the GDP deflator.
#   nice_threshold, public_health medians: not inflated (stated values; medians
#     of ICERs with mixed price years).

target <- "2024/25"

hchs   <- read.csv("data/hchs_index.csv")
nhscii <- read.csv("data/nhscii.csv")
gdp    <- read.csv("data/gdp_deflator.csv")
comp   <- read.csv("data/comparators.csv")

# Chained NHS index, expressed as the factor to reach 2024/25 prices
nhscii <- nhscii[order(nhscii$year), ]
nhscii_factor_from <- function(y) {
  # product of overall NHSCII growth for the years after y up to the target
  later <- nhscii$year > y & nhscii$year <= target
  prod(1 + nhscii$nhscii_overall_pct[later] / 100)
}
splice_year <- "2014/15"
splice_level <- hchs$hchs_pay_prices_index[hchs$year == splice_year]

chain_factor <- function(y) {
  if (y %in% hchs$year) {
    splice_level / hchs$hchs_pay_prices_index[hchs$year == y] * nhscii_factor_from(splice_year)
  } else if (y %in% nhscii$year) {
    nhscii_factor_from(y)
  } else NA_real_
}
gdp_factor <- function(y) {
  if (y %in% gdp$year) {
    gdp$gdp_deflator_2025_26_100[gdp$year == target] /
      gdp$gdp_deflator_2025_26_100[gdp$year == y]
  } else NA_real_
}

years <- sort(unique(c(hchs$year, nhscii$year)))
years <- years[years <= target]
price_index <- data.frame(
  year = years,
  chained_nhs_factor = sapply(years, chain_factor),
  gdp_factor = sapply(years, gdp_factor)
)
price_index$chained_nhs_factor <- round(price_index$chained_nhs_factor, 4)
price_index$gdp_factor <- round(price_index$gdp_factor, 4)
write.csv(price_index, "output/06_price_index.csv", row.names = FALSE)

# Apply to comparators
comp$factor_nhs <- ifelse(comp$inflate & comp$group != "consumption_value",
                          sapply(comp$price_year, function(y) if (is.na(y) || y == "") NA else chain_factor(y)),
                          NA)
comp$factor_gdp <- ifelse(comp$inflate,
                          sapply(comp$price_year, function(y) if (is.na(y) || y == "") NA else gdp_factor(y)),
                          NA)

comp$value_2425_nhs <- round(comp$value * comp$factor_nhs)
comp$low_2425_nhs   <- round(comp$low   * comp$factor_nhs)
comp$high_2425_nhs  <- round(comp$high  * comp$factor_nhs)
comp$value_2425_gdp <- round(comp$value * comp$factor_gdp)
comp$low_2425_gdp   <- round(comp$low   * comp$factor_gdp)
comp$high_2425_gdp  <- round(comp$high  * comp$factor_gdp)

out <- comp[, c("comparator", "group", "price_year", "value", "low", "high",
                "value_2425_nhs", "low_2425_nhs", "high_2425_nhs",
                "value_2425_gdp", "low_2425_gdp", "high_2425_gdp",
                "source_file", "location", "note")]
write.csv(out, "output/06_comparators.csv", row.names = FALSE)

print(price_index, row.names = FALSE)
cat("\n")
print(out[, c("comparator", "price_year", "value", "value_2425_nhs", "value_2425_gdp")], row.names = FALSE)
