# Bring comparator cost per QALY values to 2024/25 prices where that is meaningful.
#
# Main index: HCHS pay and prices index (Unit Costs manuals) to 2014/15, chained to
# the NHS Cost Inflation Index (overall) from 2015/16 (Unit Costs 2025, Table 12.1.1).
# Check: HM Treasury GDP deflator.
#
# Treatment by comparator group:
#   nhs_marginal_productivity, nice_service_delivery: uprated with the chained NHS index
#     and reported alongside the published value and price year. Uprating a marginal
#     cost per QALY assumes the real health gain per pound is unchanged since the estimate.
#   consumption_value (Green Book): uprated with the GDP deflator.
#   nice_threshold, public_health medians: not inflated (stated values; medians
#     of ICERs with mixed price years).

library(tidyverse)

target <- "2024/25"

hchs   <- read_csv("data/hchs_index.csv", show_col_types = FALSE)
nhscii <- read_csv("data/nhscii.csv", show_col_types = FALSE) |> arrange(year)
gdp    <- read_csv("data/gdp_deflator.csv", show_col_types = FALSE)
comp   <- read_csv("data/comparators.csv", show_col_types = FALSE,
                   col_types = cols(price_year = col_character()))

# Factor to reach 2024/25 prices from year y using the overall NHSCII:
# product of growth for the years after y up to the target
nhscii_factor_from <- function(y) {
  nhscii |>
    filter(year > y, year <= target) |>
    summarise(f = prod(1 + nhscii_overall_pct / 100)) |>
    pull(f)
}

splice_year  <- "2014/15"
splice_level <- hchs |> filter(year == splice_year) |> pull(hchs_pay_prices_index)

# Chained NHS factor: HCHS up to the splice year, NHSCII after it
chain_factor <- function(y) {
  if (is.na(y)) return(NA_real_)
  if (y %in% hchs$year) {
    splice_level / hchs$hchs_pay_prices_index[hchs$year == y] * nhscii_factor_from(splice_year)
  } else if (y %in% nhscii$year) {
    nhscii_factor_from(y)
  } else NA_real_
}

gdp_factor <- function(y) {
  if (is.na(y) || !(y %in% gdp$year)) return(NA_real_)
  gdp$gdp_deflator_2025_26_100[gdp$year == target] /
    gdp$gdp_deflator_2025_26_100[gdp$year == y]
}

price_index <- tibble(year = sort(unique(c(hchs$year, nhscii$year)))) |>
  filter(year <= target) |>
  mutate(chained_nhs_factor = round(map_dbl(year, chain_factor), 4),
         gdp_factor         = round(map_dbl(year, gdp_factor), 4))
write_csv(price_index, "output/06_price_index.csv")

# Apply to comparators
out <- comp |>
  mutate(
    factor_nhs = if_else(inflate & group != "consumption_value",
                         map_dbl(price_year, chain_factor), NA_real_),
    factor_gdp = if_else(inflate, map_dbl(price_year, gdp_factor), NA_real_),
    value_2425_nhs = round(value * factor_nhs),
    low_2425_nhs   = round(low   * factor_nhs),
    high_2425_nhs  = round(high  * factor_nhs),
    value_2425_gdp = round(value * factor_gdp),
    low_2425_gdp   = round(low   * factor_gdp),
    high_2425_gdp  = round(high  * factor_gdp)
  ) |>
  select(comparator, group, price_year, value, low, high,
         value_2425_nhs, low_2425_nhs, high_2425_nhs,
         value_2425_gdp, low_2425_gdp, high_2425_gdp,
         source_file, location, note)
write_csv(out, "output/06_comparators.csv")

print(price_index, n = Inf)
cat("\n")
print(select(out, comparator, price_year, value, value_2425_nhs, value_2425_gdp), n = Inf)
