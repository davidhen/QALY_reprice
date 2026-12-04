# Compare each output of the current scripts with the reference copy in
# output_reference/ (taken before the scripts were rewritten). Compares values,
# not file bytes, with rows sorted so that row order does not matter.

library(tidyverse)

pairs <- tribble(
  ~current,                           ~reference,
  "output/01_reproduce_base.csv",     "output_reference/01_reproduce_base.csv",
  "output/02_hourly_costs.csv",       "output_reference/02_hourly_costs.csv",
  "output/02_pay_index.csv",          "output_reference/02_pay_index.csv",
  "data/long_stay_rates_hrg.csv",     "output_reference/03_long_stay_rates_hrg.csv",
  "output/04_bed_day_index.csv",      "output_reference/04_bed_day_index.csv",
  "output/05_repriced.csv",           "output_reference/05_repriced.csv",
  "output/06_comparators.csv",        "output_reference/06_comparators.csv",
  "output/06_price_index.csv",        "output_reference/06_price_index.csv"
)

read_sorted <- function(f) {
  read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_guess())) |>
    arrange(across(everything())) |>
    as.data.frame()
}

results <- pairs |>
  mutate(result = map2_chr(current, reference, function(cur, ref) {
    same <- all.equal(read_sorted(ref), read_sorted(cur), check.attributes = FALSE)
    if (isTRUE(same)) "match" else paste(same, collapse = "; ")
  }))

print(results |> select(current, result), n = Inf)
cat("\nAll match:", all(results$result == "match"), "\n")

ref <- read_csv("output_reference/06_comparators.csv", show_col_types = FALSE)
cur <- read_csv("output/06_comparators.csv", show_col_types = FALSE) |>
  mutate(source_file = as.numeric(source_file))
all.equal(as.data.frame(ref), as.data.frame(cur))
