# Bed-day price uplift from 2021/22 to 2024/25.
# Activity-weighted mean of per-HRG long-stay payments in each year, using fixed
# 2021/22 activity weights, so the ratio reflects price change only.
# Adult HRGs only (paediatric chapters, codes starting "P", excluded), and only HRGs
# with a positive rate in both years.
# Main weights: elective + non-elective long-stay FCEs. Alternatives reported alongside.

library(tidyverse)

long_stay <- read_csv("data/long_stay_rates_hrg.csv", show_col_types = FALSE)
inputs    <- read_csv("data/inputs_original.csv", show_col_types = FALSE)
bed_day_2122 <- inputs |> filter(parameter == "cost_bed_day") |> pull(value)

matched <- long_stay |>
  filter(!str_detect(hrg, "^P"),
         !is.na(rate_2122), rate_2122 > 0,
         !is.na(rate_2425), rate_2425 > 0) |>
  mutate(across(c(activity_el_2122, activity_nel_long_2122), ~ replace_na(.x, 0)),
         el_plus_nel_long = activity_el_2122 + activity_nel_long_2122,
         nel_long_only    = activity_nel_long_2122,
         el_only          = activity_el_2122)

# One row per HRG and weighting, then a weighted mean of each year's rate
bed_day_index <- matched |>
  pivot_longer(c(el_plus_nel_long, nel_long_only, el_only),
               names_to = "weighting", values_to = "w") |>
  mutate(weighting = fct_inorder(weighting)) |>
  group_by(weighting) |>
  summarise(hrgs = sum(w > 0),
            m2122 = sum(w * rate_2122) / sum(w),
            m2425 = sum(w * rate_2425) / sum(w),
            .groups = "drop") |>
  transmute(weighting = as.character(weighting),
            hrgs,
            weighted_mean_2122 = round(m2122, 1),
            weighted_mean_2425 = round(m2425, 1),
            index = round(m2425 / m2122, 4),
            main = weighting == "el_plus_nel_long")

main_index <- bed_day_index |> filter(main) |> pull(index)
cat("HRGs matched (adult, positive rate in both years):", nrow(matched), "\n\n")
print(bed_day_index)
cat("\nGriffiths bed-day cost 2021/22:", bed_day_2122,
    "| re-priced to 2024/25 (main):", round(bed_day_2122 * main_index, 1), "\n")

ratio <- matched$rate_2425 / matched$rate_2122
cat("Per-HRG ratio, 10th to 90th percentile:",
    paste(round(quantile(ratio, c(0.1, 0.9)), 3), collapse = " to "), "\n")

write_csv(bed_day_index, "output/04_bed_day_index.csv")
