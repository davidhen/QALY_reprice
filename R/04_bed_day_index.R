# Bed-day price uplift from 2021/22 to 2024/25.
# Activity-weighted mean of per-HRG long-stay payments in each year, using fixed
# 2021/22 activity weights, so the ratio reflects price change only.
# Adult HRGs only (paediatric chapters, codes starting "P", excluded), and only HRGs
# with a positive rate in both years.
# Main weights: elective + non-elective long-stay FCEs. Alternatives reported alongside.

long_stay <- read.csv("data/long_stay_rates_hrg.csv")
inputs    <- read.csv("data/inputs_original.csv")
bed_day_2122 <- inputs$value[inputs$parameter == "cost_bed_day"]

matched <- subset(long_stay,
                  !grepl("^P", hrg) &
                  !is.na(rate_2122) & rate_2122 > 0 &
                  !is.na(rate_2425) & rate_2425 > 0)
matched$activity_el_2122[is.na(matched$activity_el_2122)] <- 0
matched$activity_nel_long_2122[is.na(matched$activity_nel_long_2122)] <- 0

weightings <- list(
  el_plus_nel_long = matched$activity_el_2122 + matched$activity_nel_long_2122,
  nel_long_only    = matched$activity_nel_long_2122,
  el_only          = matched$activity_el_2122
)

bed_day_index <- do.call(rbind, lapply(names(weightings), function(nm) {
  w <- weightings[[nm]]
  m2122 <- sum(w * matched$rate_2122) / sum(w)
  m2425 <- sum(w * matched$rate_2425) / sum(w)
  data.frame(weighting = nm,
             hrgs = sum(w > 0),
             weighted_mean_2122 = round(m2122, 1),
             weighted_mean_2425 = round(m2425, 1),
             index = round(m2425 / m2122, 4))
}))
bed_day_index$main <- bed_day_index$weighting == "el_plus_nel_long"

main_index <- bed_day_index$index[bed_day_index$main]
cat("HRGs matched (adult, positive rate in both years):", nrow(matched), "\n\n")
print(bed_day_index)
cat("\nGriffiths bed-day cost 2021/22:", bed_day_2122,
    "| re-priced to 2024/25 (main):", round(bed_day_2122 * main_index, 1), "\n")

ratio <- matched$rate_2425 / matched$rate_2122
cat("Per-HRG ratio, 10th to 90th percentile:",
    paste(round(quantile(ratio, c(0.1, 0.9)), 3), collapse = " to "), "\n")

write.csv(bed_day_index, "output/04_bed_day_index.csv", row.names = FALSE)
