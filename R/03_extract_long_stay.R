# Extract per-HRG long-stay (excess bed-day) payments from the 2021/22 and 2024/25
# tariff workbooks, and 2021/22 HRG activity from the National Schedule of NHS Costs.
# Requires the source workbooks in "QALY docs/" (not tracked); writes data/long_stay_rates_hrg.csv.

library(tidyverse)
library(readxl)

src <- "QALY docs"
hrg_pattern <- "^[A-Z]{2}[0-9]{2}[A-Z]$"

# Read a fixed range of a workbook sheet as text, with columns named x1, x2, ...
read_range <- function(file, sheet, range) {
  read_excel(file.path(src, file), sheet = sheet, range = range,
             col_names = FALSE, col_types = "text",
             .name_repair = ~ paste0("x", seq_along(.x)))
}
as_num <- function(x) suppressWarnings(as.numeric(x))

# File 19: 2021/22 National Tariff Annex A, tab "1 APC & OPROC".
# HRG code in column B, per-day long-stay payment in column K, data from row 4.
t2122 <- read_range("19_21-22NT_Annex A_18Nov21.xlsx", "1 APC & OPROC", "B4:K5000") |>
  transmute(hrg = x1, rate_2122 = as_num(x10))

# File 23: 2023/25 NHS Payment Scheme Annex A, 2024/25 prices, tab "1 APC & OPROC".
# HRG code in column B, per-day long-stay payment in column I, data from row 7.
t2425 <- read_range("23_23-25NHSPS_Annex-A_2024-25.xlsx", "1 APC & OPROC", "B7:I5000") |>
  transmute(hrg = x1, rate_2425 = as_num(x8))

# File 06: National Schedule of NHS Costs 2021/22 v4, tab "Total HRGs".
# HRG code in column A, elective activity (FCEs) in column F,
# non-elective long-stay activity (FCEs) in column I, data from row 7.
act <- read_range("06_2_National_schedule_of_NHS_costs_FY21-22_v4.xlsx", "Total HRGs", "A7:I5000") |>
  transmute(hrg = x1,
            activity_el_2122       = as_num(x6),
            activity_nel_long_2122 = as_num(x9))

# Keep rows whose first column is an HRG code
keep_hrgs <- function(df) filter(df, !is.na(hrg), str_detect(hrg, hrg_pattern))

long_stay <- full_join(keep_hrgs(t2122), keep_hrgs(t2425), by = "hrg") |>
  left_join(keep_hrgs(act), by = "hrg") |>
  arrange(hrg)

write_csv(long_stay, "data/long_stay_rates_hrg.csv")

cat("HRGs with a 2021/22 rate:", sum(!is.na(long_stay$rate_2122)), "\n")
cat("HRGs with a 2024/25 rate:", sum(!is.na(long_stay$rate_2425)), "\n")
cat("HRGs with both:", sum(!is.na(long_stay$rate_2122) & !is.na(long_stay$rate_2425)), "\n")
