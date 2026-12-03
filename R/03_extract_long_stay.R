# Extract per-HRG long-stay (excess bed-day) payments from the 2021/22 and 2024/25
# tariff workbooks, and 2021/22 HRG activity from the National Schedule of NHS Costs.
# Requires the source workbooks in "QALY docs/" (not tracked); writes data/long_stay_rates_hrg.csv.

library(readxl)

src <- "QALY docs"
hrg_pattern <- "^[A-Z]{2}[0-9]{2}[A-Z]$"

# File 19: 2021/22 National Tariff Annex A, tab "1 APC & OPROC".
# HRG code in column B, per-day long-stay payment in column K, data from row 4.
t2122 <- read_excel(file.path(src, "19_21-22NT_Annex A_18Nov21.xlsx"),
                    sheet = "1 APC & OPROC", range = "B4:K5000",
                    col_names = FALSE, col_types = "text")
t2122 <- data.frame(hrg = t2122[[1]],
                    rate_2122 = suppressWarnings(as.numeric(t2122[[10]])))

# File 23: 2023/25 NHS Payment Scheme Annex A, 2024/25 prices, tab "1 APC & OPROC".
# HRG code in column B, per-day long-stay payment in column I, data from row 7.
t2425 <- read_excel(file.path(src, "23_23-25NHSPS_Annex-A_2024-25.xlsx"),
                    sheet = "1 APC & OPROC", range = "B7:I5000",
                    col_names = FALSE, col_types = "text")
t2425 <- data.frame(hrg = t2425[[1]],
                    rate_2425 = suppressWarnings(as.numeric(t2425[[8]])))

# File 06: National Schedule of NHS Costs 2021/22 v4, tab "Total HRGs".
# HRG code in column A, elective activity (FCEs) in column F,
# non-elective long-stay activity (FCEs) in column I, data from row 7.
act <- read_excel(file.path(src, "06_2_National_schedule_of_NHS_costs_FY21-22_v4.xlsx"),
                  sheet = "Total HRGs", range = "A7:I5000",
                  col_names = FALSE, col_types = "text")
act <- data.frame(hrg = act[[1]],
                  activity_el_2122       = suppressWarnings(as.numeric(act[[6]])),
                  activity_nel_long_2122 = suppressWarnings(as.numeric(act[[9]])))

t2122 <- t2122[!is.na(t2122$hrg) & grepl(hrg_pattern, t2122$hrg), ]
t2425 <- t2425[!is.na(t2425$hrg) & grepl(hrg_pattern, t2425$hrg), ]
act   <- act[!is.na(act$hrg) & grepl(hrg_pattern, act$hrg), ]

long_stay <- merge(t2122, t2425, by = "hrg", all = TRUE)
long_stay <- merge(long_stay, act, by = "hrg", all.x = TRUE)
long_stay <- long_stay[order(long_stay$hrg), ]

write.csv(long_stay, "data/long_stay_rates_hrg.csv", row.names = FALSE)

cat("HRGs with a 2021/22 rate:", sum(!is.na(long_stay$rate_2122)), "\n")
cat("HRGs with a 2024/25 rate:", sum(!is.na(long_stay$rate_2425)), "\n")
cat("HRGs with both:", sum(!is.na(long_stay$rate_2122) & !is.na(long_stay$rate_2425)), "\n")
