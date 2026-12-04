# Re-pricing the Griffiths–Saville nurse staffing cost-effectiveness estimates

Re-prices the published cost per QALY of eliminating nurse understaffing (Griffiths et al. 2025, NIHR HSDR 13(25); Saville et al. 2026, BMJ Quality & Safety 35:8–17) from 2021/22 to 2024/25 prices, and sets the results against comparators: NICE thresholds, estimates of what NHS spending buys at the margin, NICE public health guidance, and NICE recommendations on other acute care staffing.

Only prices change. The health effects, QALYs and effects on length of stay and readmission are as published.

## Main results (2024/25 prices)

| Scenario | Published (2021/22) | Route A (main) | Route B (sensitivity) |
|---|---|---|---|
| Eliminate all days below the ward's own mean (RNs and nursing assistants) | £2,778 | £3,089 | £3,205 |
| Registered nurse shortfall only | £3,532 | £3,886 | £4,075 |
| All deaths avoided assumed to be in people aged over 80 | £5,466 | £6,079 | £6,306 |

Cost per QALY gained, staff costs only. After savings from shorter stays, fewer readmissions and less sickness absence, the main scenario has a net saving of £396 per admission (route A), mostly as bed-days released rather than cash. All scenarios are in `output/05_repriced.csv`.

## Method in brief

- **Staff costs.** Route A (main): ratio of like-for-like hourly costs for hospital nurses in the *Unit Costs of Health and Social Care* 2022 and 2025 editions (Table 11.2.2, including overheads, excluding qualifications): RN +10.0%, nursing assistant +14.1%, combined +11.2%. Route B (sensitivity): NHS Cost Inflation Index, pay, 2022/23 to 2024/25: +15.4%.
- **Bed-days and readmissions.** Long-stay (excess bed-day) payments per HRG in the 2021/22 National Tariff and the 2024/25 NHS Payment Scheme, averaged with fixed 2021/22 activity weights: +15.5%.
- **Comparators.** Uprated to 2024/25 with the NHS Cost Inflation Index (overall), chained to the HCHS pay and prices index before 2014/15, with the GDP deflator as a check. NICE threshold ranges and the public health medians are shown as reported.

## What this does not estimate

- The cost of a nurse-to-patient ratio or of a staffing establishment. The counterfactual is each ward's own mean staffing.
- National totals or budget impact.
- Causal effects. The underlying staffing–outcome estimates are observational.

## Running the analysis

Requires R with the `tidyverse` packages (including `readxl`). Open `QALY_reprice.Rproj` and run the scripts in order:

| Script | What it does | Output |
|---|---|---|
| `R/01_reproduce_base.R` | Rebuilds the published main and over-80s results from the inputs | `output/01_reproduce_base.csv` |
| `R/02_pay_index.R` | Hourly costs by band; route A and route B pay indices | `output/02_hourly_costs.csv`, `output/02_pay_index.csv` |
| `R/03_extract_long_stay.R` | Reads long-stay payments and HRG activity from the NHS England workbooks | `data/long_stay_rates_hrg.csv` |
| `R/04_bed_day_index.R` | Activity-weighted bed-day index | `output/04_bed_day_index.csv` |
| `R/05_reprice.R` | Re-prices every published scenario under both routes | `output/05_repriced.csv` |
| `R/06_comparators.R` | Uprates comparators to 2024/25 prices | `output/06_comparators.csv`, `output/06_price_index.csv` |

`R/03` needs the source workbooks in `QALY docs/`, which is not tracked. Its output is included in `data/`, so the other scripts run without them.

## Layout

```
R/          analysis scripts, run in numbered order
data/       inputs extracted from sources, each value with its source file and table, page or cell reference
output/     tables produced by the scripts
QALY docs/  source documents (not tracked; see SOURCES.md)
```

## Sources

See [SOURCES.md](SOURCES.md). Source documents are not included in the repository. Each entry gives a DOI or URL from which it can be obtained.

## Licence

- **Code** (`R/`): MIT licence; see [LICENSE.md](LICENSE.md).
- **Data and outputs** (`data/`, `output/`): [Creative Commons Attribution 4.0 (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/). Values taken from published sources remain subject to those sources' terms; see [SOURCES.md](SOURCES.md).
