# Re-pricing the Griffiths–Saville nurse staffing cost-effectiveness estimates

Re-prices the published cost per QALY of eliminating nurse understaffing (Griffiths et al. 2025, NIHR HSDR 13(25); Saville et al. 2026, BMJ Quality & Safety) to current prices, and sets the results against comparators: NICE thresholds, estimates of NHS marginal productivity, and cost-effectiveness of NICE-recommended public health interventions.

Status: in development. No results yet.

## Scope

- Staffing estimates are taken from Saville et al. (2026) Tables 3–5. These match the monograph's Tables 24–26; where the monograph's text differs from its tables, the tables are used.
- Rows: eliminating all understaffing (registered nurses and nursing assistants combined) and registered nurse understaffing only, plus sensitivity scenarios to be confirmed.
- Staff costs are re-priced by two routes, reported side by side: the ratio of like-for-like Unit Costs of Health and Social Care hourly costs (2022 and 2025 editions), and the NHS cost inflation index (pay).
- Excess bed-day costs use National Tariff 2021/22 long-stay payments, the source cited by Griffiths et al.

## What this does not estimate

- The cost of a nurse-to-patient ratio or of a staffing establishment. The original counterfactual is each ward's own mean staffing.
- National totals or budget impact.
- Causal effects. The underlying staffing–outcome estimates are observational.

## Layout

```
R/          analysis scripts, run in numbered order
data/       inputs extracted from sources, each value with its source file, table or cell reference
output/     tables and figures produced by the scripts
QALY docs/  source documents (not tracked; see SOURCES.md)
```

## Sources

See [SOURCES.md](SOURCES.md). Source documents are not included in the repository. Each entry gives a DOI or URL from which it can be obtained.
