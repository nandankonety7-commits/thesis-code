# Fragmented Tongues, Unequal States? Linguistic Diversity and Public Goods Provision in India

Honors thesis examining the relationship between linguistic diversity and public goods provision across Indian states. Uses panel data and two-way fixed effects to estimate whether linguistically fragmented states spend more on education and healthcare — and whether that spending translates into development gains.

**Author:** Nandan Konety
**Institution:** University of North Carolina at Chapel Hill (Economics & Political Science)
**Advisor:** Evelyne Huber

## Research Question

Does linguistic diversity affect how Indian states allocate public spending on education and healthcare? And does higher spending in diverse states produce proportionate improvements in economic outcomes?

## Data Sources

| Source | Variables | Coverage |
|--------|-----------|----------|
| Census of India 2001 & 2011, Table C-16 | Mother tongue populations → Herfindahl-based linguistic fractionalization indices | All states |
| Census of India 2011, Table C-1 | Religious community populations → religious fractionalization | All states |
| Census of India 2011, Primary Census Abstracts | Age structure, urbanization, literacy | All states |
| Reserve Bank of India / CSO | Net State Domestic Product (NSDP), constant prices | 2004–2024 |
| National Health Accounts (NHA) | Government health expenditure as % of GSDP | 2014–2020 |
| RBI / Ministry of Finance | State education expenditure as % of GSDP | State-level panel |

All data is publicly available from government statistical sources.

## Methods

- **Herfindahl-based fractionalization indices** constructed from Census mother tongue data (2001 and 2011)
- **Two-way fixed effects** (state + year) panel regressions
- **Mediation analysis** to test whether spending mediates the diversity → development relationship
- **Robustness checks** including alternative fractionalization measures and sample restrictions

## Code Structure

The analysis is contained in a single, well-documented R script (`Konety_thesis_analysis.R`) organized into 16 sections:

| Section | Description |
|---------|-------------|
| 0–1 | Packages and configuration |
| 2 | Helper functions (name cleaning, merging) |
| 3–5 | Linguistic fractionalization index construction (2001 & 2011 Census) |
| 6 | GDP/NSDP panel construction |
| 7–8 | Religious fractionalization and demographic controls |
| 9 | Public spending data (education and health) |
| 10–11 | Summary statistics and missingness diagnostics |
| 12–14 | Main regressions: fractionalization → growth, education spending, health spending |
| 15–16 | Auxiliary regressions and robustness checks |

## Key Findings

- Linguistically fractionalized states spend **more** on education and healthcare (β > 0)
- However, this higher spending does **not** produce proportionate development gains
- Results suggest an **implementation gap** between resource allocation and realized service delivery in diverse political economies

## How to Run

1. Clone this repository
2. Set `DATA_ROOT` and `RESULTS_DIR` in the CONFIG section (Section 1) of `Konety_thesis_analysis.R`
3. Place the required data files in the appropriate subdirectories under `DATA_ROOT` (see paths in Section 1)
4. Source the full script in R:

```r
source("Konety_thesis_analysis.R")
```

Output (regression tables and coefficient plots) will be saved as `.png` files to `RESULTS_DIR`.

## Requirements

R packages: `fixest`, `modelsummary`, `readxl`, `tidyverse`, `sf`, `rnaturalearth`, `corrplot`, `gt`, `kableExtra`
