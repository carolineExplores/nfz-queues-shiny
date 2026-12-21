# NFZ – Healthcare Access & Data Quality (R Shiny)

Portfolio application built in **R and Shiny** on top of the open Polish National Health Fund (NFZ) API (`app-itl-api/queues`), combining geospatial visualization (`leaflet`, `plotly`) with data-quality auditing and source-artifact handling.

- **Live demo (shinyapps.io):** (https://carolineexplores.shinyapps.io/nfz-kolejki-audyt/)

## Key Features
- **Filters & clean labels:** filter by specialty (decoupling UI labels such as *Okulista* from underlying cache values), voivodeship (TERYT), and case urgency (stable / urgent).
- **Waiting-time distribution:** KPI cards, summary notes with median, mean, IQR, zero-report share, and `NA` rates, plus an interactive horizontal bar chart (`plotly`) with voivodeship names.
- **Provider map (`leaflet`):** two-level view (voivodeship-level summaries drilling down into clustered facilities on click) with a responsive legend.
- **Data-quality module:** audits `NA` values, empty strings, zero reports (`is_zero_report`), cross-query overlap (`has_multi_benefit_overlap`), and profile mismatches (`query_profile_mismatch`) — flagged rather than silently dropped from the cache.
- **Data explorer & methodology:** searchable table (`DT`) alongside statistical assumptions and API limitations.

## Architecture & Project Layout
```text
.
├── app.R                 # UI, reactive logic, plots, map, and quality audit
├── R/
│   ├── fetch_nfz_api.R   # API retrieval, pagination, and RDS cache updates
│   └── validate_data.R   # artifact flags and data-quality summary tables
└── data/
    ├── voivodeships.rds  # voivodeship boundaries (TERYT)
    └── nfz_cache.rds     # local cache (optional, depending on file size)
```
## Data Updates & Local Run
Install required packages: shiny, bslib, dplyr, tibble, plotly, DT, leaflet, sf.

Run the app from the project root:

R
shiny::runApp()
Refreshing data: the sidebar button is intended for quick single-query fetches (capped by page limit); full multi-specialty backfills should be run in the R console via update_nfz_cache_multi().

## Methodological Limitations
- **The NFZ endpoint requires paginated requests with a fixed record cap (limit = 20).
- **Raw waiting-time figures are not demographically standardized (e.g., by population size or age structure).
- **On shinyapps.io, local writes to the cache file do not persist across container restarts.
