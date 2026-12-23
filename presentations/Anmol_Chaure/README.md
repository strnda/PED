# Foodborne Zoonoses across EU explorer

Interactive Shiny dashboard linking salmonellosis and campylobacteriosis cases in EU/EEA countries to temperature and precipitation (ERA5), 2014–2023.

**Live app:** https://chaurea.shinyapps.io/foodbornezoonoses_explorer/

Final project for *Presentation of Environmental Data* (PED)

## What it does

- **Map:** weather variables= yearly mean temperature or precipitation; circles = cases count.
- **Dropdowns:** weather variable, disease, and circle size
  (cases vs country's own average, rate per 100,000, absolute cases).
- **Year slider** with play button to animate across years.
- **Click a country** to see line plots of cases, temperature and precipitation by year,
  plus a table of yearly values with CSV download.

## Data

| Data | Source | Years |
|---|---|---|
| Salmonellosis cases | ECDC Annual Reports 2018 and 2023, Table 1 (TESSy) | 2014–2023 |
| Campylobacteriosis cases | ECDC Annual Reports 2018 and 2022, Table 1 (TESSy) | 2014–2022 |
| Temperature, precipitation | ERA5 reanalysis via the [Open-Meteo Historical Weather API](https://open-meteo.com/en/docs/historical-weather-api) | 2014–2023 |
| Country borders | Eurostat GISCO via `giscoR` | – |

Case values were extracted from the report PDFs because the ECDC Surveillance Atlas
export was not working. For every year, the sum of countries matches the EU/EEA total
printed in the report.

## Repository structure

```
foodborne-zoonoses-eu/
├── app.R                          # the Shiny app
├── manifest.json                  # dependencies
├── data/
│   ├── ecdc_cases_2014_2023.csv   # cases + rates by disease, country, year
│   └── era5_country_yearly.rds    # cached yearly ERA5 climate per country
└── README.md
```
