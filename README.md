# Dark Fishing Vessel Analysis

![Global Fishing Watch](images/GFW-map-2026-11-25T06-37-54.png)
<p align="center">
  <a href="[https://globalfishingwatch.org/our-map/]">Map of publicly-tracked fishing effort the United States Exclusive Economic Zone in 2026, via Global Fishing Watch</a>
</p>

## About
This repository contains data and code for an analysis and [blog post](https://cllorey.github.io/fishing-effort-analysis/reports/blog-post.html) investigating the relationship between government effectiveness and the prevalence of dark fishing vessels. 

## Repository Structure

```
fishing-effort-analysis
├── _quarto.yml 
├── .gitignore
    └── data
        ├── World_EEZ_v12_20231025
        ├── raw_gdp.csv
        ├── raw_sar_file.csv
        ├── raw_vessel_presence.csv
        └── wgidataset_with_sourcedata-2026.csv        
├── README.md
├── data/       
├── docs/       
├── images/       
├── output/ 
    ├── clean_gdp.csv
    ├── clean_model_data.csv
    └── clean_sar_plot_data.csv      
├── R/   
    ├── data_cleaning.R
    └── scratch       
└── reports/
    └── blog-post.qmd
```

## Data Access
Synthetic Aperture Radar (SAR) satellite detections of publicly tracked and non-publicly tracked fishing vessels between 2017 and 2025 was retrieved from [Global Fishing Watch](https://globalfishingwatch.org/our-apis/) using the 4Wings API. Data files:
* `data/raw_sar_file.csv`
* `output/clean_sar_plot_data.csv`

AIS-detected vessel presence data from 2025 was retrieved from [Global Fishing Watch](https://globalfishingwatch.org/our-apis/) using the 4Wings API. Data files:
* `data/raw_vessel_presence.csv`

Worldwide Governance Indicator data on Government Effectiveness between 2017 and 2025 was downloaded from the [World Bank Group](https://www.worldbank.org/en/publication/worldwide-governance-indicators/documentation). Data files:
* `wgidataset_with_sourcedata-2026.csv`

GDP per capita data between 2017 and 2025 was retrieved using the [World Bank World Development Indicator (WDI) package in R](https://github.com/vincentarelbundock/WDI). Data files:
* `data/raw_gdp.csv`
* `output/clean_gdp.csv`

Global Exclusive Economic Zone (EEZ) boundaries (v12) were downloaded from [marineregions.org](https://www.marineregions.org/downloads.php). Data files:
* `data/World_EEZ_v12_20231025/eez_v12.shp`


## Authors
[Courtney Lorey](https://github.com/cllorey), Bren School of Environmental Science & Management, University of California, Santa Barbara

## References

Arel-Bundock, V. (2026). WDI: World Development Indicators and Other World Bank Data (R package version 2.8.0) [Computer software]. [https://CRAN.R-project.org/package=WDI](https://CRAN.R-project.org/package=WDI)

Flanders Marine Institute (2023). Maritime Boundaries Geodatabase, version 12. Available online at https://www.marineregions.org/. https://doi.org/10.14284/628

Global Fishing Watch. 2026, updated daily. 4Wings API v3, 2017-2025. Data set accessed 2026-12-05 at [https://globalfishingwatch.org/our-apis/](https://globalfishingwatch.org/our-apis/). 4Wings API v3 documentation accessed via [https://globalfishingwatch.org/our-apis/documentation/docs/v3/4wings](https://globalfishingwatch.org/our-apis/documentation/docs/v3/4wings).

Paolo, Fernando S., David Kroodsma, Jennifer Raynor, et al. “Satellite Mapping Reveals Extensive Industrial Activity at Sea.” Nature 625, no. 7993 (2024): 85–91. [https://doi.org/10.1038/s41586-023-06825-8](https://doi.org/10.1038/s41586-023-06825-8).

Worldwide Governance Indicators, 2026 Update, World Bank. Government Effectiveness. [https://www.worldbank.org/en/publication/worldwide-governance-indicators/documentation](https://www.worldbank.org/en/publication/worldwide-governance-indicators/documentation). Accessed on [12/09/2026]

