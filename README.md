# Dark Fishing Vessel Analysis

![Global Fishing Watch](images/GFW-map-2026-11-25T06-37-54.png)
<p align="center">
  <a href="[https://globalfishingwatch.org/our-map/]">Map of publicly-tracked fishing effort the United States Exclusive Economic Zone in 2026, via Global Fishing Watch</a>
</p>

## About
This repository contains data and code for an analysis and [blog post](https://cllorey.github.io/fishing-effort-analysis/reports/blog-post.html) investigating the proportion of dark fishing vessels between 2017 and 2025 in ten countries with the highest fishing effort per Paolo et al, 2024. 

## Repository Structure

```
fishing-effort-analysis
├── README.md
├── _quarto.yml 
├── data/       
├── docs/       
├── images/       
├── output/     
├── R/          
└── reports/
    └── blog-post.qmd

```

## Data Access
Synthetic Aperture Radar (SAR) satellite detections of publicly tracked and non-publicly tracked fishing vessels between 2017 and 2025 was retrieved from [Global Fishing Watch](https://globalfishingwatch.org/our-apis/) using the 4Wings API. Data files:
* `data/raw_counts.csv`
* `output/clean_data.csv`

## Authors
[Courtney Lorey](https://github.com/cllorey), Bren School of Environmental Science & Management, University of California, Santa Barbara

## References

Global Fishing Watch. 2026, updated daily. 4Wings API v3, 2017-2025. Data set accessed 2026-12-05 at [https://globalfishingwatch.org/our-apis/](https://globalfishingwatch.org/our-apis/). 4Wings API v3 documentation accessed via [https://globalfishingwatch.org/our-apis/documentation/docs/v3/4wings](https://globalfishingwatch.org/our-apis/documentation/docs/v3/4wings).

Paolo, Fernando S., David Kroodsma, Jennifer Raynor, et al. “Satellite Mapping Reveals Extensive Industrial Activity at Sea.” Nature 625, no. 7993 (2024): 85–91. [https://doi.org/10.1038/s41586-023-06825-8](https://doi.org/10.1038/s41586-023-06825-8).