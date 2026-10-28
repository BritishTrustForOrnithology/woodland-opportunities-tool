# Woodland Opportunities

An interactive R Shiny tool that supports early-stage exploration of the potential consequences of woodland creation and tree planting. It shows how nine declining woodland bird species could respond to hypothetical woodland-expansion and trees-outside-woodland scenarios, under current and 2061â€“2080 climate, and lets users compare places, draw their own areas and download results.

The scenarios are consistent hypothetical tests. They do not show where planting is suitable and are not recommendations for specific sites.

Developed at the British Trust for Ornithology (BTO).

**Live app:** https://bto-scotland.shinyapps.io/Woodland-opportunities/

## Run it locally

Install R and these CRAN packages:

```r
install.packages(c(
  "shiny", "bslib", "leaflet", "leaflet.extras", "sf", "dplyr", "readr",
  "htmltools", "terra", "purrr", "jsonlite", "ggplot2", "tidyr", "tibble"
))
```

Then, from the top-level folder of this repository:

```r
shiny::runApp(".")
```

An internet connection is needed for the map backgrounds (OpenStreetMap and Esri).

## Folder structure

| Path | Contents |
| --- | --- |
| `app.R` | User interface and server |
| `R/` | Loaded automatically by Shiny before `app.R`: `01_setup_data.R` (packages, data loading, validation), `02_theme.R` (theme, CSS), `03_functions.R` (map layers, calculations, help text) |
| `www/` | Image assets |
| `data/lookups/` | Lookup tables |
| `data/strategic/` | Strategic-area boundaries and summaries |
| `data/rasters/we/` | Woodland expansion rasters |
| `data/rasters/tow/` | Trees outside woodland rasters (England) |
| `data/rasters/waders/` | Breeding-wader class rasters |
| `data/rasters/climate/` | Climate novelty raster |
| `data/case_studies/` | Summary data behind the charts on the Case studies tab |

Do not rename files within `data/`: their relative paths are stored in the lookup tables and checked when the app starts.

## Deploying

```r
rsconnect::deployApp(appDir = ".")
```

## Data and method notes

Predictions come from species-specific negative binomial generalised additive models fitted to Bird Atlas 2007â€“11 tetrad data. They are statistical associations, not demonstrations that woodland creation causes the predicted change, and they do not include every factor that affects bird populations. See the app's Limitations panels.

Breeding-wader layers are derived from Calladine et al. (2022), *Journal for Nature Conservation* 70, 126267.

## Contact

david.jarrett@bto.org
