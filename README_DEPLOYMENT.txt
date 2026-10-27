WOODLAND OPPORTUNITIES — DEPLOYMENT PACKAGE

This folder contains the complete Shiny app and its deployment data. Keep
app.R at the top level and start or deploy the app from this folder.

FOLDER STRUCTURE
----------------
app.R                User interface and server
R/                   Loaded automatically by Shiny before app.R, in order:
                     01_setup_data.R (packages, data loading, validation),
                     02_theme.R (theme, CSS, scripts),
                     03_functions.R (map layers, calculations, help text)
www/                 App image assets
data/lookups/        Lookup tables used by the app
data/strategic/      Strategic-area boundaries and summaries
data/rasters/we/     Woodland Expansion rasters
data/rasters/tow/    Trees Outside Woodland rasters
data/rasters/waders/ Breeding-wader class rasters
data/rasters/we/uncertainty/
                     Share of model resamples in which each species'
                     abundance increases under each Woodland Expansion
                     scenario (confidence layers; species only)
data/case_studies/   Summary tables quoted on the Case studies tab

Within the Woodland Expansion and Trees Outside Woodland raster folders,
baseline abundance and predicted change rasters are kept separately. Current
and future in the filenames mean the current and 2061–2080 climate periods.

RUN LOCALLY
-----------
Install R and these CRAN packages:

shiny, bslib, leaflet, leaflet.extras, sf, dplyr, readr, htmltools, terra,
purrr, jsonlite, ggplot2, tidyr, tibble

Set the R working directory to this folder and run:

shiny::runApp(".")

DEPLOY
------
Deploy this whole folder using the method required by the hosting service. For
example, with rsconnect installed and configured:

rsconnect::deployApp(appDir = ".")

The rsconnect package is required to deploy from R but is not used while the
app is running. Account-specific rsconnect metadata is deliberately omitted.

EXTERNAL SERVICES
-----------------
All prediction rasters, lookups and strategic-area data used by the app are
included. The map background uses online OpenStreetMap and Esri tile services,
so an internet connection is required for the basemap. Prediction layers and
calculations do not read data from outside this folder.

Do not rename files within data: their exact relative paths are stored in the
lookup objects and checked when the app starts.
