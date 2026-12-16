# Analysis code

Code for the models, scenarios, validation, maps and figures behind Woodland Opportunities. No raw data are included.

## Setup

Run the scripts from the top folder of this repository, after setting:

- `WO_DATA_DIR`: folder holding the input data and, later, the model outputs (default `model_data`)
- `WO_APP_DIR`: the app folder, where app-ready files are written (default: the current folder)
- `WO_PAPER_DIR`: folder for figures and supplementary files (default `paper`)

## Inputs (not included)

| File, relative to `WO_DATA_DIR` | Contents |
|---|---|
| `data/final/combined/2km_res_combined_data.rds` | Tetrad-level land cover, woodland, topography and road variables |
| `data/raw/bird/Woodland_bird_atlas_data.rds` | Bird Atlas 2007-11 tetrad data (available from BTO) |
| Trees Outside Woodland map layers | Forest Research National Trees Outside Woodland map |
| `dj_data/LNRS/` | Local Nature Recovery Strategy and other strategic area boundaries |
| `Wader_Zonal_Map.csv` | Breeding wader sensitivity scores |

Climate layers are downloaded from WorldClim by scripts 01a and 01b.

The assembly of `2km_res_combined_data.rds` from the original environmental datasets is not included here.

## Run order

| Script | Purpose |
|---|---|
| `01a`, `01b` | Download March-July climate (current and 2061-2080) |
| `02`, `03` | Add climate and elevation to the tetrad data; fill coastal gaps |
| `04` | Trees outside woodland cover per tetrad |
| `00_formulas.R` | Model formulas and cross-validation functions (sourced by others) |
| `05` | Fit the nine Great Britain models |
| `06` | Validate them with random five-fold cross-validation (Table 3) |
| `07` | England models with and without trees outside woodland: validation (Table 5) and species retained |
| `08`, `08b`, `09` | Generate and predict the woodland expansion scenarios |
| `10` | Predict the trees outside woodland scenarios (England) |
| `11a`, `11b` | Climate novelty (Figure 1 and app) |
| `12a`-`12g` | Prepare app data: areas, rasters, indices and wader layers |
| `13` | Case study summaries |
| `14a`-`14c` | Manuscript figures |
| `15` | Example results workbook (supplementary material) |

R packages are loaded at the top of each script.
