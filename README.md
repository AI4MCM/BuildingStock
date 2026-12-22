# Building-level residential material stock and embodied carbon dataset for South Korea

Code repository accompanying **Seo et al., "Building-level residential material stock and embodied carbon dataset for South Korea"** (*Scientific Data*, 2026; dataset v4.5.8, EPSG:5179, 2023 resident population basis).

## Paper overview

This study corrects omission and mixed-use attribution errors in official South Korean building registries at the individual building level and constructs a nationwide residential material stock (concrete- and steel-related) and cradle-to-gate (A1–A3) embodied carbon dataset. Screening 10,686,243 building footprints across 17 provinces and 229 municipalities identifies 7,412,002 buildings containing residential floor space. Missing heights and floor areas are gap-filled using deep learning-based height estimation from Sentinel-1/2 imagery (BHE-Net) combined with statistical models, and residential portions of mixed-use buildings are isolated from floor-level usage records. The resulting inventory comprises 2.022 billion m² of above-ground residential GFA, 4,253.4 Mt of material stock (82.9 t per capita), and 531.6 MtCO₂eq of embodied carbon (10.4 tCO₂eq per capita), increasing residential GFA by 27.3%, material stock by 28.2%, and embodied carbon by 27.8% relative to the registry-only baseline.

- **Journal:** *Scientific Data* (2026)
- **Paper DOI:** <https://doi.org/10.1038/s41597-026-08664-4>
- **Citation:** Seo, B., Park, S., Lim, H., Moon, E.-J., Cai, B., Zheng, X., Wang, S. & Park, J. Building-level residential material stock and embodied carbon dataset for South Korea. *Scientific Data* (2026). <https://doi.org/10.1038/s41597-026-08664-4>

## Public dataset (Zenodo)

The released dataset is archived on Zenodo under Creative Commons Attribution 4.0 International (CC BY 4.0):

- **Dataset DOI:** <https://doi.org/10.5281/zenodo.19059274>
- **Files (20 total):**
  - 17 regional GeoPackages (`<Province>_residential_stock_EC_v4_5_8.gpkg`, EPSG:5179 `MULTIPOLYGON`, 10,686,243 building footprints nationwide; 7,412,002 with positive residential material stock)
  - `national_300m_residential_stock_EC_v4_5_8.tif` (two-band 300 m national raster of residential material stock and A1–A3 embodied carbon)
  - `provincial_summary_17.csv` (province-level totals and per-capita indicators across all 17 first-level administrative divisions)
  - `EPD_GWP_factors.csv` (Korean cradle-to-gate A1–A3 emission factors)

### Regional GeoPackage attributes

Each regional GeoPackage contains `fid`, `geom` (EPSG:5179 `MULTIPOLYGON`), and 12 building-level attributes:

| Field | Description | Unit / Type |
| --- | --- | --- |
| `ArcheType` | Building classification (`SF-WL-low`, `MF-WL-low`, `MF-WL-high`, `MF-PC-low`, or `NonResidential` for mixed-use/other and non-residential records) | TEXT |
| `FootprintArea_m2` | Building-footprint polygon area in EPSG:5179 | m² (REAL) |
| `Height_gf_m` | Observed or estimated building height (Building Registry or NASA GEDI `rh95` reference height; archetype-calibrated BHE-Net estimate where unavailable; `NULL` where unavailable or masked) | m (REAL; nullable) |
| `Stories_gf` | Observed or gap-filled number of above-ground stories, rounded to integer >= 1 (`NULL` where unavailable or masked) | stories (INTEGER; nullable) |
| `GrossFloorArea_gf_m2` | Observed or gap-filled total gross floor area | m² (REAL) |
| `ResidFloorArea_gf_m2` | Estimated above-ground gross floor area attributed to residential use | m² (REAL) |
| `Stock_GF_Resid` | Total residential material stock (`Stock_GF_Concrete_Resid + Stock_GF_Steel_Resid`) | kg (REAL) |
| `Stock_GF_Concrete_Resid` | Residential concrete-related material stock | kg (REAL) |
| `Stock_GF_Steel_Resid` | Residential steel-related material stock | kg (REAL) |
| `EC_GF_Resid` | Total residential product-stage (A1–A3) embodied carbon | kg CO₂eq (REAL) |
| `EC_GF_Concrete_Resid` | Residential concrete-related product-stage (A1–A3) embodied carbon | kg CO₂eq (REAL) |
| `EC_GF_Steel_Resid` | Residential steel-related product-stage (A1–A3) embodied carbon | kg CO₂eq (REAL) |

> **Note on public-release masking:** Model calibration, validation metrics, and aggregate statistics in the accompanying manuscript are based on the full internal analysis dataset. In the publicly released GeoPackages, restricted and security-sensitive data are excluded.

## Repository structure

| Path | Description |
| --- | --- |
| `BHE-Net/` | PyTorch dual-branch Sentinel-1/2 building-height inference (`infer_korea_tiles.py`, `model/Unet.py`, `dataloader/sentinel.py`, `utils/inference_bh.py`) |
| `MART_Common.R` | Shared administrative-division constants and Building Registry residential use-code definitions |
| `BHENET_3_MIandEC.R` | Main R pipeline for story-count and GFA gap-filling, residential floor-area attribution, material-intensity modeling, material stock, and A1–A3 embodied carbon estimation |
| `Residential_attribution_v458_submitted_formula.R` | Title-level and polygon-level residential floor-area attribution functions |
| `MI_category_total_common.R` | Shared helpers and schema definitions for category-total (concrete- and steel-related) material-intensity models |
| `build_MI_category_total_models.R` | Fits the category-total material-intensity regression models from construction quantity records |
| `check_mixed_use.R` | Verification script replaying mixed-use/other category-model expressions |
| `plot_province.py` | Provincial 300 m gridded map generator for residential material stock or embodied carbon from the released GeoPackages |

## Software environment

- **R:** v4.3.3 (`sf` 1.0-19, `terra` 1.8-5, `ranger` 0.18.0, `data.table`, `dplyr`, `arrow`, `exactextractr`, `readxl`, `openxlsx`)
- **Python:** v3.12+ compatible (`numpy`, `pandas`, `geopandas`, `pyogrio`, `matplotlib`; PyTorch + `rasterio` for `BHE-Net/` satellite inference)

## Usage

Render provincial 300 m stock or embodied-carbon maps from the released Zenodo GeoPackages:

```sh
python plot_province.py ../03_zenodo_v458 --out ../maps
python plot_province.py ../03_zenodo_v458 --region Sejong --variable carbon --out ../maps
```

## Funding

This research was supported by the National Research Foundation of Korea (RS-2023-00261884).

## Contact

- **Corresponding author:** Jooyoung Park
- **Affiliation:** Institute of Civil and Environmental Engineering, Seoul National University, Seoul, Republic of Korea
- **Email:** jy_park@snu.ac.kr
