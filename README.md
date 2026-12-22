# Building-level residential material stock and embodied carbon dataset for South Korea

Code repository accompanying **Seo et al., "Building-level residential material stock and embodied carbon dataset for South Korea"** (*Scientific Data*, 2026).

This study corrects omission and mixed-use attribution errors in official South Korean building registries at the individual building level and constructs a nationwide residential material stock (concrete- and steel-related) and cradle-to-gate (A1–A3) embodied carbon dataset. 
 
- **Manuscript DOI:** <https://doi.org/10.1038/s41597-026-08664-4>
 

## Public dataset

The released dataset is archived on Zenodo. 

- **Dataset DOI:** <https://doi.org/10.5281/zenodo.19059274>
- **Files:**
  - Regional GeoPackages (`<Province>_residential_stock_EC_v4_5_8.gpkg`, EPSG:5179 `MULTIPOLYGON`, 10,686,243 building footprints nationwide; 7,412,002 with positive residential material stock)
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
