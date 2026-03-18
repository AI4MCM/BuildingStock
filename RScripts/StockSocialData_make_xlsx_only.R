#!/usr/bin/env Rscript
# Build StockSocialData outputs from existing regional v4_5_3 GPKG files.
# - No MI/EC recalculation
# - Writes Korea-level XLSX (and optional region XLSX)

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(sf)
  library(openxlsx)
  library(readxl)
  library(pbapply)
})

get_script_dir <- function() {
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_idx <- grep(file_arg, cmd_args)
  if (length(file_idx) > 0) {
    return(dirname(normalizePath(sub(file_arg, "", cmd_args[file_idx[1]]))))
  }
  frame_file <- sys.frames()[[1]]$ofile
  if (!is.null(frame_file)) {
    return(dirname(normalizePath(frame_file)))
  }
  normalizePath(getwd())
}

SCRIPT_DIR <- get_script_dir()
BUILDINGMI_DIR <- normalizePath(file.path(SCRIPT_DIR, ".."), mustWork = FALSE)
BUNDLE_ROOT <- normalizePath(file.path(BUILDINGMI_DIR, "..", "..", "..", ".."), mustWork = FALSE)
BUNDLE_PATH <- function(...) {
  normalizePath(file.path(BUNDLE_ROOT, ...), mustWork = FALSE)
}
source(file.path(SCRIPT_DIR, "MART_Common.R"))

# -------------------------------
# Configuration
# -------------------------------
VER <- "4_5_3"
path_out <- BUNDLE_PATH("Users", "parkseongjun", "Dropbox", "Sustainable AI", "Analysis", "Output")
path_MART_GIS <- BUNDLE_PATH("Users", "parkseongjun", "BDMI", "R", "data", "GPKG_19June2025_unet_pinn_v6")
grdp_gpkg <- BUNDLE_PATH("Users", "parkseongjun", "BDMI", "BuildingMI", "GRDP", "GRDP_2021.gpkg")
mart_parquet <- BUNDLE_PATH("Users", "parkseongjun", "Dropbox", "Sustainable AI", "Data", "MART", "MART_June2023_Attributes_ByTitlePK_18Nov2025.parquet")

CLI_ARGS <- commandArgs(trailingOnly = TRUE)
WRITE_REGION_XLSX <- TRUE
REBUILD_REGION_XLSX <- ("--new" %in% CLI_ARGS) || ("--rebuild-region" %in% CLI_ARGS)
SKIP_EXISTING_REGION_XLSX <- !REBUILD_REGION_XLSX
start_region_arg <- grep("^--start-region=", CLI_ARGS, value = TRUE)
START_REGION <- if (length(start_region_arg) > 0) {
  sub("^--start-region=", "", start_region_arg[1])
} else {
  NA_character_
}

pbapply::pboptions(type = if (interactive()) "timer" else "txt", style = 3)

if (!dir.exists(path_out)) dir.create(path_out, recursive = TRUE)
if (!file.exists(grdp_gpkg)) stop("Missing GRDP gpkg: ", grdp_gpkg)
if (!file.exists(mart_parquet)) stop("Missing MART parquet: ", mart_parquet)

get_building_gpkg <- function(region_name) {
  file.path(path_MART_GIS, paste0(region_name, "_buildingSHP_MARTinfo_v", VER, ".gpkg"))
}
atomic_write_xlsx <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(
    pattern = paste0(tools::file_path_sans_ext(basename(path)), "_tmp_"),
    tmpdir = dirname(path),
    fileext = ".xlsx"
  )
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  openxlsx::write.xlsx(x, tmp)
  if (file.exists(path)) unlink(path, force = TRUE)
  if (!file.rename(tmp, path)) {
    ok <- file.copy(tmp, path, overwrite = TRUE)
    if (!isTRUE(ok)) stop("Failed to finalize xlsx write: ", path)
    unlink(tmp, force = TRUE)
  }
  invisible(path)
}
intersect_sgg_subset <- function(buildingSHP, SGG_sf) {
  hit_idx <- lengths(st_intersects(buildingSHP, SGG_sf)) > 0L
  if (!any(hit_idx)) return(buildingSHP[0, , drop = FALSE])
  st_intersection(buildingSHP[hit_idx, , drop = FALSE], y = SGG_sf)
}

message("Config: VER=", VER,
        ", WRITE_REGION_XLSX=", WRITE_REGION_XLSX,
        ", SKIP_EXISTING_REGION_XLSX=", SKIP_EXISTING_REGION_XLSX,
        if (REBUILD_REGION_XLSX) ", MODE=REBUILD(--new)" else ", MODE=RESUME(default)",
        if (!is.na(START_REGION)) paste0(", START_REGION=", START_REGION) else "")

message("Loading GRDP layer: ", grdp_gpkg)
L3_GRDP_sf <- read_sf(grdp_gpkg)
L3_GRDP_sf$SIG_CD_GRDP_2025 <- L3_GRDP_sf$SIG_CD_GRDP
L3_GRDP_sf[L3_GRDP_sf$Sigungu == "군위군", ]$SIG_CD_GRDP <- 47720

SGG_CODE <- L3_GRDP_sf$SIG_CD_GRDP
TARGET_SGG_CODES <- unique(as.integer(SGG_CODE))

message("Loading MART parquet: ", mart_parquet)
mart_fullinfo_df <- arrow::read_parquet(mart_parquet)
mart_title_sido_v <- suppressWarnings(as.numeric(substr(as.character(mart_fullinfo_df$`시군구_코드`), 1, 2)))

harmonize_mart_sig_code <- function(sig_code, target_codes) {
  sig_num <- suppressWarnings(as.integer(sig_code))
  if (is.na(sig_num)) return(NA_integer_)
  if (sig_num %in% target_codes) return(sig_num)

  sig_chr <- sprintf("%05d", sig_num)
  combined_4 <- suppressWarnings(as.integer(paste0(substr(sig_chr, 1, 4), "0")))
  if (!is.na(combined_4) && combined_4 %in% target_codes) return(combined_4)

  combined_3 <- suppressWarnings(as.integer(paste0(substr(sig_chr, 1, 3), "00")))
  if (!is.na(combined_3) && combined_3 %in% target_codes) return(combined_3)

  sig_num
}

required_cols <- c(
  "HEIGHT_TOP", "AREA_MART_FOOTPRINT", "HEIGHT_GAPFILLED", "Height_BHE",
  "AREA_POLY", "연면적...", "NetArea_gf", "ResidentialRatio", "ResidentialRatio_over",
  "ResidentialRatio_over_fixed",
  "Resid_Title_YN", "ArcheType", "Stock_GF_Concrete_Resid_pred",
  "Stock_GF_Steel_Resid_pred", "EC_GF_Concrete_Resid_pred", "EC_GF_Steel_Resid_pred"
)
stock_metric_cols <- c(
  "TotalVol_base", "TotalVol_gf", "TotalNetArea_base", "TotalNetArea_gf",
  "ResidNetArea_base", "ResidNetArea_base_over", "ResidNetArea_gf",
  "ResidNetArea_gf_over", "ResidNetArea_gf_MARTYN",
  "MART_NetArea_Gov", "MART_NetArea_InclExtra",
  "Concrete_gf", "Steel_gf", "EC_Concrete_gf", "EC_Steel_gf",
  "Concrete_gf_mean", "Steel_gf_mean", "EC_Concrete_gf_mean", "EC_Steel_gf_mean",
  "Concrete_base", "Steel_base", "EC_Concrete_base", "EC_Steel_base",
  "Concrete_base_mean", "Steel_base_mean", "EC_Concrete_base_mean", "EC_Steel_base_mean"
)
stock_fixed_cols <- c(stock_metric_cols, "N_Building")
stock_summary_colnames <- c(
  stock_fixed_cols,
  paste0("Concrete_gf_", ARCHETYPE_long_v),
  paste0("Steel_gf_", ARCHETYPE_long_v),
  paste0("Area_base_", ARCHETYPE_long_v),
  paste0("Area_gf_", ARCHETYPE_long_v),
  "TotalFootprintArea_GIS_MART", "TotalPolygonArea"
)

calc_sgg_stock <- function(
  SGG_idx,
  buildingSHP,
  L3_GRDP_sf,
  SGG_CODE,
  mart_fullinfo_region_df,
  mart_resid_title_yn,
  mart_resid_title_inclextra_yn,
  mart_sgg_code
) {
  SGG_code_tmp <- SGG_CODE[SGG_idx]
  SGG_sf <- L3_GRDP_sf[L3_GRDP_sf$SIG_CD_GRDP == SGG_code_tmp, ] %>%
    st_transform(crs = st_crs(buildingSHP))

  MART_SGG_idx <- which(mart_sgg_code == SGG_code_tmp)
  MART_SGG_Gov <- sum(
    suppressWarnings(as.numeric(mart_fullinfo_region_df$`연면적(㎡)`[MART_SGG_idx[mart_resid_title_yn[MART_SGG_idx]]])),
    na.rm = TRUE
  )
  MART_SGG_InclExtra <- sum(
    suppressWarnings(as.numeric(mart_fullinfo_region_df$`연면적(㎡)`[MART_SGG_idx[mart_resid_title_inclextra_yn[MART_SGG_idx]]])),
    na.rm = TRUE
  )

  buildingSHP_L3 <- intersect_sgg_subset(buildingSHP, SGG_sf)
  if (nrow(buildingSHP_L3) == 0) {
    type_dummy <- numeric(length(ARCHETYPE_v) + 1)
    names(type_dummy) <- c(ARCHETYPE_v, "NonResidential")
    empty_fixed <- setNames(rep(0, length(stock_fixed_cols)), stock_fixed_cols)
    mean_cols_na <- c(
      "Concrete_gf_mean", "Steel_gf_mean", "EC_Concrete_gf_mean", "EC_Steel_gf_mean",
      "Concrete_base_mean", "Steel_base_mean", "EC_Concrete_base_mean", "EC_Steel_base_mean"
    )
    empty_fixed[intersect(mean_cols_na, names(empty_fixed))] <- NA_real_
    return(c(unname(empty_fixed), type_dummy, type_dummy, type_dummy, type_dummy, 0, 0))
  }

  L3_TotalVol_base <- sum(buildingSHP_L3$HEIGHT_TOP * buildingSHP_L3$AREA_MART_FOOTPRINT, na.rm = TRUE)

  L3_Height_best <- buildingSHP_L3$HEIGHT_GAPFILLED
  L3_Height_best[is.na(L3_Height_best)] <- buildingSHP_L3$Height_BHE[is.na(L3_Height_best)]

  L3_footprint_m1 <- lm(AREA_MART_FOOTPRINT ~ AREA_POLY, data = buildingSHP_L3)
  L3_Area_pred <- predict(L3_footprint_m1, newdata = buildingSHP_L3)

  L3_Area_best <- buildingSHP_L3$AREA_MART_FOOTPRINT
  L3_Area_best[is.na(L3_Area_best)] <- L3_Area_pred[is.na(L3_Area_best)]

  L3_TotalVol_GF <- sum(L3_Height_best * L3_Area_best, na.rm = TRUE)

  L3_TotalNetArea_MART <- as.numeric(buildingSHP_L3$`연면적...`)
  L3_TotalNetArea_base <- sum(L3_TotalNetArea_MART, na.rm = TRUE)
  L3_TotalNetArea_GF <- sum(buildingSHP_L3$NetArea_gf, na.rm = TRUE)

  L3_over <- buildingSHP_L3$ResidentialRatio_over_fixed

  L3_GIS_ResidNetArea_base_over <- sum(L3_TotalNetArea_MART * L3_over, na.rm = TRUE)
  L3_GIS_ResidNetArea_base <- sum(L3_TotalNetArea_MART * buildingSHP_L3$ResidentialRatio, na.rm = TRUE)
  L3_GIS_ResidNetArea_GF <- sum(buildingSHP_L3$NetArea_gf * buildingSHP_L3$ResidentialRatio, na.rm = TRUE)
  L3_GIS_ResidNetArea_GF_over <- sum(buildingSHP_L3$NetArea_gf * L3_over, na.rm = TRUE)
  L3_GIS_ResidNetArea_GF_MARTYN <- sum(buildingSHP_L3$NetArea_gf[buildingSHP_L3$Resid_Title_YN], na.rm = TRUE)

  L3_TotalNetArea_MART_sum <- tapply(L3_TotalNetArea_MART, buildingSHP_L3$ArcheType, FUN = sum, na.rm = TRUE)
  L3_TotalNetArea_GF_sum <- tapply(buildingSHP_L3$NetArea_gf, buildingSHP_L3$ArcheType, FUN = sum, na.rm = TRUE)

  type_dummy <- numeric(length(ARCHETYPE_v) + 1)
  names(type_dummy) <- c(ARCHETYPE_v, "NonResidential")
  L3_area_baseline_type <- L3_area_gf_type <- L3_conc_avg_type <- L3_steel_avg_type <- type_dummy

  L3_area_baseline_type[names(L3_TotalNetArea_MART_sum)] <- as.numeric(L3_TotalNetArea_MART_sum)
  L3_area_gf_type[names(L3_TotalNetArea_GF_sum)] <- as.numeric(L3_TotalNetArea_GF_sum)

  L3_conc_avg <- tapply(buildingSHP_L3$Stock_GF_Concrete_Resid_pred, buildingSHP_L3$ArcheType, FUN = sum, na.rm = TRUE)
  L3_steel_avg <- tapply(buildingSHP_L3$Stock_GF_Steel_Resid_pred, buildingSHP_L3$ArcheType, FUN = sum, na.rm = TRUE)
  L3_conc_avg_type[names(L3_conc_avg)] <- as.numeric(L3_conc_avg)
  L3_steel_avg_type[names(L3_steel_avg)] <- as.numeric(L3_steel_avg)

  L3_Resid_Concrete_GF <- sum(buildingSHP_L3$Stock_GF_Concrete_Resid_pred, na.rm = TRUE)
  L3_Resid_Steel_GF <- sum(buildingSHP_L3$Stock_GF_Steel_Resid_pred, na.rm = TRUE)
  L3_Resid_Carbon_Concrete_GF <- sum(buildingSHP_L3$EC_GF_Concrete_Resid_pred, na.rm = TRUE)
  L3_Resid_Carbon_Steel_GF <- sum(buildingSHP_L3$EC_GF_Steel_Resid_pred, na.rm = TRUE)

  L3_Resid_Concrete_GF_mean <- if ("Stock_GF_Concrete_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$Stock_GF_Concrete_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Steel_GF_mean <- if ("Stock_GF_Steel_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$Stock_GF_Steel_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Carbon_Concrete_GF_mean <- if ("EC_GF_Concrete_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$EC_GF_Concrete_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Carbon_Steel_GF_mean <- if ("EC_GF_Steel_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$EC_GF_Steel_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Concrete_base <- if ("Stock_Base_Concrete_Resid_pred" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$Stock_Base_Concrete_Resid_pred, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Steel_base <- if ("Stock_Base_Steel_Resid_pred" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$Stock_Base_Steel_Resid_pred, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Carbon_Concrete_base <- if ("EC_Base_Concrete_Resid_pred" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$EC_Base_Concrete_Resid_pred, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Carbon_Steel_base <- if ("EC_Base_Steel_Resid_pred" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$EC_Base_Steel_Resid_pred, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Concrete_base_mean <- if ("Stock_Base_Concrete_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$Stock_Base_Concrete_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Steel_base_mean <- if ("Stock_Base_Steel_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$Stock_Base_Steel_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Carbon_Concrete_base_mean <- if ("EC_Base_Concrete_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$EC_Base_Concrete_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }
  L3_Resid_Carbon_Steel_base_mean <- if ("EC_Base_Steel_Resid_mean" %in% colnames(buildingSHP_L3)) {
    sum(buildingSHP_L3$EC_Base_Steel_Resid_mean, na.rm = TRUE)
  } else {
    NA_real_
  }

  L3_n_shp <- nrow(buildingSHP_L3)
  L3_AREA_POLY <- sum(as.numeric(buildingSHP_L3$AREA_POLY), na.rm = TRUE)
  L3_AREA_MART_FOOTPRINT_SPATIAL <- sum(as.numeric(buildingSHP_L3$AREA_MART_FOOTPRINT), na.rm = TRUE)

  c(
    L3_TotalVol_base, L3_TotalVol_GF, L3_TotalNetArea_base, L3_TotalNetArea_GF,
    L3_GIS_ResidNetArea_base, L3_GIS_ResidNetArea_base_over, L3_GIS_ResidNetArea_GF,
    L3_GIS_ResidNetArea_GF_over, L3_GIS_ResidNetArea_GF_MARTYN,
    MART_SGG_Gov, MART_SGG_InclExtra,
    L3_Resid_Concrete_GF, L3_Resid_Steel_GF, L3_Resid_Carbon_Concrete_GF,
    L3_Resid_Carbon_Steel_GF,
    L3_Resid_Concrete_GF_mean, L3_Resid_Steel_GF_mean,
    L3_Resid_Carbon_Concrete_GF_mean, L3_Resid_Carbon_Steel_GF_mean,
    L3_Resid_Concrete_base, L3_Resid_Steel_base, L3_Resid_Carbon_Concrete_base, L3_Resid_Carbon_Steel_base,
    L3_Resid_Concrete_base_mean, L3_Resid_Steel_base_mean,
    L3_Resid_Carbon_Concrete_base_mean, L3_Resid_Carbon_Steel_base_mean,
    L3_n_shp,
    L3_conc_avg_type, L3_steel_avg_type, L3_area_baseline_type, L3_area_gf_type,
    L3_AREA_MART_FOOTPRINT_SPATIAL, L3_AREA_POLY
  )
}

process_region <- function(r_idx) {
  REGION_NAME <- PROVINCE_NAME[r_idx]
  province_code_tmp <- PROVINCE_CODE[r_idx]

  region_gpkg <- get_building_gpkg(REGION_NAME)
  if (!file.exists(region_gpkg)) {
    stop("Missing regional gpkg: ", region_gpkg)
  }

  buildingSHP <- read_sf(region_gpkg)
  buildingSHP <- buildingSHP[!st_is_empty(buildingSHP), ]

  miss_cols <- setdiff(required_cols, colnames(buildingSHP))
  if (length(miss_cols) > 0) {
    stop("Missing required columns in ", region_gpkg, ": ", paste(miss_cols, collapse = ", "))
  }

  mart_fullinfo_region_df <- mart_fullinfo_df[mart_title_sido_v %in% province_code_tmp, ]
  mart_resid_title_yn <- as.numeric(mart_fullinfo_region_df$주_용도_코드) %in% Res_Standard
  mart_sf_title_inclextra_yn <- str_starts(mart_fullinfo_region_df$주_용도_코드, pattern = "01")
  mart_mf_title_inclextra_yn <- str_starts(mart_fullinfo_region_df$주_용도_코드, pattern = "02")
  mart_resid_title_inclextra_yn <- mart_sf_title_inclextra_yn | mart_mf_title_inclextra_yn
  mart_sgg_code <- vapply(
    mart_fullinfo_region_df$시군구_코드,
    harmonize_mart_sig_code,
    integer(1),
    target_codes = TARGET_SGG_CODES
  )

  SGG_reg_idxs <- which(str_starts(SGG_CODE, as.character(province_code_tmp)))
  Stock_L3_l <- lapply(
    SGG_reg_idxs,
    FUN = calc_sgg_stock,
    buildingSHP = buildingSHP,
    L3_GRDP_sf = L3_GRDP_sf,
    SGG_CODE = SGG_CODE,
    mart_fullinfo_region_df = mart_fullinfo_region_df,
    mart_resid_title_yn = mart_resid_title_yn,
    mart_resid_title_inclextra_yn = mart_resid_title_inclextra_yn,
    mart_sgg_code = mart_sgg_code
  )

  Stock_L3_df <- as.data.frame(do.call(rbind, Stock_L3_l))
  colnames(Stock_L3_df) <- stock_summary_colnames

  Stock_L3_sf <- cbind(L3_GRDP_sf[SGG_reg_idxs, ], Stock_L3_df)
  Stock_L3_df_no_geom <- st_drop_geometry(Stock_L3_sf)

  if (WRITE_REGION_XLSX) {
    region_xlsx <- file.path(path_out, paste0("StockSocialData_", REGION_NAME, "_", VER, ".xlsx"))
    atomic_write_xlsx(Stock_L3_df_no_geom, region_xlsx)
  }

  Stock_L3_df_no_geom
}

region_idx <- seq_along(PROVINCE_NAME)
if (!is.na(START_REGION)) {
  start_idx <- match(START_REGION, PROVINCE_NAME)
  if (is.na(start_idx)) {
    stop("Unknown --start-region value: ", START_REGION)
  }
  region_idx <- region_idx[region_idx >= start_idx]
}

pb <- txtProgressBar(min = 0, max = length(region_idx), style = 3)
for (i in seq_along(region_idx)) {
  r_idx <- region_idx[i]
  region_name <- PROVINCE_NAME[r_idx]
  region_xlsx <- file.path(path_out, paste0("StockSocialData_", region_name, "_", VER, ".xlsx"))

  if (SKIP_EXISTING_REGION_XLSX && file.exists(region_xlsx)) {
    message("[skip] existing region xlsx: ", basename(region_xlsx))
  } else {
    process_region(r_idx)
  }
  setTxtProgressBar(pb, i)
}
close(pb)

region_xlsx_all <- file.path(path_out, paste0("StockSocialData_", PROVINCE_NAME, "_", VER, ".xlsx"))
missing_region_xlsx <- region_xlsx_all[!file.exists(region_xlsx_all)]
if (length(missing_region_xlsx) > 0) {
  stop("Missing region xlsx file(s): ", paste(basename(missing_region_xlsx), collapse = ", "))
}

region_tables <- lapply(region_xlsx_all, readxl::read_xlsx)
Stock_L3_all_df <- bind_rows(region_tables)
L3_GRDP_sf2 <- left_join(L3_GRDP_sf, Stock_L3_all_df[, -c(2:10)], by = "SIG_CD_GRDP")
L3_GRDP_sf2$Area_Km2 <- st_area(L3_GRDP_sf) / 1e6

korea_xlsx <- file.path(path_out, paste0("StockSocialData_Korea", VER, ".xlsx"))
message("Writing: ", korea_xlsx)
atomic_write_xlsx(st_drop_geometry(L3_GRDP_sf2), korea_xlsx)
message("Done")
