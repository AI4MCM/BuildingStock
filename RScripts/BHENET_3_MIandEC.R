#!/usr/bin/env Rscript
# -*- coding: utf-8 -*-
#
# StockSocialData pipeline (MI-safe conversion)
# - conversion_kg_tb is ALWAYS interpreted as unit_per_kg (unit/kg)
# - prefers conversion_from_TableS4*_MI_safe.xlsx if present
#
# NOTE:
# - This file is a drop-in replacement for your current script.
# - All paths below follow your original code; edit only if your folder layout differs.

# ---------------------------
# Required CLI options (checked before package loading)
# ---------------------------

CLI_ARGS <- commandArgs(trailingOnly = TRUE)

HAS_LINEAR <- "--linear" %in% CLI_ARGS
HAS_RF <- "--rf" %in% CLI_ARGS
HAS_LOG_LINEAR <- "--log" %in% CLI_ARGS
HAS_NEW <- "--new" %in% CLI_ARGS
HAS_RESUME <- "--resume" %in% CLI_ARGS
HAS_VS_BASE <- "--vs-base" %in% CLI_ARGS
START_REGION_ARG <- grep("^--start-region=", CLI_ARGS, value = TRUE)
START_REGION <- if (length(START_REGION_ARG) > 0) sub("^--start-region=", "", START_REGION_ARG[1]) else NA_character_
ONLY_REGION_ARG <- grep("^--only-region=", CLI_ARGS, value = TRUE)
ONLY_REGION <- if (length(ONLY_REGION_ARG) > 0) sub("^--only-region=", "", ONLY_REGION_ARG[1]) else NA_character_

if ((HAS_LINEAR && HAS_RF) || (!HAS_LINEAR && !HAS_RF) ||
    (HAS_NEW && HAS_RESUME) || (!HAS_NEW && !HAS_RESUME)) {
  stop(
    paste(
      "You must explicitly choose both model and cache mode.",
      "Usage:",
      "  Rscript BuildingMI/RScripts/BHENET_3_MIandEC.R --linear --new",
      "  Rscript BuildingMI/RScripts/BHENET_3_MIandEC.R --linear --resume",
      "  Rscript BuildingMI/RScripts/BHENET_3_MIandEC.R --linear --log --new",
      "  Rscript BuildingMI/RScripts/BHENET_3_MIandEC.R --linear --log --resume",
      "  Rscript BuildingMI/RScripts/BHENET_3_MIandEC.R --rf --new",
      "  Rscript BuildingMI/RScripts/BHENET_3_MIandEC.R --rf --resume",
      "Optional compare mode:",
      "  --vs-base                   # also write baseline(final registry-area) MS/EC outputs",
      "Optional region filters:",
      "  --only-region=<ProvinceName>   # run a single province only",
      "  --start-region=<ProvinceName>  # run from this province to the end of loop order",
      sep = "\n"
    )
  )
}

if (!is.na(ONLY_REGION) && !is.na(START_REGION)) {
  stop("Use only one of --only-region or --start-region.")
}

USE_LINEAR_MI_MODEL <- HAS_LINEAR
REBUILD_MI_FROM_SCRATCH <- HAS_NEW
COMPARE_MS_EC_VS_BASE <- HAS_VS_BASE

suppressPackageStartupMessages({
  library(tidyr)
  library(dplyr)
  library(ggplot2)
  library(sf)
  library(terra)
  library(doSNOW)
  library(foreach)
  library(parallel)
  library(data.table)
  library(stringr)
  library(stringi)
  library(abind)
  library(gridExtra)
  library(patchwork)
  library(corrplot)
  library(gplots)
  library(arrow)
  library(plotly)
  library(ggpubr)
  library(ggrepel)
  library(mice)
  library(ranger)
  library(ineq)
  library(readxl)
  library(openxlsx)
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
BUILDINGMI_BUNDLE_DIR <- BUNDLE_PATH("Users", "parkseongjun", "BDMI", "BuildingMI")
BDMI_RDATA_BUNDLE_DIR <- BUNDLE_PATH("Users", "parkseongjun", "BDMI", "R", "data")
DROPBOX_BUNDLE_DIR <- BUNDLE_PATH("Users", "parkseongjun", "Dropbox")

pick_existing_col <- function(df, candidates) {
  hit <- candidates[candidates %in% colnames(df)]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

escape_regex <- function(x) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
}

drop_existing_variants <- function(df, base_names) {
  base_names <- unique(base_names[!is.na(base_names) & nzchar(base_names)])
  if (length(base_names) == 0) return(df)
  pat <- paste0("^(", paste(vapply(base_names, escape_regex, character(1)), collapse = "|"), ")(\\.[0-9]+)?$")
  drop_mask <- grepl(pat, names(df))
  if (!any(drop_mask)) return(df)
  df[, !drop_mask]
}

get_numeric_col <- function(df, candidates, default = NA_real_, warn_label = NULL) {
  col_nm <- pick_existing_col(df, candidates)
  if (is.na(col_nm)) {
    lbl <- if (is.null(warn_label)) paste(candidates, collapse = ", ") else warn_label
    warning("Missing expected column(s): ", lbl)
    return(rep(default, nrow(df)))
  }
  suppressWarnings(as.numeric(df[[col_nm]]))
}

# ---------------------------
# MI-safe conversion helpers
# ---------------------------

parse_kg_per_unit <- function(x) {
  s <- trimws(as.character(x))
  if (!nzchar(s) || is.na(s)) return(NA_real_)
  s <- gsub("\\*", "", s)
  s <- gsub(",", "", s)
  s <- gsub("[^0-9\\.\\-~]", "", s)
  if (!nzchar(s)) return(NA_real_)
  if (grepl("~", s, fixed = TRUE)) {
    ab <- strsplit(s, "~", fixed = TRUE)[[1]]
    nums <- suppressWarnings(as.numeric(ab))
    nums <- nums[is.finite(nums)]
    if (length(nums) >= 2) return(mean(nums[1:2]))
  }
  if (grepl("-", s, fixed = TRUE)) {
    ab <- strsplit(s, "-", fixed = TRUE)[[1]]
    nums <- suppressWarnings(as.numeric(ab))
    nums <- nums[is.finite(nums)]
    if (length(nums) >= 2) return(mean(nums[1:2]))
  }
  suppressWarnings(as.numeric(s))
}

find_latest_file <- function(root_dir, pattern, exclude_pattern = NULL) {
  if (is.na(root_dir) || !dir.exists(root_dir)) return(NA_character_)
  files <- list.files(root_dir, pattern = pattern, recursive = TRUE, full.names = TRUE)
  if (!is.null(exclude_pattern) && nzchar(exclude_pattern)) {
    files <- files[!grepl(exclude_pattern, basename(files))]
  }
  if (length(files) == 0) return(NA_character_)
  files[which.max(file.info(files)$mtime)]
}

load_conversion_safe <- function(conversion_xlsx_path = NA_character_,
                                 supp_xlsx_path = NA_character_,
                                 verbose = TRUE) {

  read_conv_xlsx <- function(xlsx_path) {
    sheets <- readxl::excel_sheets(xlsx_path)
    sh <- if ("conversion" %in% sheets) "conversion" else sheets[1]
    df <- readxl::read_xlsx(xlsx_path, sheet = sh)
    as.data.frame(df)
  }

  if (!is.na(conversion_xlsx_path) && nzchar(conversion_xlsx_path) && file.exists(conversion_xlsx_path)) {
    if (verbose) message("MI-safe conversion: reading ", conversion_xlsx_path)
    raw <- read_conv_xlsx(conversion_xlsx_path)
  } else {
    if (is.na(supp_xlsx_path) || !file.exists(supp_xlsx_path)) {
      stop("No conversion file found. Provide conversion_from_TableS4*.xlsx or a valid Supplementary xlsx with Table S.4.")
    }
    if (verbose) message("MI-safe conversion: conversion_from_TableS4*.xlsx not found. Fallback to Supplementary Table S.4: ", supp_xlsx_path)

    tbl_s4 <- readxl::read_xlsx(supp_xlsx_path, sheet = "Table S.4", skip = 1)
    if (ncol(tbl_s4) < 4) {
      stop("Table S.4 format unexpected: need at least 4 columns (Group, Material, Unit, kg_per_unit).")
    }
    raw <- data.frame(
      Material = trimws(as.character(tbl_s4[[2]])),
      Unit = trimws(as.character(tbl_s4[[3]])),
      kg_per_unit = vapply(tbl_s4[[4]], parse_kg_per_unit, numeric(1)),
      stringsAsFactors = FALSE
    )
    raw$unit_per_kg <- ifelse(
      is.finite(raw$kg_per_unit) & raw$kg_per_unit > 0,
      1 / raw$kg_per_unit,
      NA_real_
    )
  }

  # Standardize column names
  nm0 <- names(raw)
  nm <- trimws(as.character(nm0))
  nm <- tolower(nm)
  nm <- gsub("[^a-z0-9]+", "_", nm)
  nm <- gsub("^_+|_+$", "", nm)
  if (isTRUE(verbose)) {
    message("Conversion columns detected: ", paste(nm0, collapse = ", "))
  }

  # Identify core columns
  col_material <- which(nm %in% c("material", "materials"))[1]
  if (is.na(col_material)) col_material <- grep("material", nm)[1]
  if (is.na(col_material)) {
    # Fallback: many conversion tables are in fixed order, with material in column 2.
    if (ncol(raw) >= 2) {
      col_material <- 2L
      warning("Material column name not found. Falling back to 2nd column: '", nm0[col_material], "'.")
    } else {
      stop("Conversion table is missing a Material column.")
    }
  }

  col_unit <- which(nm == "unit")[1]
  if (is.na(col_unit)) col_unit <- grep("^unit$", nm)[1]  # allow minor variants

  col_unit_per_kg <- grep("unit_per_kg|unitperkg|unit.*per.*kg", nm)[1]
  col_kg_per_unit <- grep("kg_per_unit|kgperunit|kg.*per.*unit", nm)[1]

  out <- data.frame(
    Material = trimws(as.character(raw[[col_material]])),
    Unit = if (!is.na(col_unit)) trimws(as.character(raw[[col_unit]])) else NA_character_,
    stringsAsFactors = FALSE
  )

  out$unit_per_kg <- if (!is.na(col_unit_per_kg)) suppressWarnings(as.numeric(raw[[col_unit_per_kg]])) else NA_real_
  out$kg_per_unit <- if (!is.na(col_kg_per_unit)) suppressWarnings(as.numeric(raw[[col_kg_per_unit]])) else NA_real_

  # If one side missing, derive from the other
  if (all(is.na(out$unit_per_kg)) && any(is.finite(out$kg_per_unit))) {
    out$unit_per_kg <- ifelse(is.finite(out$kg_per_unit) & out$kg_per_unit > 0, 1 / out$kg_per_unit, NA_real_)
  }
  if (all(is.na(out$kg_per_unit)) && any(is.finite(out$unit_per_kg))) {
    out$kg_per_unit <- ifelse(is.finite(out$unit_per_kg) & out$unit_per_kg > 0, 1 / out$unit_per_kg, NA_real_)
  }

  # Last-resort: legacy 4th column (heuristic)
  if (all(is.na(out$unit_per_kg)) && ncol(raw) >= 4) {
    v4 <- suppressWarnings(as.numeric(raw[[4]]))
    # If looks like kg/unit (e.g., 2400), invert; else treat as unit/kg
    out$unit_per_kg <- ifelse(is.finite(v4) & v4 > 1, 1 / v4, v4)
    out$kg_per_unit <- ifelse(is.finite(out$unit_per_kg) & out$unit_per_kg > 0, 1 / out$unit_per_kg, NA_real_)
  }

  # Clean rows
  out <- out[!is.na(out$Material) & nzchar(out$Material), ]
  out$Unit[is.na(out$Unit) | !nzchar(out$Unit)] <- "kg"

  # For kg-unit rows, enforce 1 if missing/broken
  idx_kg <- tolower(out$Unit) %in% c("kg", "kg/m2", "kg/m²")
  out$unit_per_kg[idx_kg & (!is.finite(out$unit_per_kg) | out$unit_per_kg <= 0)] <- 1
  out$kg_per_unit[idx_kg & (!is.finite(out$kg_per_unit) | out$kg_per_unit <= 0)] <- 1

  # Deduplicate by make.names(Material): keep the first with valid unit_per_kg if possible
  key <- make.names(out$Material)
  ord <- order(is.na(out$unit_per_kg) | !is.finite(out$unit_per_kg) | out$unit_per_kg <= 0)
  out <- out[ord, ]
  key <- key[ord]
  out <- out[!duplicated(key), ]

  # Build named vector: unit_per_kg (unit/kg)
  conversion_kg_tb <- as.numeric(out$unit_per_kg)
  names(conversion_kg_tb) <- make.names(out$Material)

  list(conversion_kg = out, conversion_kg_tb = conversion_kg_tb)
}

apply_MI_unit_conversion <- function(MI_pred_df_l, conversion_kg_tb, strict = TRUE) {
  mi_names <- names(MI_pred_df_l)
  if (is.null(mi_names) || any(!nzchar(mi_names))) {
    stop("MI_pred_df_l must be a named list like 'MI_<MaterialName>'.")
  }

  mi_materials <- sub("^MI_", "", mi_names)
  mi_keys <- make.names(mi_materials)

  conv <- conversion_kg_tb[mi_keys]

  bad <- which(!is.finite(conv) | is.na(conv) | conv <= 0)
  if (length(bad) > 0) {
    msg <- paste0(
      "Missing/invalid conversion factors for:\n- ",
      paste(unique(mi_materials[bad]), collapse = "\n- "),
      "\n\nFix: ensure your conversion file has unit_per_kg (unit/kg) for ALL MI model targets."
    )
    if (strict) stop(msg) else warning(msg)
  }

  for (j in seq_along(MI_pred_df_l)) {
    cj <- conv[j]
    if (!is.finite(cj) || is.na(cj) || cj <= 0) next
    MI_pred_df_l[[j]] <- MI_pred_df_l[[j]] / cj
  }
  MI_pred_df_l
}

apply_MI_unit_conversion_mean <- function(MI_pred_mean_l, conversion_kg_tb, strict = TRUE) {
  mi_names <- names(MI_pred_mean_l)
  if (is.null(mi_names) || any(!nzchar(mi_names))) {
    stop("MI_pred_mean_l must be a named list like 'MI_<MaterialName>'.")
  }

  mi_materials <- sub("^MI_", "", mi_names)
  mi_keys <- make.names(mi_materials)
  conv <- conversion_kg_tb[mi_keys]

  bad <- which(!is.finite(conv) | is.na(conv) | conv <= 0)
  if (length(bad) > 0) {
    msg <- paste0(
      "Missing/invalid conversion factors for mean predictions:\n- ",
      paste(unique(mi_materials[bad]), collapse = "\n- ")
    )
    if (strict) stop(msg) else warning(msg)
  }

  for (j in seq_along(MI_pred_mean_l)) {
    cj <- conv[j]
    if (!is.finite(cj) || is.na(cj) || cj <= 0) next
    MI_pred_mean_l[[j]] <- MI_pred_mean_l[[j]] / cj
  }
  MI_pred_mean_l
}

normalize_epd_type_to_material <- function(x) {
  s <- trimws(as.character(x))
  s[s == "Cement"] <- "Cement (general)"
  s[s == "Cement.general"] <- "Cement (general)"
  s[s == "18MPa"] <- "Concrete Strength, 18MPa"
  s[s == "21MPa"] <- "Concrete Strength, 21MPa"
  s[s == "24MPa"] <- "Concrete Strength, 24MPa"
  s[s == "27MPa"] <- "Concrete Strength, 27MPa"
  s[s == "30MPa"] <- "Concrete Strength, 30MPa"
  s[s == "40MPa"] <- "Concrete Strength, 40MPa"
  s
}

build_gwp_boot_summary_from_epd_raw <- function(epd_raw_xlsx_path,
                                                n_boot = 1000L,
                                                seed = 2026L,
                                                verbose = TRUE) {
  if (!file.exists(epd_raw_xlsx_path)) {
    stop("EPD raw xlsx not found: ", epd_raw_xlsx_path)
  }
  if (isTRUE(verbose)) {
    message("Building GWP bootstrap summary from raw EPD: ", epd_raw_xlsx_path)
  }
  epd_all <- readxl::read_xlsx(epd_raw_xlsx_path, sheet = "All")
  required_cols <- c("Group", "Type", "GWP", "Unit")
  if (!all(required_cols %in% colnames(epd_all))) {
    stop(
      "Raw EPD sheet 'All' is missing required columns: ",
      paste(setdiff(required_cols, colnames(epd_all)), collapse = ", ")
    )
  }

  epd_all$GWP <- suppressWarnings(as.numeric(epd_all$GWP))
  epd_all <- epd_all[is.finite(epd_all$GWP), required_cols]
  if (nrow(epd_all) == 0) {
    stop("Raw EPD sheet has no valid numeric GWP rows.")
  }

  epd_all$Material <- normalize_epd_type_to_material(epd_all$Type)
  mats <- unique(epd_all$Material)

  set.seed(seed)
  out_l <- lapply(mats, function(mat) {
    x <- epd_all$GWP[epd_all$Material == mat]
    x <- x[is.finite(x)]
    n <- length(x)
    if (n == 0) return(NULL)

    if (n_boot > 1L && n > 1L) {
      boot_means <- replicate(n_boot, mean(sample(x, size = n, replace = TRUE)))
    } else {
      boot_means <- rep(mean(x), max(1L, n_boot))
    }

    data.frame(
      "Original.Mean" = mean(x),
      "Bootstrap.Mean" = mean(boot_means),
      "Bootstrap.SE.for.the.Mean" = stats::sd(boot_means),
      "Bootstrap.CI.Lower" = as.numeric(stats::quantile(boot_means, probs = 0.025, na.rm = TRUE)),
      "Bootstrap.CI.Upper" = as.numeric(stats::quantile(boot_means, probs = 0.975, na.rm = TRUE)),
      "Sample.No" = n,
      "Type" = as.character(epd_all$Type[epd_all$Material == mat][1]),
      "Unit" = as.character(epd_all$Unit[epd_all$Material == mat][1]),
      row.names = mat,
      check.names = FALSE
    )
  })
  out <- do.call(rbind, out_l)
  out
}

apply_model_output_clip <- function(pred_mat, model) {
  clip <- attr(model, "target_clip")
  if (is.null(clip) || length(clip) < 2) return(pred_mat)
  lo <- suppressWarnings(as.numeric(clip[1]))
  hi <- suppressWarnings(as.numeric(clip[2]))
  if (is.finite(lo)) pred_mat <- pmax(pred_mat, lo)
  if (is.finite(hi)) pred_mat <- pmin(pred_mat, hi)
  pred_mat
}

judge_range_status <- function(x, lo, hi) {
  if (!is.finite(x) || is.na(x)) return("ABNORMAL")
  if (x < lo || x > hi) return("ABNORMAL")
  "NORMAL"
}

get_smearing_bounds <- function(model) {
  sm_bounds <- attr(model, "smearing_bound")
  sm_lo <- suppressWarnings(as.numeric(sm_bounds[1]))
  sm_hi <- suppressWarnings(as.numeric(sm_bounds[2]))
  if (!is.finite(sm_lo) || is.na(sm_lo) || sm_lo <= 0) sm_lo <- LINEAR_SMEARING_MIN
  if (!is.finite(sm_hi) || is.na(sm_hi) || sm_hi <= 0) sm_hi <- LINEAR_SMEARING_MAX
  if (sm_lo > sm_hi) {
    tmp <- sm_lo
    sm_lo <- sm_hi
    sm_hi <- tmp
  }
  c(low = sm_lo, high = sm_hi)
}

first_numeric_or_na <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (!length(v)) return(NA_real_)
  v[1]
}

predict_linear_mean <- function(model, newdata) {
  if (inherits(model, "lm") && identical(attr(model, "target_scale"), "log")) {
    mu <- suppressWarnings(as.numeric(predict(model, newdata = newdata)))
    eps <- first_numeric_or_na(attr(model, "log_eps"))
    if (!is.finite(eps) || is.na(eps) || eps <= 0) eps <- 1e-6
    sm_bounds <- get_smearing_bounds(model)

    sm <- first_numeric_or_na(attr(model, "smearing_robust"))
    if (!is.finite(sm) || is.na(sm) || sm <= 0) {
      rr <- residuals(model)
      rr <- rr[is.finite(rr)]
      if (length(rr) >= 5) {
        exp_rr <- exp(rr)
        p_clip <- attr(model, "smearing_clip_prob")
        p_low <- first_numeric_or_na(p_clip[1])
        p_high <- first_numeric_or_na(p_clip[2])
        if (!is.finite(p_low) || is.na(p_low) || p_low < 0 || p_low >= 1) p_low <- 0.01
        if (!is.finite(p_high) || is.na(p_high) || p_high <= 0 || p_high > 1 || p_high <= p_low) p_high <- 0.99
        q_clip <- suppressWarnings(as.numeric(stats::quantile(exp_rr, probs = c(p_low, p_high), na.rm = TRUE)))
        if (all(is.finite(q_clip))) {
          sm <- mean(pmin(pmax(exp_rr, q_clip[1]), q_clip[2]), na.rm = TRUE)
        }
      }
      if (!is.finite(sm) || is.na(sm) || sm <= 0) {
        sm <- first_numeric_or_na(attr(model, "smearing"))
      }
    }
    if (!is.finite(sm) || is.na(sm) || sm <= 0) sm <- 1
    sm <- pmin(pmax(sm, sm_bounds["low"]), sm_bounds["high"])

    out <- exp(mu) * sm - eps
    clip <- attr(model, "target_clip")
    if (!is.null(clip) && length(clip) >= 2) {
      lo <- suppressWarnings(as.numeric(clip[1]))
      hi <- suppressWarnings(as.numeric(clip[2]))
      if (is.finite(lo)) out <- pmax(out, lo)
      if (is.finite(hi)) out <- pmin(out, hi)
    }
    out[!is.finite(out) | out < 0] <- 0
    return(out)
  }

  fit <- suppressWarnings(as.numeric(predict(model, newdata = newdata)))
  clip <- attr(model, "target_clip")
  if (!is.null(clip) && length(clip) >= 2) {
    lo <- suppressWarnings(as.numeric(clip[1]))
    hi <- suppressWarnings(as.numeric(clip[2]))
    if (is.finite(lo)) fit <- pmax(fit, lo)
    if (is.finite(hi)) fit <- pmin(fit, hi)
  }
  fit[!is.finite(fit) | fit < 0] <- 0
  fit
}

predict_linear_ci <- function(model, newdata) {
  # log-linear lm: use residual quantiles on log scale
  if (inherits(model, "lm") && identical(attr(model, "target_scale"), "log")) {
    mu <- suppressWarnings(as.numeric(predict(model, newdata = newdata)))
    rq <- attr(model, "resid_q")
    if (is.null(rq) || length(rq) < 3) {
      rr <- residuals(model)
      rr <- rr[is.finite(rr)]
      if (length(rr) > 10) {
        rq <- as.numeric(stats::quantile(rr, probs = c(0.025, 0.5, 0.975), na.rm = TRUE))
      } else {
        rq <- c(-1.96, 0, 1.96) * stats::sd(rr, na.rm = TRUE)
        rq[!is.finite(rq)] <- 0
      }
      names(rq) <- c("lwr025", "pred", "upr975")
    }
    eps <- first_numeric_or_na(attr(model, "log_eps"))
    if (!is.finite(eps) || is.na(eps) || eps <= 0) eps <- 1e-6

    out <- cbind(
      lwr025 = exp(mu + rq["lwr025"]) - eps,
      pred = exp(mu + rq["pred"]) - eps,
      upr975 = exp(mu + rq["upr975"]) - eps
    )
    out <- apply_model_output_clip(out, model)
    out[!is.finite(out) | out < 0] <- 0
    return(out)
  }

  # raw-scale linear lm: use confidence interval
  pred_ci <- tryCatch(
    predict(model, newdata = newdata, interval = "confidence", level = 0.95),
    error = function(e) NULL
  )

  if (!is.null(pred_ci)) {
    pred_mat <- as.matrix(pred_ci)
    cn <- tolower(colnames(pred_mat))
    fit_idx <- if ("fit" %in% cn) which(cn == "fit")[1] else 1L
    lwr_idx <- if ("lwr" %in% cn) which(cn == "lwr")[1] else fit_idx
    upr_idx <- if ("upr" %in% cn) which(cn == "upr")[1] else fit_idx
    fit <- as.numeric(pred_mat[, fit_idx])
    lwr <- as.numeric(pred_mat[, lwr_idx])
    upr <- as.numeric(pred_mat[, upr_idx])
  } else {
    fit <- suppressWarnings(as.numeric(predict(model, newdata = newdata)))
    lwr <- fit
    upr <- fit
  }

  out <- cbind(lwr025 = lwr, pred = fit, upr975 = upr)
  out <- apply_model_output_clip(out, model)
  out[!is.finite(out) | out < 0] <- 0
  out
}

predict_mean_chunked <- function(model, newdata, num.threads = 1L, chunk_size = 100000L) {
  n <- nrow(newdata)
  chunk_size <- as.integer(chunk_size)
  use_chunk <- is.finite(chunk_size) && !is.na(chunk_size) && chunk_size > 0L && n > chunk_size

  if (inherits(model, "ranger")) {
    if (!use_chunk) {
      out <- predict(model, data = newdata, num.threads = num.threads)$predictions
      out <- suppressWarnings(as.numeric(out))
      out[!is.finite(out) | out < 0] <- 0
      return(out)
    }
    out <- numeric(n)
    starts <- seq.int(1L, n, by = chunk_size)
    for (k in seq_along(starts)) {
      i1 <- starts[k]
      i2 <- min(n, i1 + chunk_size - 1L)
      out[i1:i2] <- suppressWarnings(as.numeric(
        predict(model, data = newdata[i1:i2, , drop = FALSE], num.threads = num.threads)$predictions
      ))
    }
    out[!is.finite(out) | out < 0] <- 0
    return(out)
  }

  if (!use_chunk) return(predict_linear_mean(model, newdata = newdata))

  out <- numeric(n)
  starts <- seq.int(1L, n, by = chunk_size)
  for (k in seq_along(starts)) {
    i1 <- starts[k]
    i2 <- min(n, i1 + chunk_size - 1L)
    out[i1:i2] <- predict_linear_mean(model, newdata = newdata[i1:i2, , drop = FALSE])
  }
  out[!is.finite(out) | out < 0] <- 0
  out
}

predict_quantiles_chunked <- function(model, newdata, quantiles, num.threads = 1L, chunk_size = 100000L) {
  n <- nrow(newdata)
  chunk_size <- as.integer(chunk_size)
  use_chunk <- is.finite(chunk_size) && !is.na(chunk_size) && chunk_size > 0L && n > chunk_size

  if (inherits(model, "ranger")) {
    if (!use_chunk) {
      return(predict(
        model,
        data = newdata,
        type = "quantiles",
        quantiles = quantiles,
        num.threads = num.threads
      )$predictions)
    }
    out <- matrix(NA_real_, nrow = n, ncol = length(quantiles))
    starts <- seq.int(1L, n, by = chunk_size)
    for (k in seq_along(starts)) {
      i1 <- starts[k]
      i2 <- min(n, i1 + chunk_size - 1L)
      out[i1:i2, ] <- predict(
        model,
        data = newdata[i1:i2, , drop = FALSE],
        type = "quantiles",
        quantiles = quantiles,
        num.threads = num.threads
      )$predictions
    }
    return(out)
  }

  # Linear/other models: use prediction interval when available.
  if (!use_chunk) {
    return(predict_linear_ci(model, newdata = newdata))
  }

  out <- matrix(NA_real_, nrow = n, ncol = 3)
  starts <- seq.int(1L, n, by = chunk_size)
  for (k in seq_along(starts)) {
    i1 <- starts[k]
    i2 <- min(n, i1 + chunk_size - 1L)
    out[i1:i2, ] <- predict_linear_ci(model, newdata = newdata[i1:i2, , drop = FALSE])
  }
  out
}

clip_mi_features_to_training_range <- function(dt, ranges_df) {
  if (is.null(ranges_df) || !nrow(ranges_df)) {
    return(list(dt = dt, stats = NULL))
  }
  req <- c("Method", "Area_min", "Area_max", "Floor_min", "Floor_max", "Year_min", "Year_max")
  if (!all(req %in% colnames(ranges_df))) {
    warning("Training range table is missing expected columns. Skipping linear OOD clipping.")
    return(list(dt = dt, stats = NULL))
  }

  dt2 <- data.table::copy(dt)
  work <- data.frame(
    idx = seq_len(nrow(dt2)),
    Method = as.character(dt2$Method),
    AreaPerHouse = suppressWarnings(as.numeric(dt2$AreaPerHouse)),
    Ground.Floor = suppressWarnings(as.numeric(dt2$Ground.Floor)),
    Construction.Year = suppressWarnings(as.numeric(dt2$Construction.Year)),
    stringsAsFactors = FALSE
  )
  rng <- as.data.frame(ranges_df[, req], stringsAsFactors = FALSE)
  work <- merge(work, rng, by = "Method", all.x = TRUE, sort = FALSE)
  work <- work[order(work$idx), ]

  clip_vec <- function(x, xmin, xmax) {
    y <- x
    low <- is.finite(y) & is.finite(xmin) & (y < xmin)
    high <- is.finite(y) & is.finite(xmax) & (y > xmax)
    y[low] <- xmin[low]
    y[high] <- xmax[high]
    list(y = y, n_low = sum(low, na.rm = TRUE), n_high = sum(high, na.rm = TRUE))
  }

  area_clip <- clip_vec(work$AreaPerHouse, work$Area_min, work$Area_max)
  floor_clip <- clip_vec(work$Ground.Floor, work$Floor_min, work$Floor_max)
  year_clip <- clip_vec(work$Construction.Year, work$Year_min, work$Year_max)

  dt2$AreaPerHouse <- area_clip$y
  dt2$Ground.Floor <- floor_clip$y
  dt2$Construction.Year <- year_clip$y

  n_rows <- max(1L, nrow(dt2))
  stats <- data.frame(
    feature = c("AreaPerHouse", "Ground.Floor", "Construction.Year"),
    n_low = c(area_clip$n_low, floor_clip$n_low, year_clip$n_low),
    n_high = c(area_clip$n_high, floor_clip$n_high, year_clip$n_high),
    p_clipped = c((area_clip$n_low + area_clip$n_high) / n_rows,
                  (floor_clip$n_low + floor_clip$n_high) / n_rows,
                  (year_clip$n_low + year_clip$n_high) / n_rows),
    stringsAsFactors = FALSE
  )
  list(dt = dt2, stats = stats)
}

build_linear_concrete_total_cap_by_method <- function(MI_model, prob = 0.99) {
  concrete_names <- c(
    "Concrete Strength, 18MPa",
    "Concrete Strength, 21MPa",
    "Concrete Strength, 24MPa",
    "Concrete Strength, 27MPa",
    "Concrete Strength, 30MPa"
  )
  concrete_names <- intersect(concrete_names, names(MI_model))
  if (length(concrete_names) == 0) return(numeric(0))

  cap_parts <- lapply(concrete_names, function(nm) {
    mdl <- MI_model[[nm]]
    if (!inherits(mdl, "lm") || is.null(mdl$model) || !("Method" %in% names(mdl$model))) {
      return(NULL)
    }
    y_nm <- names(mdl$model)[1]
    y <- suppressWarnings(as.numeric(mdl$model[[y_nm]]))
    mth <- as.character(mdl$model$Method)
    base::tapply(y, mth, function(v) {
      vv <- v[is.finite(v)]
      if (!length(vv)) return(NA_real_)
      as.numeric(stats::quantile(vv, probs = prob, na.rm = TRUE))
    })
  })
  cap_parts <- cap_parts[!vapply(cap_parts, is.null, logical(1))]
  if (!length(cap_parts)) return(numeric(0))

  methods <- unique(unlist(lapply(cap_parts, names), use.names = FALSE))
  cap_total <- setNames(rep(0, length(methods)), methods)
  for (part in cap_parts) {
    v <- as.numeric(part)
    names(v) <- names(part)
    v[!is.finite(v)] <- 0
    cap_total[names(v)] <- cap_total[names(v)] + v
  }
  cap_total
}

cap_linear_concrete_total <- function(MI_pred_df_l, MI_input_tmp, cap_by_method) {
  concrete_names <- c(
    "Concrete Strength, 18MPa",
    "Concrete Strength, 21MPa",
    "Concrete Strength, 24MPa",
    "Concrete Strength, 27MPa",
    "Concrete Strength, 30MPa"
  )
  conc_keys <- paste0("MI_", concrete_names)
  conc_keys <- conc_keys[conc_keys %in% names(MI_pred_df_l)]
  if (!length(conc_keys) || !length(cap_by_method)) {
    return(list(pred = MI_pred_df_l, stats = NULL))
  }

  mth <- as.character(MI_input_tmp$Method)
  cap <- as.numeric(cap_by_method[mth])
  cap[!is.finite(cap) | cap <= 0] <- NA_real_

  q_names <- c("lwr025", "pred", "upr975")
  n_over <- integer(length(q_names))
  names(n_over) <- q_names
  for (q in q_names) {
    conc_sum <- Reduce(`+`, lapply(conc_keys, function(nm) as.numeric(MI_pred_df_l[[nm]][[q]])))
    over <- which(is.finite(cap) & is.finite(conc_sum) & conc_sum > cap & conc_sum > 0)
    n_over[q] <- length(over)
    if (length(over) == 0) next

    ratio <- cap[over] / conc_sum[over]
    for (nm in conc_keys) {
      MI_pred_df_l[[nm]][over, (q) := get(q) * ratio]
    }
  }

  stats <- data.frame(
    quantile = q_names,
    n_over = as.integer(n_over),
    p_over = as.numeric(n_over) / max(1L, nrow(MI_input_tmp)),
    stringsAsFactors = FALSE
  )
  list(pred = MI_pred_df_l, stats = stats)
}

cap_linear_concrete_total_mean <- function(MI_pred_mean_l, MI_input_tmp, cap_by_method) {
  concrete_names <- c(
    "Concrete Strength, 18MPa",
    "Concrete Strength, 21MPa",
    "Concrete Strength, 24MPa",
    "Concrete Strength, 27MPa",
    "Concrete Strength, 30MPa"
  )
  conc_keys <- paste0("MI_", concrete_names)
  conc_keys <- conc_keys[conc_keys %in% names(MI_pred_mean_l)]
  if (!length(conc_keys) || !length(cap_by_method)) {
    return(list(pred = MI_pred_mean_l, n_over = 0L, p_over = 0))
  }

  mth <- as.character(MI_input_tmp$Method)
  cap <- as.numeric(cap_by_method[mth])
  cap[!is.finite(cap) | cap <= 0] <- NA_real_

  conc_sum <- Reduce(`+`, lapply(conc_keys, function(nm) as.numeric(MI_pred_mean_l[[nm]])))
  over <- which(is.finite(cap) & is.finite(conc_sum) & conc_sum > cap & conc_sum > 0)
  if (!length(over)) {
    return(list(pred = MI_pred_mean_l, n_over = 0L, p_over = 0))
  }

  ratio <- cap[over] / conc_sum[over]
  for (nm in conc_keys) {
    MI_pred_mean_l[[nm]][over] <- MI_pred_mean_l[[nm]][over] * ratio
  }

  list(
    pred = MI_pred_mean_l,
    n_over = as.integer(length(over)),
    p_over = as.numeric(length(over)) / max(1L, nrow(MI_input_tmp))
  )
}

# ---------------------------
# directories / file paths
# ---------------------------

wd <- BUNDLE_PATH("Users", "parkseongjun", "Dropbox", "Sustainable AI", "Analysis")
path_out <- BUNDLE_PATH("Users", "parkseongjun", "Dropbox", "Sustainable AI", "Analysis", "Output")

path_data <- BUNDLE_PATH("Users", "parkseongjun", "Dropbox", "Sustainable AI", "Data")
path_images <- BUNDLE_PATH("Users", "parkseongjun", "DATA_SHARED")

system.time({
  path_info <- file.path(path_data, "MART/")
  mart_fullinfo_df <- read_parquet(file = paste0(path_info, "MART_June2023_Attributes_ByTitlePK_18Nov2025.parquet"))
  mart_title_sido_v <- substr(mart_fullinfo_df$'시군구_코드', 1, 2) %>% as.numeric
})

VER <- "4_5_3"
INPUT_GPKG_VER <- "4_5_2"

RES <- 10 # m
patch_size <- 256 # pix
patch_size_m <- patch_size * RES
BUFFER_WIDTH <- floor(patch_size / 2 * sqrt(2))

RUN_EXTRA_DIAGNOSTICS <- TRUE

boundary_filename <- BUNDLE_PATH("Users", "parkseongjun", "Dropbox", "GIS Data", "Korea", "Admin", "BND_SIDO_PG", "BND_SIDO_PG_TM.shp")
if (RUN_EXTRA_DIAGNOSTICS && file.exists(path.expand(boundary_filename))) {
  boundary_TM <- read_sf(boundary_filename)
} else {
  boundary_TM <- NULL
}

L3_GRDP_sf <- read_sf(file.path(BUILDINGMI_BUNDLE_DIR, "GRDP", "GRDP_2021.gpkg"))
L3_GRDP_sf$SIG_CD_GRDP_2025 <- L3_GRDP_sf$SIG_CD_GRDP
L3_GRDP_sf[L3_GRDP_sf$Sigungu == "군위군", ]$SIG_CD_GRDP <- 47720 # 군위군 원래 경상북도

path_info <- file.path(path_data, "MART/")

# Use the new MART GIS data
source(file.path(SCRIPT_DIR, "MART_Common.R"))

resolve_region_indices <- function(base_idx, region_names, start_region = NA_character_, only_region = NA_character_) {
  out_idx <- base_idx
  if (!is.na(only_region)) {
    only_i <- match(only_region, region_names)
    if (is.na(only_i)) {
      stop("Unknown --only-region value: ", only_region,
           ". Valid values: ", paste(region_names, collapse = ", "))
    }
    out_idx <- base_idx[base_idx == only_i]
    return(out_idx)
  }
  if (!is.na(start_region)) {
    start_i <- match(start_region, region_names)
    if (is.na(start_i)) {
      stop("Unknown --start-region value: ", start_region,
           ". Valid values: ", paste(region_names, collapse = ", "))
    }
    pos <- match(start_i, base_idx)
    if (is.na(pos)) {
      stop("Internal error: start region not found in loop order: ", start_region)
    }
    out_idx <- base_idx[pos:length(base_idx)]
  }
  out_idx
}

print_region_filter <- function(label, idx, region_names) {
  if (!is.na(ONLY_REGION)) {
    message(label, " filter: only-region=", ONLY_REGION, " (n=", length(idx), ")")
  } else if (!is.na(START_REGION)) {
    message(label, " filter: start-region=", START_REGION, " (n=", length(idx), ")")
  } else {
    message(label, " filter: all regions (n=", length(idx), ")")
  }
}

path_SHARED <- path_images
path_MART_GIS <- file.path(BDMI_RDATA_BUNDLE_DIR, "GPKG_19June2025_unet_pinn_v6/")

get_building_gpkg <- function(region_name) {
  file.path(path_MART_GIS, paste0(region_name, "_buildingSHP_MARTinfo_v", VER, ".gpkg"))
}
get_building_input_gpkg <- function(region_name) {
  file.path(path_MART_GIS, paste0(region_name, "_buildingSHP_MARTinfo_v", INPUT_GPKG_VER, ".gpkg"))
}
atomic_write_sf <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ext <- tools::file_ext(path)
  tmp <- tempfile(
    pattern = paste0(tools::file_path_sans_ext(basename(path)), "_tmp_"),
    tmpdir = dirname(path),
    fileext = if (nzchar(ext)) paste0(".", ext) else ""
  )
  layer_name <- tools::file_path_sans_ext(basename(path))
  on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
  write_sf(x, dsn = tmp, layer = layer_name)
  if (file.exists(path)) unlink(path, force = TRUE)
  if (!file.rename(tmp, path)) {
    ok <- file.copy(tmp, path, overwrite = TRUE)
    if (!isTRUE(ok)) stop("Failed to finalize sf write: ", path)
    unlink(tmp, force = TRUE)
  }
  invisible(path)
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

YEAR <- 2023

USE_MULTIPROCESS <- TRUE
detected_cores <- suppressWarnings(parallel::detectCores(logical = TRUE))
if (!is.finite(detected_cores) || is.na(detected_cores)) detected_cores <- 8L
N_WORKERS <- as.integer(max(1L, min(8L, detected_cores)))
MI_PRED_CHUNK_SIZE <- 30000L
EC_CALC_CHUNK_SIZE <- 25000L
SHOW_PROGRESS <- TRUE

# Keep MI stage parallel, but force STOCK_SGG_CAL stage to single-process
# to avoid RAM spikes during large spatial intersections.
USE_MULTIPROCESS_STOCK <- FALSE
N_WORKERS_STOCK <- 1L

CALC_EC <- TRUE
EPD_BOOT_XLSX_PATH <- file.path(BUILDINGMI_BUNDLE_DIR, "ST_EPD_GWP_Boot.xlsx")
EPD_RAW_XLSX_PATH <- file.path(BUILDINGMI_BUNDLE_DIR, "RCR_review_EPD.xlsx")
EC_DIAGNOSTIC_XLSX_PATH <- file.path(BUILDINGMI_BUNDLE_DIR, "MI_EC_by_category.xlsx")
EC_SANITY_LOG <- TRUE
EC_EF_CONCRETE_RANGE <- c(0.01, 2.00) # kgCO2/kg
EC_EF_STEEL_RANGE <- c(0.05, 5.00)    # kgCO2/kg
PARALLEL_MI_PRED <- isTRUE(USE_MULTIPROCESS) && N_WORKERS > 1L
LINEAR_CLIP_TO_TRAIN_RANGE <- TRUE
MF_FALLBACK_AREA_PER_HOUSE_M2 <- 70
LINEAR_FORCE_SINGLE_MI_PRED <- TRUE
LINEAR_SMEARING_MIN <- 0.5
LINEAR_SMEARING_MAX <- 10
LINEAR_CONCRETE_TOTAL_CAP_ENABLED <- TRUE
LINEAR_CONCRETE_TOTAL_CAP_P <- 0.99
message("Configured workers: ", N_WORKERS)

if (REBUILD_MI_FROM_SCRATCH) {
  message("MI cache disabled (--new): rebuilding all MI outputs from scratch.")
} else {
  message("MI cache enabled: using existing MI outputs and rebuilding only missing ones. Use --new to rebuild all.")
}
if (COMPARE_MS_EC_VS_BASE) {
  message("Final MS/EC base-vs-gf comparison enabled (--vs-base).")
}

# ---------------------------
# MI model + conversion (MI-safe)
# ---------------------------

path_model <- file.path(BUILDINGMI_BUNDLE_DIR, "")

if (USE_LINEAR_MI_MODEL) {
  MI_MODEL_ENGINE <- if (HAS_LOG_LINEAR) "loglinear" else "linear"
  if (HAS_LOG_LINEAR) {
    MI_MODEL_CANDIDATES <- c("MI_group_4var_AllBD_loglinearmodel.Rds")
  } else {
    MI_MODEL_CANDIDATES <- c(
      "MI_group_4var_AllBD_linearmodel.Rds",
      "MI_cat_4var_AllBD_linearmodel.Rds"
    )
  }
  MI_model_path <- NA_character_
  for (nm in MI_MODEL_CANDIDATES) {
    p <- file.path(path_model, nm)
    if (file.exists(p)) {
      MI_model_path <- p
      break
    }
  }
  if (is.na(MI_model_path)) {
    if (HAS_LOG_LINEAR) {
      MI_model_path <- find_latest_file(file.path(path_model, "run"), "MI_.*loglinearmodel\\.Rds$")
    } else {
      MI_model_path <- find_latest_file(
        file.path(path_model, "run"),
        "MI_.*linearmodel\\.Rds$",
        exclude_pattern = "loglinearmodel\\.Rds$"
      )
    }
  }
  if (is.na(MI_model_path) || !file.exists(MI_model_path)) {
    stop(
      "Cannot find ", if (HAS_LOG_LINEAR) "log-linear" else "linear", " MI model RDS. Expected one of: ",
      paste(MI_MODEL_CANDIDATES, collapse = ", "),
      if (HAS_LOG_LINEAR) " (or latest MI_*loglinearmodel.Rds under run/). " else " (or latest MI_*linearmodel.Rds under run/). ",
      "Create it with: Rscript BuildingMI/RScripts/build_MI_group_4var_AllBD_linearmodel.R"
    )
  }
  MI_CACHE_TAG <- if (HAS_LOG_LINEAR) "LogLinearModel" else "LinearModel"
  if (HAS_LOG_LINEAR) {
    message("MI model mode: log-linear (--linear --log)")
  } else {
    message("MI model mode: linear (--linear)")
  }
} else {
  MI_MODEL_ENGINE <- "rf"
  MI_model_name <- "MI_group_4var_AllBD_RFmodel.Rds"
  MI_model_path <- file.path(path_model, MI_model_name)
  if (!file.exists(MI_model_path)) {
    MI_model_path <- find_latest_file(file.path(path_model, "run"), "MI_group_4var_AllBD_RFmodel\\.Rds$")
  }
  if (is.na(MI_model_path) || !file.exists(MI_model_path)) {
    stop(
      "Cannot find RF MI model RDS (", MI_model_name, "). ",
      "Use --linear or place RF model at ", file.path(path_model, MI_model_name)
    )
  }
  MI_CACHE_TAG <- "RandomForest"
  message("MI model mode: random forest (--rf)")
}
message("Loading MI model: ", MI_model_path)
MI_model <- readRDS(file = MI_model_path)
IS_LINEAR_ENGINE <- MI_MODEL_ENGINE %in% c("linear", "loglinear")
OUTPUT_LOG_MEAN_PRED <- FALSE
if (OUTPUT_LOG_MEAN_PRED) {
  message("Log-linear robust mean output enabled: pred_mean will be computed separately.")
  message("Log-linear smearing bounds for mean reconstruction: [", LINEAR_SMEARING_MIN, ", ", LINEAR_SMEARING_MAX, "]")

  sm_u_diag <- vapply(MI_model, function(mm) {
    v <- suppressWarnings(as.numeric(attr(mm, "smearing_robust_uncapped")))
    if (!length(v)) return(NA_real_)
    v <- v[is.finite(v)]
    if (!length(v) || is.na(v[1]) || v[1] <= 0) NA_real_ else v[1]
  }, numeric(1))
  sm_u_diag <- sm_u_diag[is.finite(sm_u_diag)]
  if (length(sm_u_diag) > 0) {
    message(
      "Model smearing heavy-tail diagnostics: median=", signif(stats::median(sm_u_diag), 5),
      ", p90=", signif(stats::quantile(sm_u_diag, 0.9, na.rm = TRUE), 5),
      ", max=", signif(max(sm_u_diag), 5),
      ", n(>10)=", sum(sm_u_diag > 10),
      ", n(>100)=", sum(sm_u_diag > 100)
    )
  } else {
    message("Model smearing heavy-tail diagnostics: unavailable (no uncapped smearing attrs).")
  }
} else if (identical(MI_MODEL_ENGINE, "loglinear")) {
  message("Log-linear mean output disabled: q50 quantiles only.")
}

LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD <- numeric(0)
if (IS_LINEAR_ENGINE && isTRUE(LINEAR_CONCRETE_TOTAL_CAP_ENABLED)) {
  LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD <- build_linear_concrete_total_cap_by_method(
    MI_model,
    prob = LINEAR_CONCRETE_TOTAL_CAP_P
  )
  if (length(LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD)) {
    cap_summary <- sprintf(
      "n_method=%d, median_cap=%.4f",
      length(LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD),
      stats::median(LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD, na.rm = TRUE)
    )
    message("Linear concrete total cap enabled (prob=", LINEAR_CONCRETE_TOTAL_CAP_P, "): ", cap_summary)
  } else {
    warning("Linear concrete total cap enabled, but no concrete-cap values were derived from MI models.")
  }
}

MI_feature_ranges <- NULL
if (IS_LINEAR_ENGINE && isTRUE(LINEAR_CLIP_TO_TRAIN_RANGE)) {
  feature_range_path <- file.path(path_model, "Training_feature_ranges_by_archetype.csv")
  if (!file.exists(feature_range_path)) {
    feature_range_path <- find_latest_file(file.path(path_model, "MI_report"), "Training_feature_ranges_by_archetype\\.csv$")
  }
  if (!is.na(feature_range_path) && file.exists(feature_range_path)) {
    MI_feature_ranges <- read.csv(feature_range_path, stringsAsFactors = FALSE)
    message("Linear OOD clipping ranges loaded: ", feature_range_path)
  } else {
    warning("Linear OOD clipping enabled, but Training_feature_ranges_by_archetype.csv not found. Proceeding without clipping.")
  }
}

# --- MI SAFE conversion: prefer conversion_from_TableS4*_MI_safe.xlsx ---
# Fallback remains Supplementary Table S.4.
supp_xlsx_path <- file.path(path_model, "Supplementary materials Table 1-5_backup.xlsx")

conversion_xlsx_path <- file.path(BUILDINGMI_BUNDLE_DIR, "conversion_from_TableS4_MI_safe.xlsx")

conv_loaded <- load_conversion_safe(conversion_xlsx_path, supp_xlsx_path, verbose = TRUE)
conversion_kg <- conv_loaded$conversion_kg

# ------------------------------------------------------------------------------
# Robust conversion factor loading (avoid "4th column" ambiguity)
# - In this pipeline, we expect `conversion_kg_tb` to be **unit_per_kg (unit/kg)**,
#   because later we convert:
#     * GWP: (kgCO2/unit) / (unit/kg) = kgCO2/kg
#     * MI : (unit/m2)   / (unit/kg) = kg/m2
# - Some legacy files store kg_per_unit instead (kg/unit). If so, we invert.
# ------------------------------------------------------------------------------
mat_conversion_names <- unique(conversion_kg$Material) %>% make.names

nm_lower <- tolower(colnames(conversion_kg))
col_unit_per_kg <- grep("unit[._ ]*per[._ ]*kg|unitperkg|unit_per_kg", nm_lower, value = TRUE)[1]
col_kg_per_unit <- grep("kg[._ ]*per[._ ]*unit|kgperunit|kg_per_unit", nm_lower, value = TRUE)[1]

if (!is.na(col_unit_per_kg) && nzchar(col_unit_per_kg)) {
  conversion_kg_tb <- as.numeric(conversion_kg[[col_unit_per_kg]])
} else if (!is.na(col_kg_per_unit) && nzchar(col_kg_per_unit)) {
  conversion_kg_tb <- 1 / as.numeric(conversion_kg[[col_kg_per_unit]])
} else {
  v4 <- as.numeric(conversion_kg[[4]])
  conversion_kg_tb <- ifelse(v4 > 1, 1 / v4, v4)
}
names(conversion_kg_tb) <- mat_conversion_names
# ------------------------------------------------------------------------------

# Material classification (used for category grouping)
material_classification_path <- file.path(path_model, "material_classification.csv")
if (!file.exists(material_classification_path)) {
  material_classification_path <- find_latest_file(file.path(path_model, "run"), "material_classification\\.csv$")
}
if (!file.exists(material_classification_path)) stop("Cannot find material_classification.csv")
message("Loading material classification: ", material_classification_path)

group_info <- read.csv(material_classification_path, encoding = "Latin") %>% data.table
group_info <- group_info[group_info$Material != "Concrete Strength, 40MPa", ]

cat_fullnames <- unique(group_info$Category)
cols_category_l <- tapply(group_info$Material, INDEX = group_info$Category, FUN = c)[cat_fullnames]

if (CALC_EC) {
  if (file.exists(EPD_BOOT_XLSX_PATH)) {
    message("Loading EPD bootstrap summary: ", EPD_BOOT_XLSX_PATH)
    GWP_BOOT_summary <- openxlsx::read.xlsx(
      EPD_BOOT_XLSX_PATH,
      colNames = TRUE,
      rowNames = TRUE
    )
  } else if (file.exists(EPD_RAW_XLSX_PATH)) {
    message(
      "EPD bootstrap summary not found. Creating from raw EPD source: ",
      EPD_RAW_XLSX_PATH
    )
    GWP_BOOT_summary <- build_gwp_boot_summary_from_epd_raw(
      EPD_RAW_XLSX_PATH,
      n_boot = 1000L,
      seed = 2026L,
      verbose = TRUE
    )
    openxlsx::write.xlsx(
      GWP_BOOT_summary,
      file = EPD_BOOT_XLSX_PATH,
      colNames = TRUE,
      rowNames = TRUE,
      overwrite = TRUE
    )
    message("Saved EPD bootstrap summary cache: ", EPD_BOOT_XLSX_PATH)
  } else {
    stop(
      "CALC_EC=TRUE but no EPD source found.\n",
      "- Missing bootstrap summary: ", EPD_BOOT_XLSX_PATH, "\n",
      "- Missing raw EPD xlsx: ", EPD_RAW_XLSX_PATH
    )
  }

  # Canonicalize EPD material names to match MI/material_classification naming.
  gwp_boot_names_norm <- normalize_epd_type_to_material(rownames(GWP_BOOT_summary))
  if (anyDuplicated(gwp_boot_names_norm)) {
    dup_nm <- unique(gwp_boot_names_norm[duplicated(gwp_boot_names_norm)])
    warning(
      "Duplicate EPD material names after normalization: ",
      paste(dup_nm, collapse = ", "),
      ". Keeping first occurrence."
    )
    keep_idx <- !duplicated(gwp_boot_names_norm)
    GWP_BOOT_summary <- GWP_BOOT_summary[keep_idx, , drop = FALSE]
    gwp_boot_names_norm <- gwp_boot_names_norm[keep_idx]
  }
  rownames(GWP_BOOT_summary) <- gwp_boot_names_norm

  GWP_BOOT_summary <- GWP_BOOT_summary[rownames(GWP_BOOT_summary) != "Concrete Strength, 40MPa", ]

  GWP_BOOT_names <- rownames(GWP_BOOT_summary)
  GWP_STATIC_names <- group_info$Material[!(group_info$Material %in% GWP_BOOT_names)]
  GWP_STATIC_TB <- group_info[(group_info$Material %in% GWP_STATIC_names), "GWP.kg.CO2.eq..unit."]
  rownames(GWP_STATIC_TB) <- (group_info[(group_info$Material %in% GWP_STATIC_names), ]$"Material")
}

if (RUN_EXTRA_DIAGNOSTICS && CALC_EC) {
  if (file.exists(EC_DIAGNOSTIC_XLSX_PATH)) {
    dt_withMIandEC <- openxlsx::read.xlsx(EC_DIAGNOSTIC_XLSX_PATH, colNames = TRUE)

    dt_GWP_tmp <- dt_withMIandEC[, 16:20]
    colnames(dt_GWP_tmp) <- cat_fullnames[c(3, 2, 5, 4, 1)]
    dt_GWP_tmp <- dt_GWP_tmp[, cat_fullnames]

    GWP_long <- list(
      mean = function(x) mean(x, na.rm = TRUE),
      q025 = function(x) quantile(x, 0.025, na.rm = TRUE),
      q975 = function(x) quantile(x, 0.975, na.rm = TRUE)
    ) %>%
      lapply(\(fun)
        aggregate(dt_GWP_tmp,
          by = list(BuildingType = dt_withMIandEC$BuildingType,
                    Method = dt_withMIandEC$Method),
          FUN = fun
        ) %>%
          pivot_longer(cols = 3:ncol(.), names_to = "Category", values_to = "Value")
      ) %>%
      (\(lst) {
        lst$mean$Lower <- lst$q025$Value
        lst$mean$Upper <- lst$q975$Value
        lst$mean
      })()
  } else {
    message("EC diagnostics file not found (skip): ", EC_DIAGNOSTIC_XLSX_PATH)
  }
}

if (CALC_EC) {
  mi_material_names_mk <- make.names(names(MI_model))

  cols_EC_BOOT <- rownames(GWP_BOOT_summary) %>% make.names
  cols_EC_STAIC <- GWP_STATIC_names %>% make.names
  cols_EC <- c(cols_EC_BOOT, cols_EC_STAIC)

  mat_conversion_names <- unique(conversion_kg$Material) %>% make.names
  BOOT_conv <- mat_conversion_names[(mat_conversion_names %in% cols_EC_BOOT)]
  STATIC_conv <- mat_conversion_names[mat_conversion_names %in% cols_EC_STAIC]
  stopifnot(length(setdiff(mat_conversion_names, c(BOOT_conv, STATIC_conv))) == 0)

  GWP_Boot <- as.matrix(GWP_BOOT_summary[, c("Bootstrap.CI.Lower", "Bootstrap.Mean", "Bootstrap.CI.Upper")])
  rownames(GWP_Boot) <- make.names(rownames(GWP_Boot))

  GWP_Static <- as.numeric(GWP_STATIC_TB$GWP.kg.CO2.eq..unit.)
  names(GWP_Static) <- make.names(rownames(GWP_STATIC_TB))

  # kgCO2 / unit -> kgCO2 / kg
  # conversion_kg_tb is unit/kg, so multiply (not divide).
  GWP_Boot[BOOT_conv, ] <- GWP_Boot[BOOT_conv, ] * conversion_kg_tb[BOOT_conv]
  GWP_Static[STATIC_conv] <- GWP_Static[STATIC_conv] * conversion_kg_tb[STATIC_conv]

  # Keep only materials that exist in MI outputs to avoid out-of-bounds indexing later.
  missing_boot_in_mi <- setdiff(cols_EC_BOOT, mi_material_names_mk)
  missing_static_in_mi <- setdiff(cols_EC_STAIC, mi_material_names_mk)
  if (length(missing_boot_in_mi) > 0) {
    message(
      "Dropping EPD boot materials not present in MI model: ",
      paste(missing_boot_in_mi, collapse = ", ")
    )
  }
  if (length(missing_static_in_mi) > 0) {
    message(
      "Dropping static EPD materials not present in MI model: ",
      paste(missing_static_in_mi, collapse = ", ")
    )
  }
  cols_EC_BOOT <- intersect(cols_EC_BOOT, mi_material_names_mk)
  cols_EC_STAIC <- intersect(cols_EC_STAIC, mi_material_names_mk)
  cols_EC <- c(cols_EC_BOOT, cols_EC_STAIC)

  GWP_Boot <- GWP_Boot[cols_EC_BOOT, , drop = FALSE]
  GWP_Static <- GWP_Static[cols_EC_STAIC]
} else {
  cols_EC_BOOT <- character(0)
  cols_EC_STAIC <- character(0)
  cols_EC <- character(0)
  GWP_Boot <- matrix(numeric(0), nrow = 0, ncol = 3)
  GWP_Static <- numeric(0)
}

RESIDENTIAL_TH <- 0.5

# ---------------------------
# Non-residential MI model (unchanged)
# ---------------------------

MI_mixed_fname <- file.path(BUILDINGMI_BUNDLE_DIR, "MI_MixedUse_Mar2025.xlsx")
MI_mixed_df <- readxl::read_xlsx(MI_mixed_fname)
MI_mixed_df$Structure <- factor(MI_mixed_df$Structure, labels = c("RC", "SRC"), levels = c("철근콘크리트", "철근철골콘크리트"))

MI_mixed_df$NetArea <- MI_mixed_df$AreaMid_m2

rc_cd <- 21
src_cd_v <- c(40, 41, 42, 49)

str_levels <- c(rc_cd, src_cd_v)
str_labels <- c("RC", rep("SRC", length(src_cd_v)))

PROCESSMI <- TRUE

if (PROCESSMI) {

  MI_nonres_m_concrete <- ranger(
    Concrete ~ NetArea + Structure,
    data = MI_mixed_df,
    num.threads = as.integer(N_WORKERS)
  )
  MI_nonres_m_rebar <- ranger(
    Rebar ~ NetArea + Structure,
    data = MI_mixed_df,
    num.threads = as.integer(N_WORKERS)
  )

  getMIinfo <- function(buildingSHP_in, REGION_NAME_in) {

    NofHouses <- get_numeric_col(
      buildingSHP_in,
      c("호_수(호)", "호_수.호.", "세대_수(세대)", "세대_수.세대.", "세대수", "세대_수"),
      default = 1,
      warn_label = "호수/household count"
    )
    NofHouses[!is.finite(NofHouses) | NofHouses <= 0] <- 1

    GRO_FLO_CO <- buildingSHP_in$GRO_FLO_CO
    GRO_FLO_CO[is.na(GRO_FLO_CO)] <- 0
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO == 0))

    FLOOR_NO_MAX <- as.numeric(buildingSHP_in$FLOOR_NO_MAX)
    FLOOR_NO_MAX[!is.finite(FLOOR_NO_MAX)] <- NA
    FLOOR_NO_MAX[FLOOR_NO_MAX == 0] <- NA
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(FLOOR_NO_MAX))

    fill1 <- FLOOR_NO_MAX[GRO_FLO_CO == 0]
    fill1[is.na(fill1)] <- 0
    GRO_FLO_CO[GRO_FLO_CO == 0] <- fill1
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO == 0))

    FLOOR_OVER <- as.numeric(buildingSHP_in$지상_층_수)
    fill2 <- FLOOR_OVER[GRO_FLO_CO == 0]
    fill2[is.na(fill2)] <- 0
    GRO_FLO_CO[GRO_FLO_CO == 0] <- fill2

    if (RUN_EXTRA_DIAGNOSTICS) {
      print(summary(GRO_FLO_CO == 0))
      print(summary(GRO_FLO_CO))
    }
    GRO_FLO_CO[GRO_FLO_CO == 0] <- NA
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO))

    NetArea <- get_numeric_col(
      buildingSHP_in,
      c("연면적(㎡)", "연면적..."),
      warn_label = "연면적/net area"
    )
    NetArea[!is.finite(NetArea) | NetArea <= 0] <- NA

    Height_best <- buildingSHP_in$HEIGHT_GAPFILLED
    Height_best[is.na(Height_best)] <- buildingSHP_in$Height_BHE[is.na(Height_best)]

    m_df <- data.frame(cbind(NetArea, AreaPoly = buildingSHP_in$AREA_POLY, GRO_FLO_CO, Height_best))
    colnames(m_df) <- c("NetArea", "AreaPoly", "GRO_FLO_CO", "Height_best")

    m0 <- lm(GRO_FLO_CO ~ Height_best, data = m_df)
    GRO_FLO_CO_est1 <- predict(m0, newdata = m_df)
    GRO_FLO_CO_est1[GRO_FLO_CO_est1 < 1] <- 1

    GRO_FLO_CO_gf <- GRO_FLO_CO
    GRO_FLO_CO_gf[is.na(GRO_FLO_CO_gf)] <- GRO_FLO_CO_est1[is.na(GRO_FLO_CO_gf)]
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO_gf))

    NetArea_RF_fname <- paste0(path_MART_GIS, REGION_NAME_in, "_buildingSHP_NetArea_RF_v", VER, ".Rds")
    NetArea_file_exists <- file.exists(NetArea_RF_fname)
    if (REBUILD_MI_FROM_SCRATCH) {
      NetArea_file_exists <- FALSE
    }

    m1_df <- data.frame(cbind(NetArea, AreaPoly = buildingSHP_in$AREA_POLY, GRO_FLO_CO_gf, Height_best))

    imp <- mice(m1_df, m = 1, method = "pmm", maxit = 5)
    completed <- complete(imp, 1)
    m1_df <- as.data.table(completed)

    if (!NetArea_file_exists) {
      print("Modelling Net Area using RF")
      system.time({
        m_NetArea <- ranger(
          NetArea ~ AreaPoly + GRO_FLO_CO_gf + Height_best,
          data = m1_df,
          num.threads = as.integer(N_WORKERS)
        )
      })
      saveRDS(m_NetArea, NetArea_RF_fname)
    } else {
      m_NetArea <- readRDS(NetArea_RF_fname)
    }

    NetArea_est1 <- predict(
      m_NetArea,
      data = m1_df,
      num.threads = as.integer(N_WORKERS)
    )$predictions
    NetArea_est1[NetArea_est1 < 0] <- NA

    NNratio <- NetArea / NetArea_est1
    NetArea[which(NNratio > 1E3)] <- NA

    NetArea_gf <- NetArea
    NetArea_gf[is.na(NetArea)] <- NetArea_est1[is.na(NetArea)]
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(is.na(NetArea_gf)))
      print(summary(NetArea_gf))
    }

    NetArea_gf <- pmax_robust(NetArea_gf, buildingSHP_in$AREA_POLY)
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(summary(NetArea_gf))
      print(summary(is.na(NetArea_gf)))
    }

    NetArea_gf[NetArea_gf <= 0] <- NA

    AreaPerHouse <- NetArea_gf / NofHouses
    AreaPerHouse[!is.finite(AreaPerHouse)] <- NA
    AreaPerHouse[AreaPerHouse <= 0] <- NA
    if (RUN_EXTRA_DIAGNOSTICS) print(table(is.na(AreaPerHouse)))

    YR1 <- as.numeric(buildingSHP_in$허가번호_년)
    YR2 <- as.numeric(str_sub(buildingSHP_in$착공_일, 1, 4))
    YR3 <- as.numeric(str_sub(buildingSHP_in$사용승인_일, 1, 4))
    YR4 <- as.numeric(str_sub(buildingSHP_in$허가_일, 1, 4))

    YR <- YR3
    YR[YR < 1500] <- NA
    YR[is.na(YR)] <- YR2[is.na(YR)]
    YR[YR < 1500] <- NA
    YR[is.na(YR)] <- YR1[is.na(YR)]
    YR[YR < 1500] <- NA
    YR[is.na(YR)] <- YR4[is.na(YR)]
    YR[YR < 1500] <- NA
    if (RUN_EXTRA_DIAGNOSTICS) print(table(is.na(YR)))

    Structure <- factor(buildingSHP_in$구조_코드)
    m2_df <- data.frame(cbind(YR, Structure))

    m2 <- lm(YR ~ Structure, data = m2_df)
    YRpred <- predict(m2, data = m2_df)
    YRpred <- round(YRpred, 0)
    YRgf <- YR
    YRgf[is.na(YRgf)] <- YRpred[is.na(YRgf)]
    if (RUN_EXTRA_DIAGNOSTICS) print(table(is.na(YRgf)))

    YRgf[is.na(YRgf)] <- median(YR, na.rm = TRUE)
    if (RUN_EXTRA_DIAGNOSTICS) print(table(is.na(YRgf)))

    PC_YN <- buildingSHP_in$구조_코드 == 22
    PC_YN[is.na(PC_YN)] <- FALSE

    MF_YN <- str_starts(buildingSHP_in$BDTYP_CD, pattern = "02")
    HI_YN <- GRO_FLO_CO > 5

    SF_Title_InclExtra_YN <- str_starts(buildingSHP_in$BDTYP_CD, pattern = "01")

    Resid_Title_YN <- as.numeric(buildingSHP_in$BDTYP_CD) %in% Res_Standard
    Resid_Title_InclExtra_YN <- SF_Title_InclExtra_YN | MF_YN
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(buildingSHP_in$주_용도_코드_명 == "공동주택"))
      print(table(Resid_Title_YN))
      print(table(Resid_Title_InclExtra_YN))
    }

    Resid_Main_YN <- buildingSHP_in$MainUse_Residential_AreaPerc > RESIDENTIAL_TH
    Resid_Other_YN <- buildingSHP_in$OtherUse_Residential_AreaPerc > RESIDENTIAL_TH
    Resid_Floor_YN <- Resid_Main_YN | Resid_Other_YN
    if (RUN_EXTRA_DIAGNOSTICS) print(table(Resid_Title_YN, Resid_Floor_YN))

    # MF buildings with missing/invalid household counts can explode AreaPerHouse.
    # Estimate households from net area so feature definition stays consistent with training intent.
    NofHouses_gf <- NofHouses
    idx_est_households <- MF_YN & (!is.finite(NofHouses_gf) | NofHouses_gf <= 1)
    if (any(idx_est_households, na.rm = TRUE)) {
      est_households <- pmax(1, round(NetArea_gf / MF_FALLBACK_AREA_PER_HOUSE_M2))
      NofHouses_gf[idx_est_households] <- est_households[idx_est_households]
    }
    AreaPerHouse <- NetArea_gf / NofHouses_gf
    AreaPerHouse[!is.finite(AreaPerHouse) | AreaPerHouse <= 0] <- NA
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(MF_YN, NofHouses_gf <= 1, useNA = "ifany"))
      print(quantile(AreaPerHouse[MF_YN], c(0.5, 0.9, 0.99), na.rm = TRUE))
    }

    ResidentialYN <- Resid_Floor_YN
    if (RUN_EXTRA_DIAGNOSTICS) print(table(is.na(ResidentialYN)))
    ResidentialYN[is.na(ResidentialYN)] <- Resid_Title_YN[is.na(ResidentialYN)]
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(is.na(ResidentialYN)))
      print(table(ResidentialYN))
    }

    ArcheType <- ifelse(MF_YN, "MF-WL-low", "NonResidential")
    ArcheType[MF_YN & HI_YN] <- "MF-WL-high"
    ArcheType[SF_Title_InclExtra_YN & (!HI_YN)] <- "SF-WL-low"
    ArcheType[MF_YN & PC_YN] <- "MF-PC-low"

    MI_info <- data.table(
      ResidentialYN, Resid_Title_YN, Resid_Title_InclExtra_YN, Resid_Floor_YN,
      NetArea_gf, ArcheType, AreaPerHouse = AreaPerHouse,
      Ground.Floor = GRO_FLO_CO_gf, Construction.Year = YRgf, Structure
    )

    return(MI_info)
  }

  mi_region_idx <- resolve_region_indices(
    base_idx = rev(seq_along(PROVINCE_NAME)),
    region_names = PROVINCE_NAME,
    start_region = START_REGION,
    only_region = ONLY_REGION
  )
  print_region_filter("PROCESSMI", mi_region_idx, PROVINCE_NAME)
  mi_pred_worker_n <- min(as.integer(N_WORKERS), length(MI_model))
  if (IS_LINEAR_ENGINE && isTRUE(LINEAR_FORCE_SINGLE_MI_PRED)) {
    mi_pred_worker_n <- 1L
    message("Linear mode: forcing single-worker MI prediction to avoid worker disconnect/OOM.")
  }
  use_parallel_mi_pred <- isTRUE(PARALLEL_MI_PRED) && mi_pred_worker_n > 1L
  if (use_parallel_mi_pred) {
    cl_mi_pred <- parallel::makeCluster(mi_pred_worker_n)
    doSNOW::registerDoSNOW(cl_mi_pred)
    `%MI_PRED_DO%` <- `%dopar%`
    message("PROCESSMI material-pred multiprocessing: ", mi_pred_worker_n, " workers")
  } else {
    foreach::registerDoSEQ()
    `%MI_PRED_DO%` <- `%do%`
    message("PROCESSMI material-pred single-process mode")
  }

  if (SHOW_PROGRESS) {
    pb_mi <- txtProgressBar(min = 0, max = length(mi_region_idx), style = 3)
  }

  for (mi_i in seq_along(mi_region_idx)) {
    r_idx <- mi_region_idx[mi_i]

    REGION_NAME <- PROVINCE_NAME[r_idx]
    print(REGION_NAME)

    buildingSHP <- read_sf(get_building_input_gpkg(REGION_NAME))
    NETAREA_COL <- pick_existing_col(buildingSHP, c("연면적(㎡)", "연면적..."))
    if (is.na(NETAREA_COL)) {
      stop("Missing net area column in input gpkg for ", REGION_NAME,
           ". Expected one of: 연면적(㎡), 연면적...")
    }

    if (r_idx == 1) {
      buildingSHP[436202, NETAREA_COL] <- "15297.327"
    } else if (r_idx == 17) {
      buildingSHP[which(buildingSHP[[NETAREA_COL]] == "11177663"), NETAREA_COL] <- "11177.663"
    }

    MI_pred_fname <- paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MI_", MI_CACHE_TAG, "_v", VER, ".Rds")
    MI_input_fname <- paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MI_Input_", MI_CACHE_TAG, "_v", VER, ".Rds")
    MI_mean_fname <- paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MI_Mean_", MI_CACHE_TAG, "_v", VER, ".Rds")
    need_mean_pred <- isTRUE(OUTPUT_LOG_MEAN_PRED)

    MI_file_exists <- file.exists(MI_pred_fname) && file.exists(MI_input_fname)
    if (REBUILD_MI_FROM_SCRATCH) {
      MI_file_exists <- FALSE
    }
    mi_just_rebuilt <- FALSE

    if (!MI_file_exists) {
      print("RECAL MI")
      print(REGION_NAME)
      mi_just_rebuilt <- TRUE

      MI_input_tmp <- getMIinfo(buildingSHP, REGION_NAME)
      if (RUN_EXTRA_DIAGNOSTICS) {
        print(table(is.finite(MI_input_tmp$AreaPerHouse)))
        print(table(is.na(MI_input_tmp$Construction.Year)))
        print(table(is.na(MI_input_tmp$NetArea_gf)))
        print(table(is.na(MI_input_tmp$ArcheType)))
      }

      # Fast/robust categorical fill:
      # - NonResidential is outside ARCHETYPE_v, so direct factor casting creates massive NA in Method.
      # - Fill Method/Structure with mode-based defaults first, then run mice only on numeric fields.
      method_chr <- as.character(MI_input_tmp$ArcheType)
      method_chr[!(method_chr %in% ARCHETYPE_v)] <- NA_character_
      method_mode <- names(which.max(table(method_chr)))
      if (!length(method_mode) || is.na(method_mode) || !nzchar(method_mode)) {
        method_mode <- ARCHETYPE_v[1]
      }
      method_chr[is.na(method_chr)] <- method_mode
      MI_input_tmp$Method <- factor(method_chr, levels = ARCHETYPE_v)

      structure_chr <- as.character(MI_input_tmp$Structure)
      structure_mode <- names(which.max(table(structure_chr)))
      if (!length(structure_mode) || is.na(structure_mode) || !nzchar(structure_mode)) {
        structure_mode <- "21"
      }
      structure_chr[is.na(structure_chr) | !nzchar(structure_chr)] <- structure_mode
      MI_input_tmp$Structure <- factor(structure_chr)

      if (RUN_EXTRA_DIAGNOSTICS) {
        print(table(is.na(MI_input_tmp$Method)))
        print(table(MI_input_tmp$Method))
        print(table(is.na(MI_input_tmp$Structure)))
      }

      cols_roughfix_num <- c("AreaPerHouse", "Ground.Floor", "Construction.Year")
      imp <- mice(
        MI_input_tmp[, ..cols_roughfix_num],
        m = 1,
        method = "pmm",
        maxit = 5,
        printFlag = FALSE
      )
      completed <- complete(imp, 1)
      MI_input_tmp[, (cols_roughfix_num) := as.data.table(completed)]

      n_MI <- length(MI_model)

      MI_input_tmp$Construction.Year[MI_input_tmp$Construction.Year < 1500] <- NA

      if (IS_LINEAR_ENGINE && isTRUE(LINEAR_CLIP_TO_TRAIN_RANGE) && !is.null(MI_feature_ranges)) {
        clip_res <- clip_mi_features_to_training_range(MI_input_tmp, MI_feature_ranges)
        MI_input_tmp <- clip_res$dt
        if (!is.null(clip_res$stats)) {
          clipped_pct <- round(100 * clip_res$stats$p_clipped, 2)
          msg <- paste0(
            clip_res$stats$feature, ": ",
            clipped_pct, "% (low=", clip_res$stats$n_low, ", high=", clip_res$stats$n_high, ")"
          )
          message("[linear OOD clip] ", REGION_NAME, " -> ", paste(msg, collapse = "; "))
        }
      }

      num.threads <- if (use_parallel_mi_pred) 1L else as.integer(N_WORKERS)
      pred_opts <- list()
      if (use_parallel_mi_pred && SHOW_PROGRESS) {
        pb_mat <- txtProgressBar(min = 0, max = n_MI, style = 3)
        progress_mat <- function(n) setTxtProgressBar(pb_mat, n)
        pred_opts <- list(progress = progress_mat)
      }

      pred_both_l <- foreach(
        m_idx = 1:n_MI,
        .inorder = TRUE,
        .packages = c("ranger", "data.table"),
        .export = c("predict_quantiles_chunked", "predict_mean_chunked", "MI_PRED_CHUNK_SIZE"),
        .options.snow = pred_opts
      ) %MI_PRED_DO% {
        MI_model_tmp <- MI_model[[m_idx]]
        if (SHOW_PROGRESS && !use_parallel_mi_pred) {
          cat(sprintf("[MI predict] %d/%d: %s\n", m_idx, n_MI, names(MI_model)[m_idx]))
          flush.console()
        }

        MI_pred_tmp <- predict_quantiles_chunked(
          MI_model_tmp,
          newdata = MI_input_tmp,
          quantiles = c(0.025, 0.5, 0.975),
          num.threads = num.threads,
          chunk_size = MI_PRED_CHUNK_SIZE
        )

        MI_pred_tmp[MI_pred_tmp < 0] <- 0
        MI_pred_tmp[is.na(MI_pred_tmp)] <- 0

        colnames(MI_pred_tmp) <- c("lwr025", "pred", "upr975")

        MI_mean_tmp <- NULL
        if (need_mean_pred) {
          MI_mean_tmp <- predict_mean_chunked(
            MI_model_tmp,
            newdata = MI_input_tmp,
            num.threads = num.threads,
            chunk_size = MI_PRED_CHUNK_SIZE
          )
          MI_mean_tmp[!is.finite(MI_mean_tmp) | MI_mean_tmp < 0] <- 0
        }

        return(list(pred_q = data.table(MI_pred_tmp), pred_mean = MI_mean_tmp))
      }
      if (use_parallel_mi_pred && SHOW_PROGRESS) {
        close(pb_mat)
      }

      MI_pred_df_l <- lapply(pred_both_l, function(x) x$pred_q)
      names(MI_pred_df_l) <- paste0("MI_", names(MI_model))
      if (need_mean_pred) {
        MI_pred_mean_l <- lapply(pred_both_l, function(x) x$pred_mean)
        names(MI_pred_mean_l) <- names(MI_pred_df_l)
      } else {
        MI_pred_mean_l <- NULL
      }

      saveRDS(MI_pred_df_l, MI_pred_fname)
      if (need_mean_pred) saveRDS(MI_pred_mean_l, MI_mean_fname)
      saveRDS(MI_input_tmp, MI_input_fname)
    }

    # Read cached MI only when not rebuilt in this iteration.
    if (!mi_just_rebuilt) {
      MI_input_tmp <- readRDS(MI_input_fname)
      MI_pred_df_l <- readRDS(MI_pred_fname)
      MI_pred_mean_l <- NULL
      if (need_mean_pred) {
        if (file.exists(MI_mean_fname)) {
          MI_pred_mean_l <- readRDS(MI_mean_fname)
        } else {
          message("Mean MI cache not found. Recomputing robust mean predictions: ", REGION_NAME)
          MI_pred_mean_l <- lapply(seq_along(MI_model), function(m_idx) {
            MI_model_tmp <- MI_model[[m_idx]]
            v <- predict_mean_chunked(
              MI_model_tmp,
              newdata = MI_input_tmp,
              num.threads = as.integer(N_WORKERS),
              chunk_size = MI_PRED_CHUNK_SIZE
            )
            v[!is.finite(v) | v < 0] <- 0
            v
          })
          names(MI_pred_mean_l) <- paste0("MI_", names(MI_model))
          saveRDS(MI_pred_mean_l, MI_mean_fname)
        }
      }
    } else {
      if (!exists("MI_pred_mean_l", inherits = FALSE)) {
        MI_pred_mean_l <- NULL
      }
    }

    if (IS_LINEAR_ENGINE && isTRUE(LINEAR_CONCRETE_TOTAL_CAP_ENABLED) &&
        length(LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD) > 0) {
      cap_res <- cap_linear_concrete_total(
        MI_pred_df_l = MI_pred_df_l,
        MI_input_tmp = MI_input_tmp,
        cap_by_method = LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD
      )
      MI_pred_df_l <- cap_res$pred
      if (!is.null(cap_res$stats)) {
        msg <- paste0(
          cap_res$stats$quantile, ": ",
          round(100 * cap_res$stats$p_over, 2), "% (n=", cap_res$stats$n_over, ")"
        )
        message("[linear concrete cap] ", REGION_NAME, " -> ", paste(msg, collapse = "; "))
      }
      if (!is.null(MI_pred_mean_l)) {
        cap_res_mean <- cap_linear_concrete_total_mean(
          MI_pred_mean_l = MI_pred_mean_l,
          MI_input_tmp = MI_input_tmp,
          cap_by_method = LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD
        )
        MI_pred_mean_l <- cap_res_mean$pred
        message(
          "[linear concrete cap mean] ", REGION_NAME, " -> ",
          round(100 * cap_res_mean$p_over, 2), "% (n=", cap_res_mean$n_over, ")"
        )
      }
    }

    # ---------------------------
    # Unit conversion (MI-safe): unit/m2 -> kg/m2
    # ---------------------------
    MI_pred_df_l <- apply_MI_unit_conversion(MI_pred_df_l, conversion_kg_tb, strict = TRUE)
    if (!is.null(MI_pred_mean_l)) {
      MI_pred_mean_l <- apply_MI_unit_conversion_mean(MI_pred_mean_l, conversion_kg_tb, strict = TRUE)
    }
    # ---------------------------

    # Non-residential MI overrides (unchanged)
    MI_Structure_cd_v <- factor(MI_input_tmp$Structure, labels = str_labels, levels = str_levels)

    MI_nonres_input_tmp <- cbind(Structure = MI_Structure_cd_v, NetArea = MI_input_tmp$NetArea_gf) %>% data.table
    MI_nonres_input_tmp$Structure <- MI_Structure_cd_v

    MI_nonres_concrete_m <- predict(
      MI_nonres_m_concrete,
      data = MI_nonres_input_tmp,
      num.threads = as.integer(N_WORKERS)
    )$predictions
    MI_nonres_rebar_m <- predict(
      MI_nonres_m_rebar,
      data = MI_nonres_input_tmp,
      num.threads = as.integer(N_WORKERS)
    )$predictions

    MI_nonres_concrete_m[MI_nonres_concrete_m < 0] <- 0
    MI_nonres_rebar_m[MI_nonres_rebar_m < 0] <- 0

    filtered_vector <- MI_nonres_concrete_m[MI_input_tmp$ArcheType == "NonResidential"]
    dt_conc_tb <- as.data.table(replicate(3, filtered_vector, simplify = FALSE))
    MI_pred_df_l[["MI_Concrete Strength, 30MPa"]][MI_input_tmp$ArcheType == "NonResidential", ] <- dt_conc_tb
    if (!is.null(MI_pred_mean_l)) {
      MI_pred_mean_l[["MI_Concrete Strength, 30MPa"]][MI_input_tmp$ArcheType == "NonResidential"] <- filtered_vector
    }

    filtered_vector2 <- MI_nonres_rebar_m[MI_input_tmp$ArcheType == "NonResidential"]
    dt_steel_tb <- as.data.table(replicate(3, filtered_vector2, simplify = FALSE))
    MI_pred_df_l[["MI_Deformed rebar"]][MI_input_tmp$ArcheType == "NonResidential", ] <- dt_steel_tb
    if (!is.null(MI_pred_mean_l)) {
      MI_pred_mean_l[["MI_Deformed rebar"]][MI_input_tmp$ArcheType == "NonResidential"] <- filtered_vector2
    }

    # Determine residential stock weights
    ResidentialRatioTitle <- ifelse(MI_input_tmp$Resid_Title_YN, 1, 0)
    ResidentialRatio <- ResidentialRatioTitle

    Residential_FloorBased <- pmax_robust(buildingSHP$MainUse_Residential_AreaPerc, buildingSHP$OtherUse_Residential_AreaPerc)
    ResidentialRatio[(ResidentialRatio == 0) & (!is.na(Residential_FloorBased))] <- Residential_FloorBased[(ResidentialRatio == 0) & (!is.na(Residential_FloorBased))]

    Over_FloorBased <- pmax_robust(buildingSHP$Over_MainUse_Residential_AreaPerc, buildingSHP$Over_OtherUse_Residential_AreaPerc)
    if (RUN_EXTRA_DIAGNOSTICS) print(table(is.na(Over_FloorBased)))
    ResidentialRatio_over <- ResidentialRatio * Over_FloorBased
    # Keep stock/EC weighting consistent with the downstream residential-area fallback.
    ResidentialRatio_over_fixed <- ResidentialRatio_over
    over_fix_idx <- (!is.finite(ResidentialRatio_over_fixed) | ResidentialRatio_over_fixed <= 0) & (ResidentialRatio > 0)
    ResidentialRatio_over_fixed[over_fix_idx] <- ResidentialRatio[over_fix_idx]
    netarea_baseline <- suppressWarnings(as.numeric(buildingSHP[[NETAREA_COL]]))
    netarea_baseline[!is.finite(netarea_baseline) | netarea_baseline < 0] <- 0

    # Memory-efficient path for both stock and EC:
    # accumulate by category in row chunks to avoid n x materials x scenarios arrays.
    q_names <- c("lwr025", "pred", "upr975")
    n_rows <- nrow(buildingSHP)
    n_models <- length(MI_pred_df_l)

    stock_cat_acc <- lapply(cat_fullnames, function(x) {
      matrix(0, nrow = n_rows, ncol = 3, dimnames = list(NULL, q_names))
    })
    names(stock_cat_acc) <- cat_fullnames
    stock_mean_cat_acc <- NULL
    if (!is.null(MI_pred_mean_l)) {
      stock_mean_cat_acc <- lapply(cat_fullnames, function(x) numeric(n_rows))
      names(stock_mean_cat_acc) <- cat_fullnames
    }
    stock_base_cat_acc <- NULL
    stock_base_mean_cat_acc <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      stock_base_cat_acc <- lapply(cat_fullnames, function(x) {
        matrix(0, nrow = n_rows, ncol = 3, dimnames = list(NULL, q_names))
      })
      names(stock_base_cat_acc) <- cat_fullnames
      if (!is.null(MI_pred_mean_l)) {
        stock_base_mean_cat_acc <- lapply(cat_fullnames, function(x) numeric(n_rows))
        names(stock_base_mean_cat_acc) <- cat_fullnames
      }
    }

    mat_to_cat <- setNames(as.character(group_info$Category), make.names(group_info$Material))
    ec_cat_names <- c(cat_fullnames, "EC_Total")

    row_q3 <- function(m) {
      if (nrow(m) == 0) {
        return(matrix(numeric(0), nrow = 0, ncol = 3, dimnames = list(NULL, q_names)))
      }
      t(apply(
        m, 1,
        function(v) stats::quantile(v, probs = c(0.025, 0.5, 0.975), na.rm = TRUE, names = FALSE)
      ))
    }

    if (CALC_EC) {
      ec_cat_q_acc <- lapply(ec_cat_names, function(x) {
        matrix(0, nrow = n_rows, ncol = 3, dimnames = list(NULL, q_names))
      })
      names(ec_cat_q_acc) <- ec_cat_names
      ec_mean_cat_acc <- NULL
      if (!is.null(MI_pred_mean_l)) {
        ec_mean_cat_acc <- lapply(ec_cat_names, function(x) numeric(n_rows))
        names(ec_mean_cat_acc) <- ec_cat_names
      }
      ec_base_cat_q_acc <- NULL
      ec_base_mean_cat_acc <- NULL
      if (COMPARE_MS_EC_VS_BASE) {
        ec_base_cat_q_acc <- lapply(ec_cat_names, function(x) {
          matrix(0, nrow = n_rows, ncol = 3, dimnames = list(NULL, q_names))
        })
        names(ec_base_cat_q_acc) <- ec_cat_names
        if (!is.null(MI_pred_mean_l)) {
          ec_base_mean_cat_acc <- lapply(ec_cat_names, function(x) numeric(n_rows))
          names(ec_base_mean_cat_acc) <- ec_cat_names
        }
      }

      static_gwp_mk <- GWP_Static[cols_EC_STAIC]
      ec_chunk_size <- as.integer(EC_CALC_CHUNK_SIZE)
      if (!is.finite(ec_chunk_size) || is.na(ec_chunk_size) || ec_chunk_size <= 0L) {
        ec_chunk_size <- 20000L
      }
      chunk_starts <- seq.int(1L, n_rows, by = ec_chunk_size)
      if (SHOW_PROGRESS) {
        message("EC chunk accumulation: ", length(chunk_starts), " chunks (size=", ec_chunk_size, ")")
      }
    } else {
      ec_cat_q_acc <- NULL
      ec_base_cat_q_acc <- NULL
      ec_base_mean_cat_acc <- NULL
      ec_chunk_size <- n_rows
      chunk_starts <- 1L
    }

    for (chunk_i in seq_along(chunk_starts)) {
      i1 <- chunk_starts[chunk_i]
      i2 <- min(n_rows, i1 + ec_chunk_size - 1L)
      idx <- i1:i2
      chunk_n <- length(idx)

      stock_weight <- MI_input_tmp$NetArea_gf[idx] * ResidentialRatio_over_fixed[idx]
      stock_weight[!is.finite(stock_weight)] <- 0
      stock_weight_base <- NULL
      if (COMPARE_MS_EC_VS_BASE) {
        stock_weight_base <- netarea_baseline[idx] * ResidentialRatio_over_fixed[idx]
        stock_weight_base[!is.finite(stock_weight_base)] <- 0
      }

      if (CALC_EC) {
        ec_combo_by_cat <- lapply(cat_fullnames, function(x) matrix(0, nrow = chunk_n, ncol = 9))
        names(ec_combo_by_cat) <- cat_fullnames
        ec_combo_total <- matrix(0, nrow = chunk_n, ncol = 9)
        if (COMPARE_MS_EC_VS_BASE) {
          ec_combo_by_cat_base <- lapply(cat_fullnames, function(x) matrix(0, nrow = chunk_n, ncol = 9))
          names(ec_combo_by_cat_base) <- cat_fullnames
          ec_combo_total_base <- matrix(0, nrow = chunk_n, ncol = 9)
        }
      }

      for (j in seq_len(n_models)) {
        mat_key <- make.names(sub("^MI_", "", names(MI_pred_df_l)[j]))
        cat_nm <- mat_to_cat[[mat_key]]
        if (is.null(cat_nm) || is.na(cat_nm) || !(cat_nm %in% cat_fullnames)) next

        pred_chunk <- as.matrix(MI_pred_df_l[[j]][idx, , drop = FALSE])
        pred_chunk[!is.finite(pred_chunk)] <- 0

        stock_chunk <- pred_chunk * stock_weight
        stock_cat_acc[[cat_nm]][idx, ] <- stock_cat_acc[[cat_nm]][idx, ] + stock_chunk
        stock_chunk_base <- NULL
        if (COMPARE_MS_EC_VS_BASE) {
          stock_chunk_base <- pred_chunk * stock_weight_base
          stock_base_cat_acc[[cat_nm]][idx, ] <- stock_base_cat_acc[[cat_nm]][idx, ] + stock_chunk_base
        }
        pred_mean_chunk <- NULL
        stock_mean_chunk <- NULL
        stock_mean_base_chunk <- NULL
        if (!is.null(MI_pred_mean_l)) {
          pred_mean_chunk <- as.numeric(MI_pred_mean_l[[j]][idx])
          pred_mean_chunk[!is.finite(pred_mean_chunk) | pred_mean_chunk < 0] <- 0
          stock_mean_chunk <- pred_mean_chunk * stock_weight
          stock_mean_cat_acc[[cat_nm]][idx] <- stock_mean_cat_acc[[cat_nm]][idx] + stock_mean_chunk
          if (COMPARE_MS_EC_VS_BASE) {
            stock_mean_base_chunk <- pred_mean_chunk * stock_weight_base
            stock_base_mean_cat_acc[[cat_nm]][idx] <- stock_base_mean_cat_acc[[cat_nm]][idx] + stock_mean_base_chunk
          }
        }

        if (CALC_EC) {
          if (mat_key %in% cols_EC_BOOT) {
            gwp_v <- GWP_Boot[mat_key, ]
            if (all(is.finite(gwp_v))) {
              for (q_idx in 1:3) {
                s_q <- stock_chunk[, q_idx]
                for (g_idx in 1:3) {
                  comb_idx <- (q_idx - 1L) * 3L + g_idx
                  add_v <- s_q * gwp_v[g_idx]
                  ec_combo_by_cat[[cat_nm]][, comb_idx] <- ec_combo_by_cat[[cat_nm]][, comb_idx] + add_v
                  ec_combo_total[, comb_idx] <- ec_combo_total[, comb_idx] + add_v
                }
              }
            }
            if (COMPARE_MS_EC_VS_BASE && all(is.finite(gwp_v))) {
              for (q_idx in 1:3) {
                s_q_base <- stock_chunk_base[, q_idx]
                for (g_idx in 1:3) {
                  comb_idx <- (q_idx - 1L) * 3L + g_idx
                  add_v_base <- s_q_base * gwp_v[g_idx]
                  ec_combo_by_cat_base[[cat_nm]][, comb_idx] <- ec_combo_by_cat_base[[cat_nm]][, comb_idx] + add_v_base
                  ec_combo_total_base[, comb_idx] <- ec_combo_total_base[, comb_idx] + add_v_base
                }
              }
            }
            if (!is.null(MI_pred_mean_l) && !is.null(ec_mean_cat_acc)) {
              gwp_mean <- suppressWarnings(as.numeric(GWP_Boot[mat_key, "Bootstrap.Mean"]))
              if (is.finite(gwp_mean)) {
                ec_add_mean <- stock_mean_chunk * gwp_mean
                ec_mean_cat_acc[[cat_nm]][idx] <- ec_mean_cat_acc[[cat_nm]][idx] + ec_add_mean
                ec_mean_cat_acc[["EC_Total"]][idx] <- ec_mean_cat_acc[["EC_Total"]][idx] + ec_add_mean
                if (COMPARE_MS_EC_VS_BASE && !is.null(ec_base_mean_cat_acc)) {
                  ec_add_mean_base <- stock_mean_base_chunk * gwp_mean
                  ec_base_mean_cat_acc[[cat_nm]][idx] <- ec_base_mean_cat_acc[[cat_nm]][idx] + ec_add_mean_base
                  ec_base_mean_cat_acc[["EC_Total"]][idx] <- ec_base_mean_cat_acc[["EC_Total"]][idx] + ec_add_mean_base
                }
              }
            }
          } else if (mat_key %in% cols_EC_STAIC) {
            gwp_s <- static_gwp_mk[[mat_key]]
            if (is.finite(gwp_s)) {
              for (q_idx in 1:3) {
                s_q <- stock_chunk[, q_idx] * gwp_s
                comb_idx <- ((q_idx - 1L) * 3L + 1L):((q_idx - 1L) * 3L + 3L)
                ec_combo_by_cat[[cat_nm]][, comb_idx] <- ec_combo_by_cat[[cat_nm]][, comb_idx] + s_q
                ec_combo_total[, comb_idx] <- ec_combo_total[, comb_idx] + s_q
              }
            }
            if (COMPARE_MS_EC_VS_BASE && is.finite(gwp_s)) {
              for (q_idx in 1:3) {
                s_q_base <- stock_chunk_base[, q_idx] * gwp_s
                comb_idx <- ((q_idx - 1L) * 3L + 1L):((q_idx - 1L) * 3L + 3L)
                ec_combo_by_cat_base[[cat_nm]][, comb_idx] <- ec_combo_by_cat_base[[cat_nm]][, comb_idx] + s_q_base
                ec_combo_total_base[, comb_idx] <- ec_combo_total_base[, comb_idx] + s_q_base
              }
            }
            if (!is.null(MI_pred_mean_l) && !is.null(ec_mean_cat_acc) && is.finite(gwp_s)) {
              ec_add_mean <- stock_mean_chunk * gwp_s
              ec_mean_cat_acc[[cat_nm]][idx] <- ec_mean_cat_acc[[cat_nm]][idx] + ec_add_mean
              ec_mean_cat_acc[["EC_Total"]][idx] <- ec_mean_cat_acc[["EC_Total"]][idx] + ec_add_mean
              if (COMPARE_MS_EC_VS_BASE && !is.null(ec_base_mean_cat_acc)) {
                ec_add_mean_base <- stock_mean_base_chunk * gwp_s
                ec_base_mean_cat_acc[[cat_nm]][idx] <- ec_base_mean_cat_acc[[cat_nm]][idx] + ec_add_mean_base
                ec_base_mean_cat_acc[["EC_Total"]][idx] <- ec_base_mean_cat_acc[["EC_Total"]][idx] + ec_add_mean_base
              }
            }
          }
        }
      }

      if (CALC_EC) {
        for (cat_nm in cat_fullnames) {
          ec_cat_q_acc[[cat_nm]][idx, ] <- row_q3(ec_combo_by_cat[[cat_nm]])
        }
        ec_cat_q_acc[["EC_Total"]][idx, ] <- row_q3(ec_combo_total)
        if (COMPARE_MS_EC_VS_BASE) {
          for (cat_nm in cat_fullnames) {
            ec_base_cat_q_acc[[cat_nm]][idx, ] <- row_q3(ec_combo_by_cat_base[[cat_nm]])
          }
          ec_base_cat_q_acc[["EC_Total"]][idx, ] <- row_q3(ec_combo_total_base)
        }
      }

      if (SHOW_PROGRESS && (chunk_i %% 2L == 0L || chunk_i == length(chunk_starts))) {
        message(
          "[Stock/EC chunk] ", chunk_i, "/", length(chunk_starts),
          " (rows ", i1, "-", i2, ")"
        )
      }
    }

    # Release heavy per-material prediction list ASAP.
    rm(MI_pred_df_l)
    if (!is.null(MI_pred_mean_l)) rm(MI_pred_mean_l)
    gc(verbose = FALSE)

    Stock_by_category_l <- lapply(cat_fullnames, function(cat_nm) stock_cat_acc[[cat_nm]])
    names(Stock_by_category_l) <- cat_fullnames
    Stock_base_by_category_l <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      Stock_base_by_category_l <- lapply(cat_fullnames, function(cat_nm) stock_base_cat_acc[[cat_nm]])
      names(Stock_base_by_category_l) <- cat_fullnames
    }

    if (CALC_EC) {
      EC_by_category_combined2_arr <- array(
        0,
        dim = c(n_rows, length(ec_cat_names), 3),
        dimnames = list(NULL, ec_cat_names, q_names)
      )
      for (cat_nm in ec_cat_names) {
        EC_by_category_combined2_arr[, cat_nm, ] <- ec_cat_q_acc[[cat_nm]]
      }
    } else {
      EC_by_category_combined2_arr <- array(
        0,
        dim = c(n_rows, length(ec_cat_names), 3),
        dimnames = list(NULL, ec_cat_names, q_names)
      )
    }
    EC_base_by_category_combined2_arr <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      if (CALC_EC) {
        EC_base_by_category_combined2_arr <- array(
          0,
          dim = c(n_rows, length(ec_cat_names), 3),
          dimnames = list(NULL, ec_cat_names, q_names)
        )
        for (cat_nm in ec_cat_names) {
          EC_base_by_category_combined2_arr[, cat_nm, ] <- ec_base_cat_q_acc[[cat_nm]]
        }
      } else {
        EC_base_by_category_combined2_arr <- array(
          0,
          dim = c(n_rows, length(ec_cat_names), 3),
          dimnames = list(NULL, ec_cat_names, q_names)
        )
      }
    }

    EC_Residential_pred_df <- EC_by_category_combined2_arr[, "EC_Total", ]
    colnames(EC_Residential_pred_df) <- paste0("EC_GF_Resid_", q_names)
    EC_Base_Residential_pred_df <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      EC_Base_Residential_pred_df <- EC_base_by_category_combined2_arr[, "EC_Total", ]
      colnames(EC_Base_Residential_pred_df) <- paste0("EC_Base_Resid_", q_names)
    }

    Stock_by_category_arr <- abind(Stock_by_category_l, along = 1.5)
    Stock_by_category_sums <- array(
      apply(Stock_by_category_arr, c(1, 3), sum, na.rm = TRUE),
      dim = c(dim(Stock_by_category_arr)[1], 1, dim(Stock_by_category_arr)[3])
    )
    dimnames(Stock_by_category_sums)[[2]] <- "Stock_Total"
    Stock_by_category_combined <- abind(Stock_by_category_arr, Stock_by_category_sums, along = 2)

    Stock_Residential_pred_df <- apply(
      Stock_by_category_combined[, "Stock_Total", ],
      MARGIN = 1,
      FUN = function(x) quantile(x, probs = c(0.025, 0.5, 0.975))
    ) %>% t
    colnames(Stock_Residential_pred_df) <- paste0("Stock_GF_Resid_", c("lwr025", "pred", "upr975"))
    Stock_Base_Residential_pred_df <- NULL
    Stock_base_by_category_combined <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      Stock_base_by_category_arr <- abind(Stock_base_by_category_l, along = 1.5)
      Stock_base_by_category_sums <- array(
        apply(Stock_base_by_category_arr, c(1, 3), sum, na.rm = TRUE),
        dim = c(dim(Stock_base_by_category_arr)[1], 1, dim(Stock_base_by_category_arr)[3])
      )
      dimnames(Stock_base_by_category_sums)[[2]] <- "Stock_Total"
      Stock_base_by_category_combined <- abind(Stock_base_by_category_arr, Stock_base_by_category_sums, along = 2)

      Stock_Base_Residential_pred_df <- apply(
        Stock_base_by_category_combined[, "Stock_Total", ],
        MARGIN = 1,
        FUN = function(x) quantile(x, probs = c(0.025, 0.5, 0.975))
      ) %>% t
      colnames(Stock_Base_Residential_pred_df) <- paste0("Stock_Base_Resid_", c("lwr025", "pred", "upr975"))
    }

    Stock_GF_Resid_Concrete_pred <- Stock_by_category_combined[, "Concrete Material", ]
    Stock_GF_Resid_Steel_pred <- Stock_by_category_combined[, "Structural steel and bar", ]
    Stock_Base_Resid_Concrete_pred <- NULL
    Stock_Base_Resid_Steel_pred <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      Stock_Base_Resid_Concrete_pred <- Stock_base_by_category_combined[, "Concrete Material", ]
      Stock_Base_Resid_Steel_pred <- Stock_base_by_category_combined[, "Structural steel and bar", ]
    }

    EC_GF_Resid_Concrete_pred <- EC_by_category_combined2_arr[, "Concrete Material", ]
    EC_GF_Resid_Steel_pred <- EC_by_category_combined2_arr[, "Structural steel and bar", ]
    EC_Base_Resid_Concrete_pred <- NULL
    EC_Base_Resid_Steel_pred <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      EC_Base_Resid_Concrete_pred <- EC_base_by_category_combined2_arr[, "Concrete Material", ]
      EC_Base_Resid_Steel_pred <- EC_base_by_category_combined2_arr[, "Structural steel and bar", ]
    }

    colnames(Stock_GF_Resid_Concrete_pred) <- paste0("Stock_GF_Concrete_Resid_", c("lwr025", "pred", "upr975"))
    colnames(Stock_GF_Resid_Steel_pred) <- paste0("Stock_GF_Steel_Resid_", c("lwr025", "pred", "upr975"))
    colnames(EC_GF_Resid_Concrete_pred) <- paste0("EC_GF_Concrete_Resid_", c("lwr025", "pred", "upr975"))
    colnames(EC_GF_Resid_Steel_pred) <- paste0("EC_GF_Steel_Resid_", c("lwr025", "pred", "upr975"))
    if (COMPARE_MS_EC_VS_BASE) {
      colnames(Stock_Base_Resid_Concrete_pred) <- paste0("Stock_Base_Concrete_Resid_", c("lwr025", "pred", "upr975"))
      colnames(Stock_Base_Resid_Steel_pred) <- paste0("Stock_Base_Steel_Resid_", c("lwr025", "pred", "upr975"))
      colnames(EC_Base_Resid_Concrete_pred) <- paste0("EC_Base_Concrete_Resid_", c("lwr025", "pred", "upr975"))
      colnames(EC_Base_Resid_Steel_pred) <- paste0("EC_Base_Steel_Resid_", c("lwr025", "pred", "upr975"))
    }

    Stock_mean_df <- EC_mean_df <- Stock_base_mean_df <- EC_base_mean_df <- NULL
    if (!is.null(stock_mean_cat_acc)) {
      stock_total_mean <- Reduce(`+`, stock_mean_cat_acc)
      stock_conc_mean <- if ("Concrete Material" %in% names(stock_mean_cat_acc)) {
        stock_mean_cat_acc[["Concrete Material"]]
      } else rep(0, n_rows)
      stock_steel_mean <- if ("Structural steel and bar" %in% names(stock_mean_cat_acc)) {
        stock_mean_cat_acc[["Structural steel and bar"]]
      } else rep(0, n_rows)
      Stock_mean_df <- data.frame(
        Stock_GF_Resid_mean = stock_total_mean,
        Stock_GF_Concrete_Resid_mean = stock_conc_mean,
        Stock_GF_Steel_Resid_mean = stock_steel_mean,
        check.names = FALSE
      )

      if (!is.null(ec_mean_cat_acc)) {
        ec_total_mean <- ec_mean_cat_acc[["EC_Total"]]
        ec_conc_mean <- if ("Concrete Material" %in% names(ec_mean_cat_acc)) {
          ec_mean_cat_acc[["Concrete Material"]]
        } else rep(0, n_rows)
        ec_steel_mean <- if ("Structural steel and bar" %in% names(ec_mean_cat_acc)) {
          ec_mean_cat_acc[["Structural steel and bar"]]
        } else rep(0, n_rows)
        EC_mean_df <- data.frame(
          EC_GF_Resid_mean = ec_total_mean,
          EC_GF_Concrete_Resid_mean = ec_conc_mean,
          EC_GF_Steel_Resid_mean = ec_steel_mean,
          check.names = FALSE
        )
      } else {
        EC_mean_df <- data.frame(
          EC_GF_Resid_mean = rep(0, n_rows),
          EC_GF_Concrete_Resid_mean = rep(0, n_rows),
          EC_GF_Steel_Resid_mean = rep(0, n_rows),
          check.names = FALSE
        )
      }

      if (COMPARE_MS_EC_VS_BASE) {
        stock_base_total_mean <- Reduce(`+`, stock_base_mean_cat_acc)
        stock_base_conc_mean <- if ("Concrete Material" %in% names(stock_base_mean_cat_acc)) {
          stock_base_mean_cat_acc[["Concrete Material"]]
        } else rep(0, n_rows)
        stock_base_steel_mean <- if ("Structural steel and bar" %in% names(stock_base_mean_cat_acc)) {
          stock_base_mean_cat_acc[["Structural steel and bar"]]
        } else rep(0, n_rows)
        Stock_base_mean_df <- data.frame(
          Stock_Base_Resid_mean = stock_base_total_mean,
          Stock_Base_Concrete_Resid_mean = stock_base_conc_mean,
          Stock_Base_Steel_Resid_mean = stock_base_steel_mean,
          check.names = FALSE
        )

        if (!is.null(ec_base_mean_cat_acc)) {
          ec_base_total_mean <- ec_base_mean_cat_acc[["EC_Total"]]
          ec_base_conc_mean <- if ("Concrete Material" %in% names(ec_base_mean_cat_acc)) {
            ec_base_mean_cat_acc[["Concrete Material"]]
          } else rep(0, n_rows)
          ec_base_steel_mean <- if ("Structural steel and bar" %in% names(ec_base_mean_cat_acc)) {
            ec_base_mean_cat_acc[["Structural steel and bar"]]
          } else rep(0, n_rows)
          EC_base_mean_df <- data.frame(
            EC_Base_Resid_mean = ec_base_total_mean,
            EC_Base_Concrete_Resid_mean = ec_base_conc_mean,
            EC_Base_Steel_Resid_mean = ec_base_steel_mean,
            check.names = FALSE
          )
        } else {
          EC_base_mean_df <- data.frame(
            EC_Base_Resid_mean = rep(0, n_rows),
            EC_Base_Concrete_Resid_mean = rep(0, n_rows),
            EC_Base_Steel_Resid_mean = rep(0, n_rows),
            check.names = FALSE
          )
        }
      }
    }

    if (CALC_EC && isTRUE(EC_SANITY_LOG)) {
      pred_idx_sc <- if ("pred" %in% colnames(Stock_GF_Resid_Concrete_pred)) {
        which(colnames(Stock_GF_Resid_Concrete_pred) == "pred")[1]
      } else 2L
      pred_idx_ss <- if ("pred" %in% colnames(Stock_GF_Resid_Steel_pred)) {
        which(colnames(Stock_GF_Resid_Steel_pred) == "pred")[1]
      } else 2L
      pred_idx_ec <- if ("pred" %in% colnames(EC_GF_Resid_Concrete_pred)) {
        which(colnames(EC_GF_Resid_Concrete_pred) == "pred")[1]
      } else 2L
      pred_idx_es <- if ("pred" %in% colnames(EC_GF_Resid_Steel_pred)) {
        which(colnames(EC_GF_Resid_Steel_pred) == "pred")[1]
      } else 2L

      stock_conc_sum <- sum(Stock_GF_Resid_Concrete_pred[, pred_idx_sc], na.rm = TRUE)
      stock_steel_sum <- sum(Stock_GF_Resid_Steel_pred[, pred_idx_ss], na.rm = TRUE)
      ec_conc_sum <- sum(EC_GF_Resid_Concrete_pred[, pred_idx_ec], na.rm = TRUE)
      ec_steel_sum <- sum(EC_GF_Resid_Steel_pred[, pred_idx_es], na.rm = TRUE)

      ef_conc <- if (is.finite(stock_conc_sum) && stock_conc_sum > 0) ec_conc_sum / stock_conc_sum else NA_real_
      ef_steel <- if (is.finite(stock_steel_sum) && stock_steel_sum > 0) ec_steel_sum / stock_steel_sum else NA_real_

      stat_conc <- judge_range_status(ef_conc, EC_EF_CONCRETE_RANGE[1], EC_EF_CONCRETE_RANGE[2])
      stat_steel <- judge_range_status(ef_steel, EC_EF_STEEL_RANGE[1], EC_EF_STEEL_RANGE[2])
      stat_overall <- if (stat_conc == "NORMAL" && stat_steel == "NORMAL") "NORMAL" else "ABNORMAL"

      message(
        sprintf(
          "[EC sanity] %s | concrete_EF=%.6f (%s, range %.3f-%.3f) | steel_EF=%.6f (%s, range %.3f-%.3f) => %s",
          REGION_NAME,
          ef_conc, stat_conc, EC_EF_CONCRETE_RANGE[1], EC_EF_CONCRETE_RANGE[2],
          ef_steel, stat_steel, EC_EF_STEEL_RANGE[1], EC_EF_STEEL_RANGE[2],
          stat_overall
        )
      )
    }

    append_names <- unique(c(
      colnames(MI_input_tmp),
      colnames(Stock_Residential_pred_df),
      colnames(Stock_GF_Resid_Concrete_pred),
      colnames(Stock_GF_Resid_Steel_pred),
      if (!is.null(Stock_Base_Residential_pred_df)) colnames(Stock_Base_Residential_pred_df) else character(0),
      if (!is.null(Stock_Base_Resid_Concrete_pred)) colnames(Stock_Base_Resid_Concrete_pred) else character(0),
      if (!is.null(Stock_Base_Resid_Steel_pred)) colnames(Stock_Base_Resid_Steel_pred) else character(0),
      colnames(EC_Residential_pred_df),
      colnames(EC_GF_Resid_Concrete_pred),
      colnames(EC_GF_Resid_Steel_pred),
      if (!is.null(EC_Base_Residential_pred_df)) colnames(EC_Base_Residential_pred_df) else character(0),
      if (!is.null(EC_Base_Resid_Concrete_pred)) colnames(EC_Base_Resid_Concrete_pred) else character(0),
      if (!is.null(EC_Base_Resid_Steel_pred)) colnames(EC_Base_Resid_Steel_pred) else character(0),
      if (!is.null(Stock_mean_df)) colnames(Stock_mean_df) else character(0),
      if (!is.null(Stock_base_mean_df)) colnames(Stock_base_mean_df) else character(0),
      if (!is.null(EC_mean_df)) colnames(EC_mean_df) else character(0),
      if (!is.null(EC_base_mean_df)) colnames(EC_base_mean_df) else character(0),
      "ResidentialRatio", "ResidentialRatio_over", "ResidentialRatio_over_fixed"
    ))
    buildingSHP_base <- drop_existing_variants(buildingSHP, append_names)

    prepare_bind_part <- function(x, target_n) {
      if (is.null(x)) return(NULL)
      if (is.atomic(x) && is.null(dim(x))) {
        if (!length(x)) return(NULL)
        if (length(x) != target_n) {
          stop("Bind part length mismatch: expected ", target_n, ", got ", length(x))
        }
        return(x)
      }
      nr <- tryCatch(nrow(x), error = function(e) NULL)
      if (is.null(nr)) return(x)
      if (nr == 0L) return(NULL)
      if (nr != target_n) {
        stop("Bind part row mismatch: expected ", target_n, ", got ", nr)
      }
      x
    }

    bind_parts <- list(
      buildingSHP_base, MI_input_tmp,
      Stock_Residential_pred_df,
      Stock_GF_Resid_Concrete_pred, Stock_GF_Resid_Steel_pred,
      if (!is.null(Stock_Base_Residential_pred_df)) Stock_Base_Residential_pred_df else NULL,
      if (!is.null(Stock_Base_Resid_Concrete_pred)) Stock_Base_Resid_Concrete_pred else NULL,
      if (!is.null(Stock_Base_Resid_Steel_pred)) Stock_Base_Resid_Steel_pred else NULL,
      EC_Residential_pred_df,
      EC_GF_Resid_Concrete_pred, EC_GF_Resid_Steel_pred,
      if (!is.null(EC_Base_Residential_pred_df)) EC_Base_Residential_pred_df else NULL,
      if (!is.null(EC_Base_Resid_Concrete_pred)) EC_Base_Resid_Concrete_pred else NULL,
      if (!is.null(EC_Base_Resid_Steel_pred)) EC_Base_Resid_Steel_pred else NULL,
      if (!is.null(Stock_mean_df)) Stock_mean_df else NULL,
      if (!is.null(Stock_base_mean_df)) Stock_base_mean_df else NULL,
      if (!is.null(EC_mean_df)) EC_mean_df else NULL,
      if (!is.null(EC_base_mean_df)) EC_base_mean_df else NULL,
      data.frame(ResidentialRatio = ResidentialRatio),
      data.frame(ResidentialRatio_over = ResidentialRatio_over),
      data.frame(ResidentialRatio_over_fixed = ResidentialRatio_over_fixed)
    )
    bind_parts <- lapply(bind_parts, prepare_bind_part, target_n = nrow(buildingSHP_base))
    bind_parts <- Filter(Negate(is.null), bind_parts)
    buildingSHP_out <- do.call(cbind, bind_parts)

    saveRDS(Stock_by_category_combined, paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v", VER, "_Stock.Rds"))
    saveRDS(EC_by_category_combined2_arr, paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v", VER, "_EC.Rds"))
    if (COMPARE_MS_EC_VS_BASE) {
      saveRDS(Stock_base_by_category_combined, paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v", VER, "_Stock_base.Rds"))
      saveRDS(EC_base_by_category_combined2_arr, paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v", VER, "_EC_base.Rds"))
    }

    atomic_write_sf(buildingSHP_out, get_building_gpkg(REGION_NAME))

    if (SHOW_PROGRESS) {
      setTxtProgressBar(pb_mi, mi_i)
    }
  }

  if (SHOW_PROGRESS) {
    close(pb_mi)
  }
  if (use_parallel_mi_pred && exists("cl_mi_pred")) {
    parallel::stopCluster(cl_mi_pred)
    foreach::registerDoSEQ()
  }
}

# ---------------------------
# StockSocialData aggregation
# ---------------------------

SGG_NAMES <- paste(L3_GRDP_sf$Province, L3_GRDP_sf$Sigungu)
SGG_CODE <- L3_GRDP_sf$SIG_CD_GRDP
TARGET_SGG_CODES <- unique(as.integer(SGG_CODE))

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

STOCK_SGG_CAL <- TRUE

if (STOCK_SGG_CAL) {
  get_optional_numeric <- function(df, col_name, default = NA_real_) {
    if (!(col_name %in% colnames(df))) return(rep(default, nrow(df)))
    nm <- col_name
    suppressWarnings(as.numeric(df[[nm]]))
  }
  sum_optional <- function(x) {
    if (length(x) == 0 || all(is.na(x))) return(NA_real_)
    sum(x, na.rm = TRUE)
  }
  stock_metric_cols <- c(
    "TotalVol_base", "TotalVol_gf", "TotalNetArea_base", "TotalNetArea_gf", "ResidNetArea_base",
    "ResidNetArea_base_over", "ResidNetArea_gf", "ResidNetArea_gf_over", "ResidNetArea_gf_MARTYN",
    "MART_NetArea_Gov", "MART_NetArea_InclExtra",
    "Concrete_gf", "Steel_gf", "EC_Concrete_gf", "EC_Steel_gf",
    "Concrete_gf_mean", "Steel_gf_mean", "EC_Concrete_gf_mean", "EC_Steel_gf_mean"
  )
  if (COMPARE_MS_EC_VS_BASE) {
    stock_metric_cols <- c(
      stock_metric_cols,
      "Concrete_base", "Steel_base", "EC_Concrete_base", "EC_Steel_base",
      "Concrete_base_mean", "Steel_base_mean", "EC_Concrete_base_mean", "EC_Steel_base_mean"
    )
  }
  stock_fixed_cols <- c(stock_metric_cols, "N_Building")
  stock_summary_colnames <- c(
    stock_fixed_cols,
    paste0("Concrete_gf_", ARCHETYPE_long_v),
    paste0("Steel_gf_", ARCHETYPE_long_v),
    paste0("Area_base_", ARCHETYPE_long_v),
    paste0("Area_gf_", ARCHETYPE_long_v),
    "TotalFootprintArea_GIS_MART", "TotalPolygonArea"
  )

  stock_region_idx <- resolve_region_indices(
    base_idx = seq_along(PROVINCE_NAME),
    region_names = PROVINCE_NAME,
    start_region = START_REGION,
    only_region = ONLY_REGION
  )
  print_region_filter("STOCK_SGG_CAL", stock_region_idx, PROVINCE_NAME)
  use_parallel_stock <- isTRUE(USE_MULTIPROCESS_STOCK) && N_WORKERS_STOCK > 1L
  stock_worker_n <- min(as.integer(N_WORKERS_STOCK), length(stock_region_idx))
  stock_opts <- list()

  if (use_parallel_stock) {
    cl_stock <- parallel::makeCluster(stock_worker_n)
    doSNOW::registerDoSNOW(cl_stock)
    if (SHOW_PROGRESS) {
      pb_stock <- txtProgressBar(min = 0, max = length(stock_region_idx), style = 3)
      progress_stock <- function(n) setTxtProgressBar(pb_stock, n)
      stock_opts <- list(progress = progress_stock)
    }
    message("STOCK_SGG_CAL multiprocessing: ", stock_worker_n, " workers")
  } else {
    foreach::registerDoSEQ()
    message("STOCK_SGG_CAL single-process mode")
  }

  process_stock_region <- function(r_idx) {
    province_code_tmp <- PROVINCE_CODE[r_idx]
    REGION_NAME <- PROVINCE_NAME[r_idx]
    print(REGION_NAME)

    buildingSHP <- read_sf(get_building_gpkg(REGION_NAME))
    buildingSHP <- buildingSHP[!st_is_empty(buildingSHP), ]
    buildingSHP$Stock_GF_Concrete_Resid_mean <- get_optional_numeric(buildingSHP, "Stock_GF_Concrete_Resid_mean")
    buildingSHP$Stock_GF_Steel_Resid_mean <- get_optional_numeric(buildingSHP, "Stock_GF_Steel_Resid_mean")
    buildingSHP$EC_GF_Concrete_Resid_mean <- get_optional_numeric(buildingSHP, "EC_GF_Concrete_Resid_mean")
    buildingSHP$EC_GF_Steel_Resid_mean <- get_optional_numeric(buildingSHP, "EC_GF_Steel_Resid_mean")
    if (COMPARE_MS_EC_VS_BASE) {
      buildingSHP$Stock_Base_Concrete_Resid_pred <- get_optional_numeric(buildingSHP, "Stock_Base_Concrete_Resid_pred")
      buildingSHP$Stock_Base_Steel_Resid_pred <- get_optional_numeric(buildingSHP, "Stock_Base_Steel_Resid_pred")
      buildingSHP$EC_Base_Concrete_Resid_pred <- get_optional_numeric(buildingSHP, "EC_Base_Concrete_Resid_pred")
      buildingSHP$EC_Base_Steel_Resid_pred <- get_optional_numeric(buildingSHP, "EC_Base_Steel_Resid_pred")
      buildingSHP$Stock_Base_Concrete_Resid_mean <- get_optional_numeric(buildingSHP, "Stock_Base_Concrete_Resid_mean")
      buildingSHP$Stock_Base_Steel_Resid_mean <- get_optional_numeric(buildingSHP, "Stock_Base_Steel_Resid_mean")
      buildingSHP$EC_Base_Concrete_Resid_mean <- get_optional_numeric(buildingSHP, "EC_Base_Concrete_Resid_mean")
      buildingSHP$EC_Base_Steel_Resid_mean <- get_optional_numeric(buildingSHP, "EC_Base_Steel_Resid_mean")
    }

    mart_fullinfo_region_df <- mart_fullinfo_df[mart_title_sido_v %in% province_code_tmp, ]

    SF_Extra_Title_YN <- str_starts(buildingSHP$BDTYP_CD, pattern = "01")
    MF_Extra_Title_YN <- str_starts(buildingSHP$BDTYP_CD, pattern = "02")
    Resid_Title_InclAdditional_YN <- SF_Extra_Title_YN | MF_Extra_Title_YN

    MART_Resid_Title_YN <- as.numeric(mart_fullinfo_region_df$주_용도_코드) %in% Res_Standard
    MART_SF_Title_InclExtra_YN <- str_starts(mart_fullinfo_region_df$주_용도_코드, pattern = "01")
    MART_MF_Title_InclExtra_YN <- str_starts(mart_fullinfo_region_df$주_용도_코드, pattern = "02")
    MART_Resid_Title_InclExtra_YN <- MART_SF_Title_InclExtra_YN | MART_MF_Title_InclExtra_YN
    MART_SGG_Code <- vapply(
      mart_fullinfo_region_df$시군구_코드,
      harmonize_mart_sig_code,
      integer(1),
      target_codes = TARGET_SGG_CODES
    )

    MART_NetArea_Gov <- as.numeric(mart_fullinfo_region_df[MART_Resid_Title_YN, ]$`연면적(㎡)`) %>% sum(na.rm = TRUE)
    MART_NetArea_InclExtra <- as.numeric(mart_fullinfo_region_df[MART_Resid_Title_InclExtra_YN, ]$`연면적(㎡)`) %>% sum(na.rm = TRUE)

    SGG_reg_idxs <- which(str_starts(SGG_CODE, as.character(province_code_tmp)))
    L3_region_sf <- L3_GRDP_sf[SGG_reg_idxs, ] %>% st_transform(crs = st_crs(buildingSHP))
    print(SGG_NAMES[SGG_reg_idxs])

    Stock_L3_l <- foreach(SGG_idx = SGG_reg_idxs) %do% {

      SGG_code_tmp <- SGG_CODE[SGG_idx]
      SGG_sf <- L3_region_sf[L3_region_sf$SIG_CD_GRDP == SGG_code_tmp, ]

      SGG_NAME <- SGG_NAMES[SGG_idx]
      print(SGG_NAME)

      MART_SGG_idx <- which(MART_SGG_Code == SGG_code_tmp)
      MART_SGG_Gov <- sum(
        suppressWarnings(as.numeric(mart_fullinfo_region_df$`연면적(㎡)`[MART_SGG_idx[MART_Resid_Title_YN[MART_SGG_idx]]])),
        na.rm = TRUE
      )
      MART_SGG_InclExtra <- sum(
        suppressWarnings(as.numeric(mart_fullinfo_region_df$`연면적(㎡)`[MART_SGG_idx[MART_Resid_Title_InclExtra_YN[MART_SGG_idx]]])),
        na.rm = TRUE
      )

      buildingSHP_L3 <- intersect_sgg_subset(buildingSHP, SGG_sf)
      if (nrow(buildingSHP_L3) == 0) {
        empty_type <- numeric(length(ARCHETYPE_v) + 1)
        names(empty_type) <- c(ARCHETYPE_v, "NonResidential")
        empty_fixed <- setNames(rep(0, length(stock_fixed_cols)), stock_fixed_cols)
        mean_cols_na <- c(
          "Concrete_gf_mean", "Steel_gf_mean", "EC_Concrete_gf_mean", "EC_Steel_gf_mean",
          "Concrete_base_mean", "Steel_base_mean", "EC_Concrete_base_mean", "EC_Steel_base_mean"
        )
        mean_cols_na <- intersect(mean_cols_na, names(empty_fixed))
        empty_fixed[mean_cols_na] <- NA_real_
        return(c(
          unname(empty_fixed),
          empty_type, empty_type, empty_type, empty_type,
          0, 0
        ))
      }

      L3_TotalVol_base <- sum(buildingSHP_L3$HEIGHT_TOP * buildingSHP_L3$AREA_MART_FOOTPRINT, na.rm = TRUE)

      L3_Height_best <- buildingSHP_L3$HEIGHT_GAPFILLED
      L3_Height_best[is.na(L3_Height_best)] <- buildingSHP_L3$Height_BHE[is.na(L3_Height_best)]

      L3_footprint_m1 <- lm(AREA_MART_FOOTPRINT ~ AREA_POLY, data = buildingSHP_L3)
      L3_Area_pred <- predict(L3_footprint_m1, newdata = buildingSHP_L3)

      L3_Area_best <- buildingSHP_L3$AREA_MART_FOOTPRINT
      L3_Area_best[is.na(L3_Area_best)] <- L3_Area_pred[is.na(L3_Area_best)]

      L3_TotalVol_GF <- sum(L3_Height_best * L3_Area_best, na.rm = TRUE)

      L3_TotalNetArea_MART <- buildingSHP_L3$연면적... %>% as.numeric()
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

      L3_GF_Stock_Resid_Concrete <- buildingSHP_L3$Stock_GF_Concrete_Resid_pred
      L3_GF_Stock_Resid_Steel <- buildingSHP_L3$Stock_GF_Steel_Resid_pred

      L3_Resid_Concrete_GF <- sum(L3_GF_Stock_Resid_Concrete, na.rm = TRUE)
      L3_Resid_Steel_GF <- sum(L3_GF_Stock_Resid_Steel, na.rm = TRUE)

      L3_Resid_Carbon_Concrete_GF <- sum(buildingSHP_L3$EC_GF_Concrete_Resid_pred, na.rm = TRUE)
      L3_Resid_Carbon_Steel_GF <- sum(buildingSHP_L3$EC_GF_Steel_Resid_pred, na.rm = TRUE)

      L3_Resid_Concrete_GF_mean <- sum_optional(buildingSHP_L3$Stock_GF_Concrete_Resid_mean)
      L3_Resid_Steel_GF_mean <- sum_optional(buildingSHP_L3$Stock_GF_Steel_Resid_mean)
      L3_Resid_Carbon_Concrete_GF_mean <- sum_optional(buildingSHP_L3$EC_GF_Concrete_Resid_mean)
      L3_Resid_Carbon_Steel_GF_mean <- sum_optional(buildingSHP_L3$EC_GF_Steel_Resid_mean)
      L3_Resid_Concrete_base <- L3_Resid_Steel_base <- NA_real_
      L3_Resid_Carbon_Concrete_base <- L3_Resid_Carbon_Steel_base <- NA_real_
      L3_Resid_Concrete_base_mean <- L3_Resid_Steel_base_mean <- NA_real_
      L3_Resid_Carbon_Concrete_base_mean <- L3_Resid_Carbon_Steel_base_mean <- NA_real_
      if (COMPARE_MS_EC_VS_BASE) {
        L3_Resid_Concrete_base <- sum_optional(buildingSHP_L3$Stock_Base_Concrete_Resid_pred)
        L3_Resid_Steel_base <- sum_optional(buildingSHP_L3$Stock_Base_Steel_Resid_pred)
        L3_Resid_Carbon_Concrete_base <- sum_optional(buildingSHP_L3$EC_Base_Concrete_Resid_pred)
        L3_Resid_Carbon_Steel_base <- sum_optional(buildingSHP_L3$EC_Base_Steel_Resid_pred)
        L3_Resid_Concrete_base_mean <- sum_optional(buildingSHP_L3$Stock_Base_Concrete_Resid_mean)
        L3_Resid_Steel_base_mean <- sum_optional(buildingSHP_L3$Stock_Base_Steel_Resid_mean)
        L3_Resid_Carbon_Concrete_base_mean <- sum_optional(buildingSHP_L3$EC_Base_Concrete_Resid_mean)
        L3_Resid_Carbon_Steel_base_mean <- sum_optional(buildingSHP_L3$EC_Base_Steel_Resid_mean)
      }

      L3_n_shp <- nrow(buildingSHP_L3)
      L3_AREA_POLY <- as.numeric(buildingSHP_L3$AREA_POLY) %>% sum(na.rm = TRUE)
      L3_AREA_MART_FOOTPRINT_SPATIAL <- as.numeric(buildingSHP_L3$AREA_MART_FOOTPRINT) %>% sum(na.rm = TRUE)

      fixed_vals <- c(
        L3_TotalVol_base, L3_TotalVol_GF, L3_TotalNetArea_base, L3_TotalNetArea_GF,
        L3_GIS_ResidNetArea_base, L3_GIS_ResidNetArea_base_over, L3_GIS_ResidNetArea_GF,
        L3_GIS_ResidNetArea_GF_over, L3_GIS_ResidNetArea_GF_MARTYN,
        MART_SGG_Gov, MART_SGG_InclExtra,
        L3_Resid_Concrete_GF, L3_Resid_Steel_GF, L3_Resid_Carbon_Concrete_GF,
        L3_Resid_Carbon_Steel_GF,
        L3_Resid_Concrete_GF_mean, L3_Resid_Steel_GF_mean,
        L3_Resid_Carbon_Concrete_GF_mean, L3_Resid_Carbon_Steel_GF_mean
      )
      if (COMPARE_MS_EC_VS_BASE) {
        fixed_vals <- c(
          fixed_vals,
          L3_Resid_Concrete_base, L3_Resid_Steel_base,
          L3_Resid_Carbon_Concrete_base, L3_Resid_Carbon_Steel_base,
          L3_Resid_Concrete_base_mean, L3_Resid_Steel_base_mean,
          L3_Resid_Carbon_Concrete_base_mean, L3_Resid_Carbon_Steel_base_mean
        )
      }
      fixed_vals <- c(fixed_vals, L3_n_shp)

      return(c(
        fixed_vals,
        L3_conc_avg_type, L3_steel_avg_type,
        L3_area_baseline_type, L3_area_gf_type,
        L3_AREA_MART_FOOTPRINT_SPATIAL, L3_AREA_POLY
      ))
    }

    Stock_L3_df <- do.call(rbind, Stock_L3_l) %>% data.frame
    colnames(Stock_L3_df) <- stock_summary_colnames

    Stock_L3_sf <- cbind(L3_GRDP_sf[SGG_reg_idxs, ], Stock_L3_df)
    atomic_write_sf(Stock_L3_sf, paste0(path_out, "StockSocialData_", REGION_NAME, "_", VER, ".gpkg"))
    Stock_L3_sf$geom <- NULL
    atomic_write_xlsx(Stock_L3_sf, paste0(path_out, "StockSocialData_", REGION_NAME, "_", VER, ".xlsx"))
    invisible(TRUE)
  }

  if (use_parallel_stock) {
    Stock_region_l <- foreach(
      r_idx = stock_region_idx,
      .inorder = FALSE,
      .packages = c("sf", "dplyr", "stringr", "data.table", "abind", "openxlsx", "stats"),
      .options.snow = stock_opts
    ) %dopar% {
      process_stock_region(r_idx)
    }
  } else {
    if (SHOW_PROGRESS) {
      pb_stock <- txtProgressBar(min = 0, max = length(stock_region_idx), style = 3)
    }
    Stock_region_l <- vector("list", length(stock_region_idx))
    for (i in seq_along(stock_region_idx)) {
      Stock_region_l[[i]] <- process_stock_region(stock_region_idx[i])
      if (SHOW_PROGRESS) setTxtProgressBar(pb_stock, i)
    }
  }

  if (SHOW_PROGRESS && exists("pb_stock")) {
    close(pb_stock)
  }
  if (use_parallel_stock && exists("cl_stock")) {
    parallel::stopCluster(cl_stock)
    foreach::registerDoSEQ()
  }
}

# National aggregation
L3_xls_names <- paste0(path_out, "StockSocialData_", PROVINCE_NAME, "_", VER, ".xlsx")
L3_xls_paths <- path.expand(L3_xls_names)
L3_xls_paths <- L3_xls_paths[file.exists(L3_xls_paths)]
if (length(L3_xls_paths) == 0) {
  stop("No StockSocialData provincial xlsx files found for national aggregation.")
}
L3_xls_l <- lapply(L3_xls_paths, FUN = function(x) readxl::read_xlsx(x, sheet = 1))
Stock_L3_all_df <- bind_rows(L3_xls_l)

L3_GRDP_sf2 <- left_join(L3_GRDP_sf, Stock_L3_all_df[, -c(2:10)], by = "SIG_CD_GRDP")
L3_GRDP_sf2$Area_Km2 <- st_area(L3_GRDP_sf) / 1E6

atomic_write_sf(L3_GRDP_sf2, paste0(path_out, "StockSocialData_Korea", VER, ".gpkg"))
L3_GRDP_sf2$geom <- NULL
atomic_write_xlsx(L3_GRDP_sf2, paste0(path_out, "StockSocialData_Korea", VER, ".xlsx"))
