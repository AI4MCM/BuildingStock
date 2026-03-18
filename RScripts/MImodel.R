#!/usr/bin/env Rscript
# ===== Non-residential MI model training (ALL materials, with AIC-based formula selection) =====
# - Input:  /Users/parkseongjun/BDMI/R/data/nonres_MI_250812.xlsx (sheet: MI_Kim2022)
# - Target: Avg_MI_Kg_m2 (F column)
# - Models: Per-material linear models; candidates = {Use*Structure, Use+Structure, Use, Structure, 1}
# - Saves:  /Users/parkseongjun/BDMI/R/data/MI_nonres_models_all.rds
#           /Users/parkseongjun/BDMI/R/data/mi_models/MI_<Material>.rds
#           /Users/parkseongjun/BDMI/R/data/MI_model_selection_summary.csv

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readxl)
  library(stringr)
})

# ---------- Paths ----------
# path_info  <- "/Users/parkseongjun/BDMI/R/data"
path_info  <- "/Users/parkseongjun/BDMI/R/data"

xlsx_path  <- file.path(path_info, "nonres_MI_250812.xlsx")
sheet_name <- "MI_Kim2022"

# ---------- Helpers ----------
normalize_hyphen <- function(x) {
  # replace any Unicode dashes/minus with ASCII '-'
  str_replace_all(x, "[\u2010\u2011\u2012\u2013\u2014\u2212]", "-")
}

normalize_spaces <- function(x) {
  # NBSP(U+00A0), Figure Space(U+2007), Narrow NBSP(U+202F) → 일반 공백으로 치환
  x <- gsub("[\u00A0\u2007\u202F]", " ", x, useBytes = FALSE)
  # 연속 공백 접기
  x <- gsub("[[:space:]]+", " ", x, perl = TRUE)
  trimws(x)
}

to_numeric <- function(x) {
  if (is.numeric(x)) return(x)
  x <- as.character(x)
  x <- normalize_spaces(x)
  x <- gsub(",", "", x)                  # thousands
  x <- gsub("±.*$", "", x)               # ± trailing
  x <- gsub("\\(.*?\\)", "", x)          # parentheses
  x <- gsub("[^0-9eE.+\\-]", "", x)      # keep digits/signs/dot/exp
  suppressWarnings(as.numeric(x))
}

# unify Use labels (robust to minor variants)
unify_mi_use_label_excel <- function(x) {
  y  <- normalize_spaces(as.character(x))
  yl <- tolower(y)
  dplyr::case_when(
    yl %in% c("business building","office buildings","office building") ~ "Business Building",
    yl %in% c("retail","retail facilities","retail facility","retail building") ~ "Retail",
    yl %in% c("school facility","educational facilities","education") ~ "School Facility",
    yl %in% c("general building","general buildings") ~ "General Building",
    yl %in% c("knowledge industry center","kic") ~ "Knowledge Industry Center",
    yl %in% c("accommodation","hotel","lodging") ~ "Accommodation",
    TRUE ~ y
  )
}

# unify Structure to exactly {RC, RC and Steel, SRC}
unify_structure_excel <- function(x) {
  s <- normalize_spaces(as.character(x))
  s <- normalize_hyphen(s)
  u <- toupper(s)
  out <- ifelse(u %in% c("RC","REINFORCED CONCRETE"), "RC", NA_character_)
  out <- ifelse(u %in% c("SRC","STEEL REINFORCED CONCRETE"), "SRC", out)
  out <- ifelse(u %in% c("RC+S","RC + S","RC&S","RC & S","RC AND STEEL","RC AND S","RC+STEEL","RC + STEEL"),
                "RC and Steel", out)
  out <- ifelse(s == "RC and Steel", "RC and Steel", out)
  out
}

# unify Material labels (case/space/hyphen/NBSP variants)
unify_material_label <- function(x) {
  s <- normalize_spaces(as.character(x))
  s <- normalize_hyphen(s)
  key <- tolower(gsub("[-_[:space:]]", "", s))
  canon <- c(
    "aggregate"      = "Aggregate",
    "brick"          = "Brick",
    "cement"         = "Cement",
    "glass"          = "Glass",
    "gypsumboard"    = "Gypsum board",   # unify Gypsum Board/board
    "hbeam"          = "H-beam",
    "insulation"     = "Insulation",
    "paint"          = "Paint",
    "reinforcingbar" = "Reinforcing bar",
    "remicon"        = "Remicon",
    "steel"          = "Steel",
    "stone"          = "Stone",
    "tile"           = "Tile",
    "wood"           = "Wood"
  )
  out <- unname(canon[key])
  out[is.na(out)] <- s[is.na(out)]
  out
}

# safely fit a model; return list(model, aic, formula_chr)
safe_fit <- function(formula, data) {
  res <- tryCatch({
    m <- suppressWarnings(lm(formula, data = data))
    a <- suppressWarnings(AIC(m))
    ok <- is.finite(a) && stats::df.residual(m) > 0 && all(is.finite(coef(m)))
    if (!ok) return(NULL)
    list(model = m, aic = a, formula_chr = paste(deparse(formula), collapse = ""))
  }, error = function(e) NULL)
  res
}

# choose the simplest valid model within ΔAIC <= 2 of the best AIC
choose_model <- function(df) {
  df <- df %>% filter(is.finite(MI)) %>%
    mutate(
      Use = factor(Use),
      Structure = factor(Structure, levels = c("RC","RC and Steel","SRC"))
    )
  if (nrow(df) < 2) return(NULL)

  candidates <- list(
    MI ~ Use * Structure,
    MI ~ Use + Structure,
    MI ~ Use,
    MI ~ Structure,
    MI ~ 1
  )

  fits <- lapply(candidates, safe_fit, data = df)
  fits <- fits[!vapply(fits, is.null, logical(1))]
  if (length(fits) == 0) return(NULL)

  aics <- vapply(fits, function(z) z$aic, numeric(1))
  best <- min(aics)
  keep <- which(aics <= best + 2)
  chosen_idx <- keep[which.max(keep)]  # prefer simpler among near-best
  fits[[chosen_idx]]
}

# ---------- Training (ALL materials) ----------
train_nonres_mi_models_all <- function(
  xlsx = xlsx_path,
  sheet = sheet_name,
  response_col = "Avg_MI_Kg_m2",
  aggregate_fun = c("mean","median"),
  save_per_material = TRUE
) {
  aggregate_fun <- match.arg(aggregate_fun)
  if (!file.exists(xlsx)) stop("엑셀을 찾을 수 없음: ", xlsx)

  raw <- read_xlsx(xlsx, sheet = sheet)

  req_cols <- c("Use","Structure","Material_Eng", response_col)
  miss <- setdiff(req_cols, names(raw))
  if (length(miss) > 0) stop("필수 컬럼 없음: ", paste(miss, collapse = ", "))

  # normalize labels and target
  df <- raw %>%
    mutate(
      Use          = unify_mi_use_label_excel(Use),
      Material_Eng = unify_material_label(Material_Eng),
      Structure    = unify_structure_excel(Structure),
      MI           = to_numeric(.data[[response_col]])
    )

  # Non-residential filter if a flag exists
  res_col <- intersect(c("ResidentialYN","ResYN","Residential"), names(df))
  if (length(res_col) > 0) {
    df <- df %>% filter(.data[[res_col[1]]] %in% c("Non-residential","Nonresidential","Non-res"))
  }

  # drop invalid rows and fix factor levels
  df <- df %>%
    filter(!is.na(Use), !is.na(Structure), !is.na(Material_Eng)) %>%
    mutate(Structure = factor(Structure, levels = c("RC","RC and Steel","SRC")))

  if (nrow(df) == 0) stop("유효 행이 없음")

  # aggregate duplicates per (Use, Structure, Material_Eng)
  agg_fun <- if (aggregate_fun == "median") stats::median else mean
  dup_stat <- df %>%
    summarise(n = dplyr::n(), .by = c(Use, Structure, Material_Eng)) %>%
    filter(n > 1L)
  if (nrow(dup_stat) > 0) {
    message("중복 조합 ", nrow(dup_stat), "건 발견 → ", aggregate_fun, "로 집계")
  }

  df_agg <- df %>%
    summarise(MI = agg_fun(MI, na.rm = TRUE), .by = c(Use, Structure, Material_Eng)) %>%
    filter(is.finite(MI))

  # materials
  materials <- sort(unique(df_agg$Material_Eng))

  # fit per material
  models <- list()
  selection_rows <- list()

  for (mat in materials) {
    dat_m <- df_agg %>% filter(Material_Eng == mat)
    fit <- choose_model(dat_m)
    if (is.null(fit)) {
      message("스킵(표본/자유도 부족): ", mat)
      next
    }
    models[[mat]] <- fit$model
    selection_rows[[length(selection_rows) + 1]] <- data.frame(
      Material_Eng = mat,
      n        = nrow(dat_m),
      formula  = fit$formula_chr,
      AIC      = fit$aic,
      stringsAsFactors = FALSE
    )
  }

  if (length(models) == 0) stop("적합된 모델이 없음")

  # save outputs
  dir.create(path_info, showWarnings = FALSE, recursive = TRUE)
  out_list_path <- file.path(path_info, "MI_nonres_models_all.rds")
  saveRDS(models, out_list_path)

  sel_df <- dplyr::bind_rows(selection_rows) %>% arrange(Material_Eng)
  write.csv(sel_df, file.path(path_info, "MI_model_selection_summary.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")

  if (save_per_material) {
    subdir <- file.path(path_info, "mi_models")
    dir.create(subdir, showWarnings = FALSE, recursive = TRUE)
    for (nm in names(models)) {
      safe_name <- gsub("[^A-Za-z0-9._-]", "_", nm)
      saveRDS(models[[nm]], file.path(subdir, paste0("MI_", safe_name, ".rds")))
    }
  }

  message("총 재료 수: ", length(models),
          "  | 모델 리스트: ", out_list_path,
          "  | 선택요약 CSV: ", file.path(path_info, "MI_model_selection_summary.csv"))

  print(sel_df)

  invisible(list(models = models, selection = sel_df))
}

# ---------- Prediction helper ----------
# newdata: data.frame(Use = ..., Structure = ...), Structure ∈ {RC, RC and Steel, SRC}
# return: original columns + per-material MI columns (+ optional Steel_Total)
predict_all_materials <- function(models, newdata, include_steel_total = FALSE) {
  nd <- newdata %>%
    mutate(
      Use = unify_mi_use_label_excel(Use),
      Structure = unify_structure_excel(Structure)
    )
  nd$Structure <- factor(nd$Structure, levels = c("RC","RC and Steel","SRC"))
  stopifnot(all(c("Use","Structure") %in% names(nd)))

  preds_list <- list()
  for (mat in names(models)) {
    m <- models[[mat]]
    # align factor levels using training data stored in lm$model
    if (!is.null(m$model) && "Use" %in% names(m$model)) {
      nd$Use <- factor(nd$Use, levels = levels(m$model$Use))
    } else {
      nd$Use <- factor(nd$Use)
    }
    if (!is.null(m$model) && "Structure" %in% names(m$model)) {
      nd$Structure <- factor(nd$Structure, levels = levels(m$model$Structure))
    }
    p <- tryCatch({
      as.numeric(predict(m, newdata = nd))
    }, error = function(e) rep(NA_real_, nrow(nd)))
    col_name <- paste0("MI__", gsub("[^A-Za-z0-9._-]", "_", mat))
    preds_list[[col_name]] <- p
  }
  out <- cbind(nd, as.data.frame(preds_list, check.names = FALSE))

  if (include_steel_total) {
    has_hb    <- grep("^MI__H[-_]?beam$", names(out), ignore.case = TRUE, value = TRUE)
    has_rebar <- grep("^MI__Reinforcing[_ ]?bar$", names(out), ignore.case = TRUE, value = TRUE)
    st <- rep(NA_real_, nrow(out))
    if (length(has_hb) == 1L && length(has_rebar) == 1L) {
      st <- rowSums(cbind(out[[has_hb]], out[[has_rebar]]), na.rm = TRUE)
      all_na <- is.na(out[[has_hb]]) & is.na(out[[has_rebar]])
      st[all_na] <- NA_real_
    }
    out$MI__Steel_Total <- st
  }
  out
}

# ---------- Run ----------
res <- train_nonres_mi_models_all()

# Example prediction (uncomment to test quickly)
# models <- readRDS(file.path(path_info, "MI_nonres_models_all.rds"))
# newdata <- data.frame(
#   Use = c("Business Building","General Building","Retail","School Facility","Knowledge Industry Center","Accommodation"),
#   Structure = c("RC","RC and Steel","RC","SRC","RC and Steel","SRC"),
#   stringsAsFactors = FALSE
# )
# pred <- predict_all_materials(models, newdata, include_steel_total = TRUE)
# print(head(pred))