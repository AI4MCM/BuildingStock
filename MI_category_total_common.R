MI_CATEGORY_MODEL_SCHEMA <- "mi-category-total-conditional-mean-v1"
MI_CATEGORY_NAMES <- c(
  concrete = "Concrete Material",
  steel = "Structural steel and bar"
)
MI_CATEGORY_REPRESENTATIVE_MATERIAL <- c(
  "Concrete Material" = "Concrete Strength, 30MPa",
  "Structural steel and bar" = "Deformed rebar"
)

first_finite_number <- function(x, default = NA_real_) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x)) x[[1L]] else default
}

normalize_epd_material_name <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("Cement", "Cement.general")] <- "Cement (general)"
  x[x == "18MPa"] <- "Concrete Strength, 18MPa"
  x[x == "21MPa"] <- "Concrete Strength, 21MPa"
  x[x == "24MPa"] <- "Concrete Strength, 24MPa"
  x[x == "27MPa"] <- "Concrete Strength, 27MPa"
  x[x == "30MPa"] <- "Concrete Strength, 30MPa"
  x[x == "40MPa"] <- "Concrete Strength, 40MPa"
  x
}

load_unit_per_kg <- function(path) {
  if (!file.exists(path)) stop("Missing conversion workbook: ", path)
  sheets <- readxl::excel_sheets(path)
  sheet <- if ("conversion" %in% sheets) "conversion" else sheets[[1L]]
  conversion <- as.data.frame(readxl::read_xlsx(path, sheet = sheet), check.names = FALSE)
  normalized <- gsub("[^a-z0-9]+", "_", tolower(names(conversion)))
  material_col <- grep("material", normalized)[1L]
  unit_per_kg_col <- grep("unit_per_kg|unit.*per.*kg", normalized)[1L]
  kg_per_unit_col <- grep("kg_per_unit|kg.*per.*unit", normalized)[1L]
  if (is.na(material_col)) stop("Conversion workbook has no Material column: ", path)
  if (is.na(unit_per_kg_col) && is.na(kg_per_unit_col)) {
    stop("Conversion workbook needs unit_per_kg or kg_per_unit: ", path)
  }
  material <- trimws(as.character(conversion[[material_col]]))
  value <- if (!is.na(unit_per_kg_col)) {
    suppressWarnings(as.numeric(conversion[[unit_per_kg_col]]))
  } else {
    1 / suppressWarnings(as.numeric(conversion[[kg_per_unit_col]]))
  }
  names(value) <- make.names(material)
  if (any(!is.finite(value) | value <= 0)) stop("Invalid unit conversion factors in: ", path)
  value
}

back_transform_component_response <- function(model) {
  if (!inherits(model, "lm") || is.null(model$model)) stop("Expected an lm with a model frame")
  eps <- first_finite_number(attr(model, "log_eps"), 1e-6)
  value <- exp(suppressWarnings(as.numeric(model$model[[1L]]))) - eps
  value[!is.finite(value) | value < 0] <- 0
  value
}

load_component_training <- function(component_model_path,
                                    classification_path,
                                    conversion_path,
                                    supplementary_path = NULL) {
  component_models <- readRDS(component_model_path)
  if (!is.list(component_models) || !length(component_models) ||
      !all(vapply(component_models, inherits, logical(1), what = "lm"))) {
    stop("Expected a non-empty list of lm component models: ", component_model_path)
  }

  model_frame <- component_models[[1L]]$model[, c(
    "Method", "AreaPerHouse", "Ground.Floor", "Construction.Year"
  )]
  method_levels <- levels(component_models[[1L]]$model$Method)
  model_frame$Method <- factor(as.character(model_frame$Method), levels = method_levels)

  for (material in names(component_models)) {
    frame_i <- component_models[[material]]$model[, c(
      "Method", "AreaPerHouse", "Ground.Floor", "Construction.Year"
    )]
    if (!isTRUE(all.equal(as.character(frame_i$Method), as.character(model_frame$Method))) ||
        !isTRUE(all.equal(frame_i$AreaPerHouse, model_frame$AreaPerHouse)) ||
        !isTRUE(all.equal(frame_i$Ground.Floor, model_frame$Ground.Floor)) ||
        !isTRUE(all.equal(frame_i$Construction.Year, model_frame$Construction.Year))) {
      stop("Component model frames differ for material: ", material)
    }
  }

  classification <- read.csv(
    classification_path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    fileEncoding = "UTF-8"
  )
  classification <- classification[classification$Material != "Concrete Strength, 40MPa", , drop = FALSE]
  unit_per_kg <- load_unit_per_kg(conversion_path)

  observed_by_material <- lapply(names(component_models), function(material) {
    key <- make.names(material)
    if (!(key %in% names(unit_per_kg))) stop("Missing conversion for: ", material)
    back_transform_component_response(component_models[[material]]) / unit_per_kg[[key]]
  })
  names(observed_by_material) <- names(component_models)

  category_mass <- lapply(MI_CATEGORY_NAMES, function(category) {
    materials <- intersect(classification$Material[classification$Category == category], names(component_models))
    if (!length(materials)) stop("No component models found for category: ", category)
    Reduce(`+`, observed_by_material[materials])
  })
  names(category_mass) <- unname(MI_CATEGORY_NAMES)

  building_id <- sprintf("MI%03d", seq_len(nrow(model_frame)))
  if (!is.null(supplementary_path) && file.exists(supplementary_path)) {
    source_table <- as.data.frame(
      readxl::read_xlsx(supplementary_path, sheet = "Sheet2"),
      check.names = FALSE
    )
    if (nrow(source_table) != nrow(model_frame)) {
      stop("Supplementary Sheet2 row count differs from component model frame")
    }
    building_id <- as.character(source_table[[1L]])
    source_year <- suppressWarnings(as.numeric(source_table[[2L]]))
    source_floor <- suppressWarnings(as.numeric(source_table[[10L]]))
    if (!isTRUE(all.equal(source_year, as.numeric(model_frame$Construction.Year))) ||
        !isTRUE(all.equal(source_floor, as.numeric(model_frame$Ground.Floor)))) {
      stop("Supplementary Sheet2 order does not match component model frame")
    }
  }

  training <- data.frame(
    row_id = seq_len(nrow(model_frame)),
    building_id = building_id,
    Method = as.character(model_frame$Method),
    AreaPerHouse = as.numeric(model_frame$AreaPerHouse),
    Ground.Floor = as.numeric(model_frame$Ground.Floor),
    Construction.Year = as.numeric(model_frame$Construction.Year),
    concrete_total_kg_m2 = as.numeric(category_mass[[MI_CATEGORY_NAMES[["concrete"]]]]),
    steel_total_kg_m2 = as.numeric(category_mass[[MI_CATEGORY_NAMES[["steel"]]]]),
    stringsAsFactors = FALSE
  )

  list(
    component_models = component_models,
    model_frame = model_frame,
    method_levels = method_levels,
    classification = classification,
    unit_per_kg = unit_per_kg,
    observed_by_material = observed_by_material,
    category_mass = category_mass,
    training = training
  )
}

fit_mi_category_total <- function(observed, model_frame, category_name, eps = 1e-6) {
  if (length(observed) != nrow(model_frame)) stop("Observed total and model frame length differ")
  method_levels <- levels(model_frame$Method)
  data <- data.frame(
    y_log = log(as.numeric(observed) + eps),
    Method = factor(as.character(model_frame$Method), levels = method_levels),
    AreaPerHouse = as.numeric(model_frame$AreaPerHouse),
    Ground.Floor = as.numeric(model_frame$Ground.Floor),
    Construction.Year = as.numeric(model_frame$Construction.Year)
  )
  fit <- stats::lm(
    y_log ~ Method + AreaPerHouse + Ground.Floor + Construction.Year,
    data = data
  )
  residual <- stats::residuals(fit)
  residual <- residual[is.finite(residual)]
  smearing <- mean(exp(residual))
  residual_quantiles <- stats::quantile(
    residual,
    probs = c(0.025, 0.5, 0.975),
    na.rm = TRUE,
    names = FALSE
  )
  names(residual_quantiles) <- c("lwr025", "median", "upr975")

  attr(fit, "mi_schema") <- MI_CATEGORY_MODEL_SCHEMA
  attr(fit, "category_name") <- category_name
  attr(fit, "target_scale") <- "log"
  attr(fit, "log_eps") <- eps
  attr(fit, "smearing") <- smearing
  attr(fit, "resid_q") <- residual_quantiles
  attr(fit, "method_levels") <- method_levels
  fit
}

prepare_mi_category_newdata <- function(model, newdata) {
  method_levels <- attr(model, "method_levels")
  if (is.null(method_levels)) method_levels <- model$xlevels$Method
  out <- data.frame(
    Method = factor(as.character(newdata$Method), levels = method_levels),
    AreaPerHouse = suppressWarnings(as.numeric(newdata$AreaPerHouse)),
    Ground.Floor = suppressWarnings(as.numeric(newdata$Ground.Floor)),
    Construction.Year = suppressWarnings(as.numeric(newdata$Construction.Year))
  )
  if (anyNA(out$Method)) {
    bad <- unique(as.character(newdata$Method[is.na(out$Method)]))
    stop("Unsupported Method level(s): ", paste(bad, collapse = ", "))
  }
  out
}

predict_mi_category_total <- function(model, newdata, interval = TRUE) {
  if (!inherits(model, "lm") || !identical(attr(model, "mi_schema"), MI_CATEGORY_MODEL_SCHEMA)) {
    stop("Model is not a validated MI category-total artifact")
  }
  data <- prepare_mi_category_newdata(model, newdata)
  mu <- suppressWarnings(as.numeric(stats::predict(model, newdata = data)))
  eps <- first_finite_number(attr(model, "log_eps"), 1e-6)
  smearing <- first_finite_number(attr(model, "smearing"), NA_real_)
  if (!is.finite(smearing) || smearing <= 0) stop("Model is missing a valid Duan smearing factor")
  central <- exp(mu) * smearing - eps
  central[!is.finite(central) | central < 0] <- 0
  if (!isTRUE(interval)) return(central)

  residual_quantiles <- attr(model, "resid_q")
  if (is.null(residual_quantiles) || length(residual_quantiles) < 3L) {
    stop("Model is missing residual quantiles")
  }
  lower <- exp(mu + residual_quantiles[["lwr025"]]) - eps
  upper <- exp(mu + residual_quantiles[["upr975"]]) - eps
  lower[!is.finite(lower) | lower < 0] <- 0
  upper[!is.finite(upper) | upper < 0] <- 0
  lower <- pmin(lower, central)
  upper <- pmax(upper, central)
  cbind(lwr025 = lower, pred = central, upr975 = upper)
}

predict_mi_category_total_chunked <- function(model,
                                              newdata,
                                              interval = TRUE,
                                              chunk_size = 100000L) {
  n <- nrow(newdata)
  chunk_size <- suppressWarnings(as.integer(chunk_size))
  if (!is.finite(chunk_size) || chunk_size <= 0L || n <= chunk_size) {
    return(predict_mi_category_total(model, newdata, interval = interval))
  }
  ncol_out <- if (isTRUE(interval)) 3L else 1L
  result <- matrix(NA_real_, nrow = n, ncol = ncol_out)
  if (isTRUE(interval)) colnames(result) <- c("lwr025", "pred", "upr975")
  starts <- seq.int(1L, n, by = chunk_size)
  for (start in starts) {
    end <- min(n, start + chunk_size - 1L)
    value <- predict_mi_category_total(
      model,
      newdata[start:end, , drop = FALSE],
      interval = interval
    )
    if (isTRUE(interval)) result[start:end, ] <- value else result[start:end, 1L] <- value
  }
  if (isTRUE(interval)) result else as.numeric(result[, 1L])
}

make_stratified_sequential_folds <- function(method, n_folds = 5L) {
  method <- factor(method)
  folds <- integer(length(method))
  for (level in levels(method)) {
    index <- which(method == level)
    folds[index] <- rep(seq_len(n_folds), length.out = length(index))
  }
  folds
}

cross_validate_mi_category_total <- function(observed, model_frame, category_name, folds) {
  prediction <- rep(NA_real_, length(observed))
  for (fold in sort(unique(folds))) {
    train <- folds != fold
    test <- folds == fold
    fit <- fit_mi_category_total(
      observed = observed[train],
      model_frame = model_frame[train, , drop = FALSE],
      category_name = category_name
    )
    prediction[test] <- predict_mi_category_total(
      fit,
      model_frame[test, , drop = FALSE],
      interval = FALSE
    )
  }
  prediction
}

metric_row <- function(category_name, observed, predicted) {
  error <- predicted - observed
  data.frame(
    category = category_name,
    n = length(observed),
    observed_mean_kg_m2 = mean(observed),
    predicted_mean_kg_m2 = mean(predicted),
    mean_recovery_pct = 100 * mean(predicted) / mean(observed),
    RMSE_kg_m2 = sqrt(mean(error^2)),
    MAE_kg_m2 = mean(abs(error)),
    Bias_kg_m2 = mean(error),
    R2 = 1 - sum(error^2) / sum((observed - mean(observed))^2),
    stringsAsFactors = FALSE
  )
}

load_epd_factor_scenarios <- function(epd_boot_path, classification, unit_per_kg) {
  static <- data.frame(
    Material = as.character(classification$Material),
    lower_native = as.numeric(classification[["GWP.kg.CO2.eq..unit."]]),
    mean_native = as.numeric(classification[["GWP.kg.CO2.eq..unit."]]),
    upper_native = as.numeric(classification[["GWP.kg.CO2.eq..unit."]]),
    factor_source = "material_classification_static",
    stringsAsFactors = FALSE
  )
  if (file.exists(epd_boot_path)) {
    boot <- openxlsx::read.xlsx(epd_boot_path, colNames = TRUE, rowNames = TRUE)
    boot_material <- normalize_epd_material_name(rownames(boot))
    boot_table <- data.frame(
      Material = boot_material,
      lower_native = suppressWarnings(as.numeric(boot[["Bootstrap.CI.Lower"]])),
      mean_native = suppressWarnings(as.numeric(boot[["Bootstrap.Mean"]])),
      upper_native = suppressWarnings(as.numeric(boot[["Bootstrap.CI.Upper"]])),
      factor_source = "epd_bootstrap_mean_ci",
      stringsAsFactors = FALSE
    )
    boot_table <- boot_table[!duplicated(boot_table$Material), , drop = FALSE]
    match_index <- match(static$Material, boot_table$Material)
    replace <- !is.na(match_index)
    static[replace, c("lower_native", "mean_native", "upper_native", "factor_source")] <-
      boot_table[match_index[replace], c("lower_native", "mean_native", "upper_native", "factor_source")]
  }
  key <- make.names(static$Material)
  if (any(!(key %in% names(unit_per_kg)))) {
    stop("EPD factor table contains materials without unit conversion")
  }
  static$lower_kgco2_per_kg <- static$lower_native * unit_per_kg[key]
  static$mean_kgco2_per_kg <- static$mean_native * unit_per_kg[key]
  static$upper_kgco2_per_kg <- static$upper_native * unit_per_kg[key]
  static
}

compute_effective_ef <- function(training_data, factor_table) {
  component_models <- training_data$component_models
  observed_by_material <- training_data$observed_by_material
  model_frame <- training_data$model_frame
  classification <- training_data$classification
  rows <- list()

  for (category_name in unname(MI_CATEGORY_NAMES)) {
    materials <- intersect(classification$Material[classification$Category == category_name], names(component_models))
    mass_by_material <- observed_by_material[materials]
    total_mass <- Reduce(`+`, mass_by_material)
    for (method in levels(model_frame$Method)) {
      index <- model_frame$Method == method
      denominator <- sum(total_mass[index])
      if (!is.finite(denominator) || denominator <= 0) stop("Non-positive category mass for ", method)
      numerator <- c(lower = 0, mean = 0, upper = 0)
      for (material in materials) {
        factor_row <- factor_table[factor_table$Material == material, , drop = FALSE]
        if (nrow(factor_row) != 1L) stop("Missing or duplicate factor for: ", material)
        material_mass <- sum(mass_by_material[[material]][index])
        numerator <- numerator + material_mass * c(
          lower = factor_row$lower_kgco2_per_kg,
          mean = factor_row$mean_kgco2_per_kg,
          upper = factor_row$upper_kgco2_per_kg
        )
      }
      rows[[paste(category_name, method)]] <- data.frame(
        category = category_name,
        Method = method,
        n_training = sum(index),
        training_mass_sum_kg_m2 = denominator,
        ef_lower_kgco2_per_kg = numerator[["lower"]] / denominator,
        ef_mean_kgco2_per_kg = numerator[["mean"]] / denominator,
        ef_upper_kgco2_per_kg = numerator[["upper"]] / denominator,
        stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, rows)
}

lookup_effective_ef <- function(artifact, category_name, method, nonres = FALSE) {
  method <- as.character(method)
  nonres <- as.logical(nonres)
  if (length(nonres) != length(method)) stop("nonres mask and method length differ")
  result <- matrix(NA_real_, nrow = length(method), ncol = 3L)
  colnames(result) <- c("lower", "mean", "upper")

  residential <- !nonres
  if (any(residential)) {
    table <- artifact$effective_ef
    table <- table[table$category == category_name, , drop = FALSE]
    match_index <- match(method[residential], table$Method)
    if (anyNA(match_index)) stop("Missing residential effective EF for category/method")
    result[residential, ] <- as.matrix(table[match_index, c(
      "ef_lower_kgco2_per_kg", "ef_mean_kgco2_per_kg", "ef_upper_kgco2_per_kg"
    )])
  }
  if (any(nonres)) {
    table <- artifact$nonres_effective_ef
    row <- table[table$category == category_name, , drop = FALSE]
    if (nrow(row) != 1L) stop("Missing nonres effective EF for category: ", category_name)
    result[nonres, ] <- matrix(
      rep(as.numeric(row[1L, c(
        "ef_lower_kgco2_per_kg", "ef_mean_kgco2_per_kg", "ef_upper_kgco2_per_kg"
      )]), each = sum(nonres)),
      nrow = sum(nonres),
      byrow = FALSE
    )
  }
  result
}

validate_mi_category_artifact <- function(artifact) {
  if (!is.list(artifact) || !identical(artifact$schema, MI_CATEGORY_MODEL_SCHEMA)) {
    stop("Invalid MI category-total artifact schema")
  }
  if (!identical(sort(names(artifact$models)), sort(unname(MI_CATEGORY_NAMES)))) {
    stop("MI category-total artifact has unexpected models")
  }
  invisible(TRUE)
}
