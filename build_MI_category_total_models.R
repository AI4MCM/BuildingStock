#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(readxl)
  library(openxlsx)
})

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(name, default) {
  key <- paste0("--", name, "=")
  hit <- grep(paste0("^", key), args, value = TRUE)
  if (!length(hit)) return(default)
  sub(paste0("^", key), "", hit[[1L]])
}

script_arg <- commandArgs(FALSE)[grep("^--file=", commandArgs(FALSE))][1L]
script_path <- sub("^--file=", "", script_arg)
script_dir <- dirname(normalizePath(script_path))
source(file.path(script_dir, "MI_category_total_common.R"))

package_root <- normalizePath(file.path(script_dir, ".."), mustWork = TRUE)
root <- normalizePath(get_arg("root", package_root), mustWork = TRUE)
out_dir <- get_arg(
  "out-dir",
  file.path(package_root, "rebuild_output", "category_total_model")
)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
artifact_path <- get_arg(
  "artifact-path",
  file.path(out_dir, "MI_category_total_conditional_mean_v1.Rds")
)
dir.create(dirname(artifact_path), recursive = TRUE, showWarnings = FALSE)

paths <- list(
  component_model = file.path(root, "model", "MI_group_4var_AllBD_loglinearmodel.Rds"),
  classification = file.path(root, "inputs", "category_total_builder", "material_classification.csv"),
  conversion = file.path(root, "inputs", "category_total_builder", "conversion_from_TableS4_MI_safe.xlsx"),
  supplementary = file.path(
    root, "inputs", "category_total_builder",
    "Supplementary materials Table 1-5_backup.xlsx"
  ),
  epd_boot = file.path(root, "inputs", "category_total_builder", "ST_EPD_GWP_Boot.xlsx")
)
missing <- names(paths)[!file.exists(unlist(paths))]
if (length(missing)) stop("Missing inputs: ", paste(missing, collapse = ", "))

training_data <- load_component_training(
  component_model_path = paths$component_model,
  classification_path = paths$classification,
  conversion_path = paths$conversion,
  supplementary_path = paths$supplementary
)

models <- list()
models[[MI_CATEGORY_NAMES[["concrete"]]]] <- fit_mi_category_total(
  training_data$category_mass[[MI_CATEGORY_NAMES[["concrete"]]]],
  training_data$model_frame,
  MI_CATEGORY_NAMES[["concrete"]]
)
models[[MI_CATEGORY_NAMES[["steel"]]]] <- fit_mi_category_total(
  training_data$category_mass[[MI_CATEGORY_NAMES[["steel"]]]],
  training_data$model_frame,
  MI_CATEGORY_NAMES[["steel"]]
)

factor_table <- load_epd_factor_scenarios(
  paths$epd_boot,
  training_data$classification,
  training_data$unit_per_kg
)
effective_ef <- compute_effective_ef(training_data, factor_table)
nonres_rows <- lapply(names(MI_CATEGORY_REPRESENTATIVE_MATERIAL), function(category_name) {
  material <- MI_CATEGORY_REPRESENTATIVE_MATERIAL[[category_name]]
  row <- factor_table[factor_table$Material == material, , drop = FALSE]
  if (nrow(row) != 1L) stop("Missing representative EPD factor: ", material)
  data.frame(
    category = category_name,
    representative_material = material,
    ef_lower_kgco2_per_kg = row$lower_kgco2_per_kg,
    ef_mean_kgco2_per_kg = row$mean_kgco2_per_kg,
    ef_upper_kgco2_per_kg = row$upper_kgco2_per_kg,
    stringsAsFactors = FALSE
  )
})
nonres_effective_ef <- do.call(rbind, nonres_rows)

folds <- make_stratified_sequential_folds(training_data$model_frame$Method, 5L)
validation_rows <- list()
prediction_rows <- list()
for (category_name in unname(MI_CATEGORY_NAMES)) {
  observed <- training_data$category_mass[[category_name]]
  predicted <- cross_validate_mi_category_total(
    observed,
    training_data$model_frame,
    category_name,
    folds
  )
  validation_rows[[category_name]] <- metric_row(category_name, observed, predicted)
  prediction_rows[[category_name]] <- data.frame(
    row_id = training_data$training$row_id,
    building_id = training_data$training$building_id,
    Method = training_data$training$Method,
    fold = folds,
    category = category_name,
    observed_kg_m2 = observed,
    predicted_conditional_mean_kg_m2 = predicted,
    residual_kg_m2 = predicted - observed,
    stringsAsFactors = FALSE
  )
}
validation_summary <- do.call(rbind, validation_rows)
validation_predictions <- do.call(rbind, prediction_rows)
rownames(validation_summary) <- NULL
rownames(validation_predictions) <- NULL

coefficient_rows <- lapply(names(models), function(category_name) {
  fit <- models[[category_name]]
  data.frame(
    category = category_name,
    term = names(stats::coef(fit)),
    estimate = as.numeric(stats::coef(fit)),
    smearing = as.numeric(attr(fit, "smearing")),
    stringsAsFactors = FALSE
  )
})
coefficient_table <- do.call(rbind, coefficient_rows)

artifact <- list(
  schema = MI_CATEGORY_MODEL_SCHEMA,
  created_at = format(Sys.time(), tz = "Asia/Seoul", usetz = TRUE),
  estimand = "conditional expected category-total material intensity (kg/m2)",
  formula = "log(total_kg_m2 + 1e-6) ~ Method + AreaPerHouse + Ground.Floor + Construction.Year",
  method_levels = training_data$method_levels,
  category_names = MI_CATEGORY_NAMES,
  models = models,
  effective_ef = effective_ef,
  nonres_effective_ef = nonres_effective_ef,
  training = training_data$training,
  validation_summary = validation_summary,
  source_files = data.frame(
    role = names(paths),
    path = unlist(paths),
    md5 = unname(tools::md5sum(unlist(paths))),
    stringsAsFactors = FALSE
  )
)
validate_mi_category_artifact(artifact)

saveRDS(artifact, artifact_path, version = 3)
write.csv(training_data$training, file.path(out_dir, "mi_category_total_training_79.csv"), row.names = FALSE)
write.csv(validation_summary, file.path(out_dir, "mi_category_total_validation_summary.csv"), row.names = FALSE)
write.csv(validation_predictions, file.path(out_dir, "mi_category_total_oof_predictions.csv"), row.names = FALSE)
write.csv(coefficient_table, file.path(out_dir, "mi_category_total_model_coefficients.csv"), row.names = FALSE)
write.csv(effective_ef, file.path(out_dir, "mi_category_effective_ef_by_archetype.csv"), row.names = FALSE)
write.csv(nonres_effective_ef, file.path(out_dir, "mi_category_effective_ef_nonres.csv"), row.names = FALSE)
write.csv(factor_table, file.path(out_dir, "epd_factor_scenarios_canonical.csv"), row.names = FALSE)

cat("Artifact: ", artifact_path, "\n", sep = "")
cat("Artifact MD5: ", unname(tools::md5sum(artifact_path)), "\n", sep = "")
print(validation_summary, digits = 8)
print(effective_ef, digits = 8)
print(nonres_effective_ef, digits = 8)
