#!/usr/bin/env Rscript
# -*- coding: utf-8 -*-
#
# StockSocialData pipeline (MI-safe conversion)
# - conversion_kg_tb is ALWAYS interpreted as unit_per_kg (unit/kg)
# - prefers conversion_from_TableS4*_MI_safe.xlsx if present
#
# NOTE:
# - Input, output and external-data locations are supplied by the command-line
#   options below. BDMI_DATA_ROOT locates the protected canonical staging
#   folders; BDMI_MODEL_ROOT and BDMI_INPUT_ROOT optionally relocate the
#   package model/ and inputs/ folders.

# ---------------------------
# Required CLI options (checked before package loading)
# ---------------------------

CLI_ARGS <- commandArgs(trailingOnly = TRUE)
get_cli_value <- function(prefix, default = NA_character_) {
  hit <- grep(paste0("^", prefix), CLI_ARGS, value = TRUE)
  if (length(hit) == 0) return(default)
  sub(paste0("^", prefix), "", hit[1])
}

HAS_LINEAR <- "--linear" %in% CLI_ARGS
HAS_RF <- "--rf" %in% CLI_ARGS
HAS_LOG_LINEAR <- "--log" %in% CLI_ARGS
HAS_NEW <- "--new" %in% CLI_ARGS
HAS_RESUME <- "--resume" %in% CLI_ARGS
HAS_VS_BASE <- "--vs-base" %in% CLI_ARGS
HAS_LINEAR_PARALLEL <- "--linear-parallel" %in% CLI_ARGS
HAS_BHE_OFFSET <- "--bhe-offset" %in% CLI_ARGS
HAS_CATEGORY_TOTAL <- "--category-total" %in% CLI_ARGS
HAS_SKIP_SGG <- "--skip-sgg" %in% CLI_ARGS
HAS_SGG_ONLY <- "--sgg-only" %in% CLI_ARGS
HAS_ALLOW_NON_V458_MODE <- "--allow-non-v458-mode" %in% CLI_ARGS
START_REGION <- get_cli_value("--start-region=")
ONLY_REGION <- get_cli_value("--only-region=")
INPUT_GPKG_VER_ARG <- get_cli_value("--input-ver=")
OUTPUT_VER_ARG <- get_cli_value("--output-ver=")
INPUT_GPKG_DIR_ARG <- get_cli_value("--input-gpkg-dir=")
OUTPUT_GPKG_DIR_ARG <- get_cli_value("--output-gpkg-dir=")
OUT_DIR_ARG <- get_cli_value("--out-dir=")
EXTERNAL_DATA_DIR_ARG <- get_cli_value("--external-data-dir=")
GRDP_GPKG_ARG <- get_cli_value("--grdp-gpkg=")
MART_SGG_GFA_ARG <- get_cli_value("--mart-sgg-gfa=")
WORKERS_ARG <- suppressWarnings(as.integer(get_cli_value("--workers=")))
MI_CHUNK_ARG <- suppressWarnings(as.integer(get_cli_value("--mi-chunk-size=")))
EC_CHUNK_ARG <- suppressWarnings(as.integer(get_cli_value("--ec-chunk-size=")))
SEED_ARG <- suppressWarnings(as.integer(get_cli_value("--seed=", "2026")))
BHE_ARCHETYPE_OFFSETS_ARG <- get_cli_value("--bhe-archetype-offsets=", "")
STOCK_RATIO_MODE <- get_cli_value(
  "--stock-ratio-mode=",
  "submitted-aboveground-base-share"
)
GFA_ALLOCATION_MODE <- get_cli_value("--gfa-allocation-mode=", "title-pk-volume")
FLOOR_RATIO_PARQUET_ARG <- get_cli_value("--floor-ratio-parquet=")
FLOOR_RATIO_DIR_ARG <- get_cli_value("--floor-ratio-dir=")
RUN_LOG_ARG <- get_cli_value("--run-log=")
WARNING_LOG_ARG <- get_cli_value("--warning-log=")
VALID_STOCK_RATIO_MODES <- c(
  "legacy-over",
  "fixed",
  "floor-pmax",
  "over-pmax",
  "title-overmain",
  "mainuse-overother",
  "mainuse-over-pmax",
  "mainres-overother",
  "floor-union-overground",
  "allfloor-share-total-gfa",
  "submitted-aboveground-base-share"
)
if (!(STOCK_RATIO_MODE %in% VALID_STOCK_RATIO_MODES)) {
  stop(
    "--stock-ratio-mode must be one of: ",
    paste(VALID_STOCK_RATIO_MODES, collapse = ", ")
  )
}
if (!HAS_ALLOW_NON_V458_MODE &&
    !identical(STOCK_RATIO_MODE, "submitted-aboveground-base-share")) {
  stop(
    "This v4.5.8 production package requires ",
    "--stock-ratio-mode=submitted-aboveground-base-share. ",
    "Use --allow-non-v458-mode only for an explicit controlled comparison."
  )
}
if (!HAS_ALLOW_NON_V458_MODE &&
    !is.na(OUTPUT_VER_ARG) &&
    !grepl("^4_5_8($|_)", OUTPUT_VER_ARG)) {
  stop("The v4.5.8 production package requires an output version beginning with 4_5_8")
}
VALID_GFA_ALLOCATION_MODES <- c("legacy", "title-pk-volume")
if (!(GFA_ALLOCATION_MODE %in% VALID_GFA_ALLOCATION_MODES)) {
  stop(
    "--gfa-allocation-mode must be one of: ",
    paste(VALID_GFA_ALLOCATION_MODES, collapse = ", ")
  )
}
CORRECTED_STOCK_RATIO_MODES <- c(
  "floor-union-overground",
  "allfloor-share-total-gfa",
  "submitted-aboveground-base-share"
)
USES_CORRECTED_TITLE_ALLOCATION <- STOCK_RATIO_MODE %in% CORRECTED_STOCK_RATIO_MODES
if (xor(
  USES_CORRECTED_TITLE_ALLOCATION,
  identical(GFA_ALLOCATION_MODE, "title-pk-volume")
)) {
  stop(
    "A corrected stock-ratio mode must be paired with ",
    "--gfa-allocation-mode=title-pk-volume. Legacy reproduction must enable neither."
  )
}
CORRECTED_ALLOCATION_RUN <- USES_CORRECTED_TITLE_ALLOCATION &&
  identical(GFA_ALLOCATION_MODE, "title-pk-volume")
ARCHETYPE_RULE_TAG <- if (CORRECTED_ALLOCATION_RUN) {
  "SFHighTitleV1"
} else {
  "LegacyArchetype"
}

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
      "Optional reproducibility controls:",
      "  --input-ver=<version>           # input GPKG version, e.g. 4_5_3",
      "  --output-ver=<version>          # output GPKG/StockSocialData version label",
      "  --input-gpkg-dir=<dir>          # directory containing input regional GPKGs",
      "  --output-gpkg-dir=<dir>         # directory for regenerated regional GPKGs/RDS",
      "  --out-dir=<dir>                 # directory for StockSocialData outputs",
      "  --external-data-dir=<dir>       # external MART/GPKG dependency root; never a package symlink",
      "  --grdp-gpkg=<path>              # external GRDP_2021.gpkg boundary",
      "  --mart-sgg-gfa=<path>           # external mart_residential_gfa_by_sgg_v1.csv",
      "  --workers=<n>                   # max worker count",
      "  --seed=<n>                      # reproducibility seed",
      "  --bhe-offset                    # add archetype-specific BHE-Net fallback-height offsets",
      "  --bhe-archetype-offsets=<spec>   # override --bhe-offset values, e.g. SF-WL-low:4.29,MF-WL-high:18.03",
      "  --stock-ratio-mode=<mode>        # legacy-over|fixed|floor-pmax|over-pmax|title-overmain|mainuse-overother|mainuse-over-pmax|mainres-overother|floor-union-overground|allfloor-share-total-gfa|submitted-aboveground-base-share",
      "  --gfa-allocation-mode=<mode>      # legacy|title-pk-volume",
      "  --floor-ratio-parquet=<path>      # title-PK MART attributes containing Overground_MART_m2",
      "  --floor-ratio-dir=<dir>            # verified regional <Province>.rds floor lookups",
      "  --run-log=<path>                   # internal combined stdout/message provenance log",
      "  --warning-log=<path>               # immediate warning records plus final warning dump",
      "  --skip-sgg                         # skip municipal social-data aggregation (regional test only)",
      "  --sgg-only                        # reuse completed building GPKGs and run only municipal/national aggregation",
      "  --linear-parallel              # allow parallel material prediction in linear/log mode",
      "  --category-total               # use direct category-total conditional means for concrete and steel",
      "  --allow-non-v458-mode          # controlled comparison only; permits a non-v4.5.8 ratio mode",
      sep = "\n"
    )
  )
}

if (!is.na(ONLY_REGION) && !is.na(START_REGION)) {
  stop("Use only one of --only-region or --start-region.")
}
if (HAS_SGG_ONLY && HAS_SKIP_SGG) {
  stop("--sgg-only and --skip-sgg cannot be used together.")
}
if (HAS_SGG_ONLY && !HAS_RESUME) {
  stop("--sgg-only requires --resume because it reuses completed building GPKGs.")
}

USE_LINEAR_MI_MODEL <- HAS_LINEAR
REBUILD_MI_FROM_SCRATCH <- HAS_NEW
COMPARE_MS_EC_VS_BASE <- HAS_VS_BASE
RUN_SEED <- if (is.finite(SEED_ARG) && !is.na(SEED_ARG)) as.integer(SEED_ARG) else 2026L

if (HAS_CATEGORY_TOTAL && !(HAS_LINEAR && HAS_LOG_LINEAR)) {
  stop("--category-total requires --linear --log.")
}

# A canonical v4.5.8 label is reserved for the estimator and comparison
# contract used by the archived national results.  Controlled experiments can
# opt out explicitly with --allow-non-v458-mode and must use a distinct output
# label/path outside the canonical release.
EFFECTIVE_OUTPUT_VER_ARG <- if (is.na(OUTPUT_VER_ARG)) "4_5_8" else OUTPUT_VER_ARG
V458_PRODUCTION_MODE <- grepl("^4_5_8($|_)", EFFECTIVE_OUTPUT_VER_ARG)
cli_arg_missing <- function(x) {
  is.na(x) || !nzchar(trimws(as.character(x)))
}
get_script_dir <- function() {
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_idx <- grep("^--file=", cmd_args)
  if (length(file_idx) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", cmd_args[file_idx[1]]))))
  }
  frame_file <- sys.frames()[[1]]$ofile
  if (!is.null(frame_file)) {
    return(dirname(normalizePath(frame_file)))
  }
  normalizePath(getwd())
}
normalize_guard_path <- function(x) {
  x <- path.expand(trimws(as.character(x)))
  if (!grepl("^/", x)) x <- file.path(getwd(), x)
  sub("[/\\\\]+$", "", normalizePath(x, mustWork = FALSE))
}
path_is_same_or_descendant <- function(candidate, protected) {
  candidate <- normalize_guard_path(candidate)
  protected <- normalize_guard_path(protected)
  identical(candidate, protected) || startsWith(
    candidate, paste0(protected, .Platform$file.sep)
  )
}
path_hits_protected_roots <- function(candidate, protected_roots) {
  if (cli_arg_missing(candidate)) return(FALSE)
  any(vapply(
    protected_roots,
    function(protected) path_is_same_or_descendant(candidate, protected),
    logical(1)
  ))
}
default_warning_log_path <- function(out_dir, output_ver, now = Sys.time(),
                                     pid = Sys.getpid()) {
  if (cli_arg_missing(out_dir)) {
    stop("A persistent default warning log requires --out-dir")
  }
  file.path(
    normalize_guard_path(out_dir),
    paste0(
      "BHENET_3_MIandEC_",
      gsub("[^A-Za-z0-9_.-]+", "_", as.character(output_ver)), "_",
      format(now, "%Y%m%dT%H%M%S%z"), "_pid", as.integer(pid),
      ".warnings.log"
    )
  )
}
BDMI_PUBLIC_PACKAGE_ROOT <- normalizePath(
  file.path(get_script_dir(), "..", ".."), mustWork = FALSE
)
BDMI_DATA_ROOT <- local({
  configured <- Sys.getenv("BDMI_DATA_ROOT", unset = "")
  normalize_guard_path(
    if (nzchar(configured)) configured else file.path(BDMI_PUBLIC_PACKAGE_ROOT, "data")
  )
})
CANONICAL_V458_BUILDING_OUTPUT_DIR <- paste0(
  BDMI_DATA_ROOT, "/BuildingMI_res/external_data/",
  "GPKG_R2_corrected_v4_5_8_STAGING"
)
CANONICAL_V458_SOCIAL_OUTPUT_DIR <- paste0(
  BDMI_DATA_ROOT, "/BuildingMI_res/",
  "Output_R2_corrected_v4_5_8_STAGING"
)
REPRO_PACKAGE_ROOT <- normalizePath(
  file.path(get_script_dir(), ".."), mustWork = TRUE
)
if (HAS_ALLOW_NON_V458_MODE && V458_PRODUCTION_MODE) {
  stop(
    "--allow-non-v458-mode requires a distinct non-v4.5.8 --output-ver ",
    "and separate comparison output paths."
  )
}
if (HAS_ALLOW_NON_V458_MODE) {
  missing_comparison_paths <- c(
    if (cli_arg_missing(OUTPUT_GPKG_DIR_ARG)) "--output-gpkg-dir" else character(),
    if (cli_arg_missing(OUT_DIR_ARG)) "--out-dir" else character()
  )
  if (length(missing_comparison_paths)) {
    stop(
      "Controlled comparisons require explicit isolated output paths: ",
      paste(missing_comparison_paths, collapse = ", ")
    )
  }
}
if (V458_PRODUCTION_MODE) {
  missing_v458_options <- c(
    if (!(HAS_LINEAR && HAS_LOG_LINEAR)) "--linear --log" else character(),
    if (!HAS_CATEGORY_TOTAL) "--category-total" else character(),
    if (!HAS_VS_BASE) "--vs-base" else character(),
    if (!HAS_BHE_OFFSET) "--bhe-offset" else character(),
    if (cli_arg_missing(INPUT_GPKG_DIR_ARG)) "--input-gpkg-dir" else character(),
    if (cli_arg_missing(OUTPUT_GPKG_DIR_ARG)) "--output-gpkg-dir" else character(),
    if (cli_arg_missing(OUT_DIR_ARG)) "--out-dir" else character(),
    if (cli_arg_missing(EXTERNAL_DATA_DIR_ARG)) "--external-data-dir" else character(),
    if (cli_arg_missing(GRDP_GPKG_ARG)) "--grdp-gpkg" else character(),
    if (cli_arg_missing(FLOOR_RATIO_DIR_ARG)) "--floor-ratio-dir" else character(),
    if (!HAS_SKIP_SGG && cli_arg_missing(MART_SGG_GFA_ARG)) "--mart-sgg-gfa" else character()
  )
  if (length(missing_v458_options)) {
    stop(
      "Canonical v4.5.8 production requires: ",
      paste(missing_v458_options, collapse = ", "),
      ". Use --allow-non-v458-mode only for a controlled comparison."
    )
  }
  if (nzchar(trimws(as.character(BHE_ARCHETYPE_OFFSETS_ARG)))) {
    stop(
      "Canonical v4.5.8 production requires the default BHE archetype ",
      "offsets selected by --bhe-offset; custom offsets are comparison-only."
    )
  }
}

# Every maintained run writes only to fresh, isolated paths.  Apply these
# checks after required-option validation and before opening any log or output.
CANONICAL_V458_STAGING_DIRS <- c(
  CANONICAL_V458_BUILDING_OUTPUT_DIR,
  CANONICAL_V458_SOCIAL_OUTPUT_DIR
)
canonical_staging_hits <- c(
  if (path_hits_protected_roots(
    OUTPUT_GPKG_DIR_ARG, CANONICAL_V458_STAGING_DIRS
  )) "--output-gpkg-dir" else character(),
  if (path_hits_protected_roots(
    OUT_DIR_ARG, CANONICAL_V458_STAGING_DIRS
  )) "--out-dir" else character()
)
if (length(canonical_staging_hits)) {
  stop(
    "Maintained run output path overlaps an existing canonical v4.5.8 ",
    "staging directory: ", paste(canonical_staging_hits, collapse = ", ")
  )
}

package_runtime_hits <- c(
  if (path_hits_protected_roots(
    OUTPUT_GPKG_DIR_ARG, REPRO_PACKAGE_ROOT
  )) "--output-gpkg-dir" else character(),
  if (path_hits_protected_roots(
    OUT_DIR_ARG, REPRO_PACKAGE_ROOT
  )) "--out-dir" else character(),
  if (path_hits_protected_roots(
    RUN_LOG_ARG, REPRO_PACKAGE_ROOT
  )) "--run-log" else character(),
  if (path_hits_protected_roots(
    WARNING_LOG_ARG, REPRO_PACKAGE_ROOT
  )) "--warning-log" else character()
)
if (length(package_runtime_hits)) {
  stop(
    "Maintained run output/log path overlaps the reproduction package root: ",
    paste(package_runtime_hits, collapse = ", ")
  )
}

if (!cli_arg_missing(INPUT_GPKG_DIR_ARG) &&
    !cli_arg_missing(OUTPUT_GPKG_DIR_ARG) &&
    path_is_same_or_descendant(OUTPUT_GPKG_DIR_ARG, INPUT_GPKG_DIR_ARG)) {
  stop("Maintained run --output-gpkg-dir must be isolated from --input-gpkg-dir")
}

# Start output logging only after every production/comparison guard has passed,
# so an invalid command cannot create files inside the reproduction package.
RUN_LOG_CONNECTION <- NULL
RUN_LOG_PATH <- NA_character_
if (!is.na(RUN_LOG_ARG) && nzchar(RUN_LOG_ARG)) {
  RUN_LOG_PATH <- path.expand(RUN_LOG_ARG)
  dir.create(dirname(RUN_LOG_PATH), recursive = TRUE, showWarnings = FALSE)
  RUN_LOG_CONNECTION <- file(RUN_LOG_PATH, open = "wt", encoding = "UTF-8")
  sink(RUN_LOG_CONNECTION, split = TRUE)
  sink(RUN_LOG_CONNECTION, type = "message")
  cat("Internal run log enabled: ", RUN_LOG_PATH, "\n", sep = "")
}

# Preserve warning text and calls as they occur.  The 2026-08-06 national run
# retained only R's final "There were 25 warnings" count, so its warning text
# cannot be recovered without a rerun.  Future runs write a sidecar immediately
# and repeat every captured record in a final dump.  options(warn=1) also sends
# each warning to the combined run log at the point where it is raised.
RUN_WARNING_RECORDS <- list()
RUN_WARNING_LOG_PATH <- if (!is.na(WARNING_LOG_ARG) && nzchar(WARNING_LOG_ARG)) {
  path.expand(WARNING_LOG_ARG)
} else if (!is.na(RUN_LOG_PATH) && nzchar(RUN_LOG_PATH)) {
  paste0(RUN_LOG_PATH, ".warnings.log")
} else {
  default_warning_log_path(
    OUT_DIR_ARG, EFFECTIVE_OUTPUT_VER_ARG, now = Sys.time(), pid = Sys.getpid()
  )
}
dir.create(dirname(RUN_WARNING_LOG_PATH), recursive = TRUE, showWarnings = FALSE)
writeLines(
  c(
    "# BHENET R warning record",
    paste0("# started_at=", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
    "# records are appended immediately; the final dump is written on successful completion"
  ),
  RUN_WARNING_LOG_PATH,
  useBytes = TRUE
)
format_run_warning <- function(index, timestamp, message_text, call_text) {
  paste0(
    "[R WARNING ", index, "] timestamp=", timestamp,
    " | message=", gsub("[\r\n]+", " ", message_text),
    " | call=", if (nzchar(call_text)) gsub("[\r\n]+", " ", call_text) else "<none>"
  )
}
capture_run_warning <- function(w) {
  call_obj <- conditionCall(w)
  call_text <- if (is.null(call_obj)) "" else paste(
    deparse(call_obj, width.cutoff = 500L), collapse = " "
  )
  record <- list(
    index = length(RUN_WARNING_RECORDS) + 1L,
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    message = conditionMessage(w),
    call = call_text
  )
  RUN_WARNING_RECORDS[[record$index]] <<- record
  cat(
    format_run_warning(
      record$index, record$timestamp, record$message, record$call
    ),
    "\n",
    file = RUN_WARNING_LOG_PATH,
    append = TRUE,
    sep = ""
  )
  invisible(NULL)
}
globalCallingHandlers(warning = capture_run_warning)
options(warn = 1)

finalize_run_warning_log <- function() {
  cat(
    "\n# FINAL WARNING DUMP\n",
    paste0("# completed_at=", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), "\n"),
    paste0("# warning_count=", length(RUN_WARNING_RECORDS), "\n"),
    file = RUN_WARNING_LOG_PATH,
    append = TRUE,
    sep = ""
  )
  if (length(RUN_WARNING_RECORDS)) {
    for (record in RUN_WARNING_RECORDS) {
      cat(
        format_run_warning(
          record$index, record$timestamp, record$message, record$call
        ),
        "\n",
        file = RUN_WARNING_LOG_PATH,
        append = TRUE,
        sep = ""
      )
    }
  }
  message(
    "[Warning dump] count=", length(RUN_WARNING_RECORDS),
    " | path=", RUN_WARNING_LOG_PATH
  )
  invisible(length(RUN_WARNING_RECORDS))
}

parse_bhe_archetype_offsets <- function(spec) {
  spec <- trimws(as.character(spec))
  if (!nzchar(spec)) return(numeric(0))
  parts <- unlist(strsplit(spec, "[,;]"))
  parts <- trimws(parts[nzchar(trimws(parts))])
  out <- numeric(0)
  for (part in parts) {
    kv <- unlist(strsplit(part, "[:=]", fixed = FALSE))
    if (length(kv) != 2L) {
      stop("Invalid --bhe-archetype-offsets item: ", part)
    }
    key <- trimws(kv[1])
    val <- suppressWarnings(as.numeric(trimws(kv[2])))
    if (!nzchar(key) || !is.finite(val) || is.na(val)) {
      stop("Invalid --bhe-archetype-offsets item: ", part)
    }
    out[key] <- val
  }
  out
}

BHE_DEFAULT_ARCHETYPE_OFFSETS_M <- c(
  "SF-WL-low" = 4.290,
  "MF-WL-low" = 7.393,
  "MF-WL-high" = 18.027,
  "MF-PC-low" = 9.265
)
BHE_ARCHETYPE_OFFSETS_M <- parse_bhe_archetype_offsets(BHE_ARCHETYPE_OFFSETS_ARG)
if (length(BHE_ARCHETYPE_OFFSETS_M) == 0L && isTRUE(HAS_BHE_OFFSET)) {
  BHE_ARCHETYPE_OFFSETS_M <- BHE_DEFAULT_ARCHETYPE_OFFSETS_M
}
BHE_CORRECTION_MODE <- if (length(BHE_ARCHETYPE_OFFSETS_M) == 0L) {
  "none"
} else if (nzchar(trimws(as.character(BHE_ARCHETYPE_OFFSETS_ARG)))) {
  "archetype-custom"
} else {
  "archetype-default"
}

bhe_offset_for_archetype <- function(archetype) {
  out <- rep(0, length(archetype))
  if (length(BHE_ARCHETYPE_OFFSETS_M) == 0L) return(out)
  archetype_chr <- as.character(archetype)
  for (nm in names(BHE_ARCHETYPE_OFFSETS_M)) {
    hit <- !is.na(archetype_chr) & archetype_chr == nm
    out[hit] <- out[hit] + BHE_ARCHETYPE_OFFSETS_M[[nm]]
  }
  out
}

classify_title_main_use <- function(code) {
  code_text <- trimws(as.character(code))
  code_blank <- is.na(code_text) | !nzchar(code_text)
  code_num <- suppressWarnings(as.integer(code_text))
  out <- rep("blank", length(code_num))
  out[!code_blank & !is.finite(code_num)] <- "invalid"
  out[is.finite(code_num)] <- "other"
  out[code_num %in% c(1000L, 1001L, 1002L, 1003L)] <- "sf"
  out[code_num %in% c(2000L, 2001L, 2002L, 2003L)] <- "mf"
  out
}

is_residential_title_use_code <- function(code) {
  code_text <- trimws(as.character(code))
  code_num <- suppressWarnings(as.integer(code_text))
  out <- code_num %in% c(
    1000L, 1001L, 1002L, 1003L,
    2000L, 2001L, 2002L, 2003L
  )
  out[is.na(out)] <- FALSE
  out
}

resolve_effective_title_main_residential <- function(lookup_code, gpkg_code) {
  n <- length(lookup_code)
  if (length(gpkg_code) != n) {
    stop("effective title-main-use predicate input length mismatch")
  }
  lookup_text <- trimws(as.character(lookup_code))
  lookup_available <- !is.na(lookup_text) & nzchar(lookup_text)
  lookup_residential <- is_residential_title_use_code(lookup_code)
  gpkg_residential <- is_residential_title_use_code(gpkg_code)
  lookup_residential | (!lookup_available & gpkg_residential)
}

resolve_corrected_archetype <- function(mf_exact, sf_exact, high_floor,
                                        pc_structure, title_main_use_code,
                                        residential_floor_confirmed) {
  n <- length(mf_exact)
  inputs <- list(
    sf_exact = sf_exact,
    high_floor = high_floor,
    pc_structure = pc_structure,
    title_main_use_code = title_main_use_code,
    residential_floor_confirmed = residential_floor_confirmed
  )
  bad_length <- names(inputs)[vapply(inputs, length, integer(1)) != n]
  if (length(bad_length)) {
    stop(
      "resolve_corrected_archetype input length mismatch: ",
      paste(bad_length, collapse = ",")
    )
  }
  normalize_flag <- function(x) {
    y <- as.logical(x)
    y[is.na(y)] <- FALSE
    y
  }
  mf_exact <- normalize_flag(mf_exact)
  sf_exact <- normalize_flag(sf_exact)
  high_floor <- normalize_flag(high_floor)
  pc_structure <- normalize_flag(pc_structure)
  residential_floor_confirmed <- normalize_flag(residential_floor_confirmed)
  title_class <- classify_title_main_use(title_main_use_code)

  archetype <- rep("NonResidential", n)
  assignment_source <- rep("nonresidential-or-unsupported-code", n)
  out_of_support <- rep(FALSE, n)
  use_floor_conflict <- rep(FALSE, n)
  model_family <- rep("nonresidential", n)

  mf_low <- mf_exact & !high_floor
  mf_high <- mf_exact & high_floor
  archetype[mf_low] <- "MF-WL-low"
  archetype[mf_high] <- "MF-WL-high"
  archetype[mf_exact & pc_structure] <- "MF-PC-low"
  assignment_source[mf_exact] <- "exact-mf-code"
  model_family[mf_exact] <- "residential-mf"

  sf_supported <- sf_exact & !high_floor
  archetype[sf_supported] <- "SF-WL-low"
  assignment_source[sf_supported] <- "exact-sf-supported-floor"
  model_family[sf_supported] <- "residential-sf"

  target <- sf_exact & high_floor
  to_mf <- target & title_class == "mf"
  to_mixed <- target & title_class == "other" & residential_floor_confirmed
  to_sf_oos <- target & !to_mf & !to_mixed
  if (any(rowSums(cbind(to_mf, to_mixed, to_sf_oos)) != as.integer(target))) {
    stop("Exact-SF high-rise archetype partition is incomplete or overlapping")
  }
  archetype[target] <- NA_character_
  archetype[to_mf] <- ifelse(pc_structure[to_mf], "MF-PC-low", "MF-WL-high")
  archetype[to_mixed] <- "NonResidential"
  archetype[to_sf_oos] <- "SF-WL-low"
  if (anyNA(archetype[target])) {
    stop("Unassigned exact-SF high-rise row")
  }

  assignment_source[to_mf] <- "exact-sf-high-title-mf"
  assignment_source[to_mixed] <- "exact-sf-high-title-other-resfloor"
  assignment_source[to_sf_oos & title_class == "sf"] <-
    "exact-sf-high-title-sf-clipped"
  assignment_source[to_sf_oos & title_class == "blank"] <-
    "exact-sf-high-title-missing-clipped"
  assignment_source[to_sf_oos & title_class == "other"] <-
    "exact-sf-high-title-other-noresfloor-clipped"
  assignment_source[to_sf_oos & title_class == "invalid"] <-
    "exact-sf-high-title-invalid-clipped"
  model_family[to_mf] <- "residential-mf-title-override"
  model_family[to_mixed] <- "mixed-use-nonres-title-override"
  model_family[to_sf_oos] <- "residential-sf-clipped"
  out_of_support[to_sf_oos] <- TRUE
  use_floor_conflict[target] <- TRUE

  data.table::data.table(
    ArcheType = archetype,
    ArchetypeAssignmentSource = assignment_source,
    ArchetypeOutOfSupportYN = out_of_support,
    ArchetypeUseFloorConflictYN = use_floor_conflict,
    MIModelFamily = model_family,
    ExactSFHighYN = target,
    ExactSFHighToMFYN = to_mf,
    ExactSFHighToMixedYN = to_mixed,
    ExactSFHighToSFOOSYN = to_sf_oos,
    TitleMainUseClass = title_class
  )
}

set_stage_seed <- function(stage, region_name = "", offset = 0L) {
  key <- paste(stage, region_name, sep = "::")
  key_sum <- sum(utf8ToInt(key))
  seed <- as.integer((as.numeric(RUN_SEED) + as.numeric(offset) + key_sum) %% 2147483000)
  if (!is.finite(seed) || is.na(seed) || seed <= 0L) seed <- RUN_SEED
  set.seed(seed)
  seed
}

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

SCRIPT_DIR <- get_script_dir()
BUILDINGMI_DIR <- normalizePath(file.path(SCRIPT_DIR, ".."), mustWork = FALSE)
bdmi_optional_root <- function(env_name, default_dir) {
  configured <- Sys.getenv(env_name, unset = "")
  if (nzchar(configured)) normalizePath(path.expand(configured), mustWork = FALSE) else default_dir
}
PACKAGE_MODEL_DIR <- bdmi_optional_root("BDMI_MODEL_ROOT", file.path(BUILDINGMI_DIR, "model"))
PACKAGE_INPUT_ROOT <- bdmi_optional_root("BDMI_INPUT_ROOT", file.path(BUILDINGMI_DIR, "inputs"))
PACKAGE_CATEGORY_INPUT_DIR <- file.path(
  PACKAGE_INPUT_ROOT, "category_total_builder"
)
PACKAGE_MIXEDUSE_INPUT_DIR <- file.path(
  PACKAGE_INPUT_ROOT, "mixeduse_mi"
)

if (cli_arg_missing(EXTERNAL_DATA_DIR_ARG)) {
  stop("Maintained runs require explicit --external-data-dir; package symlinks are not supported")
}
if (cli_arg_missing(GRDP_GPKG_ARG)) {
  stop("Maintained runs require explicit --grdp-gpkg; package symlinks are not supported")
}
EXTERNAL_DATA_DIR <- normalizePath(
  path.expand(EXTERNAL_DATA_DIR_ARG), mustWork = TRUE
)
if (!dir.exists(EXTERNAL_DATA_DIR)) {
  stop("--external-data-dir is not a directory: ", EXTERNAL_DATA_DIR)
}
GRDP_GPKG_PATH <- normalizePath(path.expand(GRDP_GPKG_ARG), mustWork = TRUE)
if (!file.exists(GRDP_GPKG_PATH) || dir.exists(GRDP_GPKG_PATH)) {
  stop("--grdp-gpkg is not a file: ", GRDP_GPKG_PATH)
}
MART_SGG_GFA_PATH <- if (!cli_arg_missing(MART_SGG_GFA_ARG)) {
  normalizePath(path.expand(MART_SGG_GFA_ARG), mustWork = TRUE)
} else {
  NA_character_
}
if (!is.na(MART_SGG_GFA_PATH) && dir.exists(MART_SGG_GFA_PATH)) {
  stop("--mart-sgg-gfa is not a file: ", MART_SGG_GFA_PATH)
}

RESIDENTIAL_ATTRIBUTION_COMMON_PATH <- file.path(
  SCRIPT_DIR,
  "Residential_attribution_v458_submitted_formula.R"
)
if (!file.exists(RESIDENTIAL_ATTRIBUTION_COMMON_PATH)) {
  stop("Missing v4.5.8 submitted-formula residential-attribution helper: ", RESIDENTIAL_ATTRIBUTION_COMMON_PATH)
}
source(RESIDENTIAL_ATTRIBUTION_COMMON_PATH, local = FALSE)
if (identical(STOCK_RATIO_MODE, "allfloor-share-total-gfa")) {
  # Rejected v4.5.7 policy remains callable only behind the explicit
  # --allow-non-v458-mode comparison guard; production never selects it.
  V457_COMPARISON_HELPER_PATH <- file.path(
    SCRIPT_DIR,
    "Residential_attribution_v457_common.R"
  )
  if (!file.exists(V457_COMPARISON_HELPER_PATH)) {
    stop("Missing rejected v4.5.7 comparison helper: ", V457_COMPARISON_HELPER_PATH)
  }
  source(V457_COMPARISON_HELPER_PATH, local = FALSE)
}

if (HAS_CATEGORY_TOTAL) {
  MI_CATEGORY_COMMON_PATH <- file.path(SCRIPT_DIR, "MI_category_total_common.R")
  if (!file.exists(MI_CATEGORY_COMMON_PATH)) {
    stop("Missing category-total helper: ", MI_CATEGORY_COMMON_PATH)
  }
  source(MI_CATEGORY_COMMON_PATH, local = FALSE)
}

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

# Row-wise numeric coalescing. Unlike get_numeric_col(), this does not select one
# source column for the entire country: each building can fall through to the
# next valid source independently.
get_numeric_coalesce_rows <- function(df, candidates, default = NA_real_, positive_only = FALSE) {
  out <- rep(NA_real_, nrow(df))
  used_source <- rep(NA_character_, nrow(df))
  for (nm in candidates) {
    if (!(nm %in% colnames(df))) next
    value <- suppressWarnings(as.numeric(df[[nm]]))
    valid <- is.finite(value)
    if (isTRUE(positive_only)) valid <- valid & value > 0
    fill <- is.na(out) & valid
    out[fill] <- value[fill]
    used_source[fill] <- nm
  }
  out[is.na(out)] <- default
  list(value = out, source = used_source)
}

correct_registry_gfa_decimal <- function(gfa, area_poly, floor_count,
                                         independent_gfa = NULL,
                                         raw_text = NULL,
                                         building_pk = NULL,
                                         floor_denominator = NULL,
                                         threshold_m2 = 1e6) {
  value <- suppressWarnings(as.numeric(gfa))
  expected_n <- length(value)
  assert_gfa_input_length <- function(x, label) {
    if (length(x) != expected_n) {
      stop(
        "correct_registry_gfa_decimal input length mismatch for ", label,
        ": expected ", expected_n, ", got ", length(x)
      )
    }
    invisible(TRUE)
  }
  assert_gfa_input_length(area_poly, "area_poly")
  assert_gfa_input_length(floor_count, "floor_count")
  area_poly <- suppressWarnings(as.numeric(area_poly))
  floor_count <- suppressWarnings(as.numeric(floor_count))
  if (is.null(independent_gfa)) independent_gfa <- rep(NA_real_, length(value))
  assert_gfa_input_length(independent_gfa, "independent_gfa")
  independent_gfa <- suppressWarnings(as.numeric(independent_gfa))
  if (is.null(raw_text)) raw_text <- as.character(gfa)
  assert_gfa_input_length(raw_text, "raw_text")
  raw_text <- trimws(as.character(raw_text))
  if (is.null(building_pk)) building_pk <- rep(NA_character_, length(value))
  assert_gfa_input_length(building_pk, "building_pk")
  building_pk <- trimws(as.character(building_pk))
  building_pk[is.na(building_pk) | !nzchar(building_pk)] <- NA_character_
  if (is.null(floor_denominator)) floor_denominator <- rep(NA_real_, length(value))
  assert_gfa_input_length(floor_denominator, "floor_denominator")
  floor_denominator <- suppressWarnings(as.numeric(floor_denominator))
  action <- rep("as-reported", length(value))
  evidence <- rep("not-needed", length(value))
  invalid <- !is.finite(value) | value <= 0
  value[invalid] <- NA_real_
  action[invalid] <- "missing"
  evidence[invalid] <- "missing"

  # Detect lost decimal separators at title-PK scale even when the malformed
  # value is below 1,000,000 m2.  A digit-only signature alone is not enough:
  # correction requires agreement among the title value divided by 1,000, an
  # independent registry GFA/verified floor denominator, and the summed
  # footprint-by-floor physical envelope.  Blank PKs remain row singletons.
  group_key <- building_pk
  blank_pk <- is.na(group_key)
  group_key[blank_pk] <- paste0("__ROW__", which(blank_pk))
  decimal_dt <- data.table::data.table(
    row_id = seq_along(value),
    group_key = group_key,
    value = value,
    digit_only = grepl("^[0-9]+$", raw_text),
    area_positive = data.table::fifelse(
      is.finite(area_poly) & area_poly > 0, area_poly, 0
    ),
    floor_positive = data.table::fifelse(
      is.finite(floor_count) & floor_count > 0, floor_count, 1
    ),
    independent = data.table::fifelse(
      is.finite(independent_gfa) & independent_gfa > 0,
      independent_gfa,
      NA_real_
    ),
    denominator = data.table::fifelse(
      is.finite(floor_denominator) & floor_denominator > 0,
      floor_denominator,
      NA_real_
    )
  )
  finite_max <- function(z) {
    z <- z[is.finite(z) & z > 0]
    if (length(z)) max(z) else NA_real_
  }
  finite_min <- function(z) {
    z <- z[is.finite(z) & z > 0]
    if (length(z)) min(z) else NA_real_
  }
  decimal_group <- decimal_dt[, .(
    raw_min = finite_min(value),
    raw_max = finite_max(value),
    digit_only = all(digit_only),
    footprint_m2 = sum(area_positive, na.rm = TRUE),
    volume_proxy_m2 = sum(area_positive * floor_positive, na.rm = TRUE),
    independent_m2 = finite_max(independent),
    denominator_m2 = finite_max(denominator)
  ), by = group_key]
  # The range check prevents automatic group correction when repeated title
  # rows disagree.
  decimal_group[, raw_consistent :=
    is.finite(raw_min) & is.finite(raw_max) &
      abs(raw_min - raw_max) <= pmax(1e-8, abs(raw_min) * 1e-12)]
  decimal_group[, raw_value := raw_max]
  decimal_group[, candidate_m2 := raw_value / 1000]
  decimal_group[, independent_reference_m2 := pmax(
    independent_m2, denominator_m2, na.rm = TRUE
  )]
  decimal_group[!is.finite(independent_reference_m2), independent_reference_m2 := NA_real_]
  decimal_group[, preservation_reference_m2 := pmax(
    footprint_m2, independent_reference_m2, na.rm = TRUE
  )]
  decimal_group[!is.finite(preservation_reference_m2), preservation_reference_m2 := NA_real_]
  decimal_group[, raw_scale_reference_m2 := pmax(
    volume_proxy_m2, independent_reference_m2, na.rm = TRUE
  )]
  decimal_group[!is.finite(raw_scale_reference_m2), raw_scale_reference_m2 := NA_real_]
  decimal_group[, strong_decimal :=
    raw_consistent & digit_only &
      is.finite(candidate_m2) & candidate_m2 > 0 & candidate_m2 <= threshold_m2 &
      is.finite(independent_reference_m2) & independent_reference_m2 > 0 &
      is.finite(volume_proxy_m2) & volume_proxy_m2 > 0 &
      candidate_m2 >= 0.95 * preservation_reference_m2 &
      candidate_m2 / volume_proxy_m2 >= 0.5 &
      candidate_m2 / volume_proxy_m2 <= 2.0 &
      raw_value / raw_scale_reference_m2 >= 50 &
      candidate_m2 / independent_reference_m2 >= 0.95 &
      candidate_m2 / independent_reference_m2 <= 2.0]
  strong_by_row <- decimal_group$strong_decimal[
    match(decimal_dt$group_key, decimal_group$group_key)
  ]
  strong_idx <- which(!invalid & strong_by_row)
  if (length(strong_idx)) {
    value[strong_idx] <- value[strong_idx] / 1000
    action[strong_idx] <- "divide-1000-validated"
    evidence[strong_idx] <- "title-independent-physical-digit-signature"
  }

  candidate_idx <- which(
    action == "as-reported" & is.finite(value) & value > threshold_m2
  )
  if (length(candidate_idx)) {
    candidate <- value[candidate_idx] / 1000
    proxy <- area_poly[candidate_idx] * pmax(1, floor_count[candidate_idx])
    proxy_ratio <- candidate / proxy
    independent <- independent_gfa[candidate_idx]
    independent_match <- is.finite(independent) & independent > 0 &
      abs(candidate - independent) / pmax(independent, 1) <= 0.01
    proxy_match <- is.finite(proxy) & proxy > 0 &
      proxy_ratio >= 0.05 & proxy_ratio <= 50
    plausible <- is.finite(candidate) & candidate > 0 & candidate <= threshold_m2 &
      (independent_match | proxy_match)
    corrected_idx <- candidate_idx[plausible]
    value[corrected_idx] <- candidate[plausible]
    action[corrected_idx] <- "divide-1000-validated"
    evidence[corrected_idx] <- ifelse(
      independent_match[plausible],
      "independent-gfa-within-1pct",
      "footprint-floor-plausibility"
    )
    ambiguous_idx <- candidate_idx[!plausible]
    value[ambiguous_idx] <- NA_real_
    action[ambiguous_idx] <- "ambiguous-repredict"
    evidence[ambiguous_idx] <- "no-independent-support"
  }
  list(value = value, action = action, evidence = evidence)
}

allocate_title_gfa_once <- function(building_pk, registry_gfa, area_poly, floor_count,
                                    minimum_group_gfa = NULL) {
  n <- length(registry_gfa)
  if (is.null(minimum_group_gfa)) minimum_group_gfa <- rep(NA_real_, n)
  pk <- trimws(as.character(building_pk))
  pk[is.na(pk) | !nzchar(pk)] <- NA_character_
  group_key <- ifelse(is.na(pk), paste0("__ROW__", seq_len(n)), pk)
  dt <- data.table::data.table(
    row_id = seq_len(n),
    group_key = group_key,
    building_pk = pk,
    registry_gfa = suppressWarnings(as.numeric(registry_gfa)),
    minimum_group_gfa = suppressWarnings(as.numeric(minimum_group_gfa)),
    area_poly = suppressWarnings(as.numeric(area_poly)),
    floor_count = suppressWarnings(as.numeric(floor_count))
  )
  dt[, area_positive := data.table::fifelse(is.finite(area_poly) & area_poly > 0, area_poly, 0)]
  dt[, floor_positive := data.table::fifelse(
    is.finite(floor_count) & floor_count > 0, floor_count, 1
  )]
  dt[, volume_weight := area_positive * floor_positive]
  dt[, pk_n := .N, by = group_key]
  dt[, group_registry_gfa := {
    z <- registry_gfa[is.finite(registry_gfa) & registry_gfa > 0]
    if (length(z)) stats::median(z) else NA_real_
  }, by = group_key]
  dt[, group_minimum_gfa := {
    z <- minimum_group_gfa[is.finite(minimum_group_gfa) & minimum_group_gfa > 0]
    if (length(z)) stats::median(z) else NA_real_
  }, by = group_key]
  dt[, group_footprint_m2 := sum(area_positive), by = group_key]
  dt[, group_weight_sum := sum(volume_weight), by = group_key]
  dt[, group_target_gfa := pmax(
    group_registry_gfa,
    group_minimum_gfa,
    group_footprint_m2,
    na.rm = TRUE
  )]
  dt[!is.finite(group_target_gfa), group_target_gfa := NA_real_]
  # Give every polygon at least one footprint, then distribute only the remaining
  # upper-floor area by footprint x (floors-1). This conserves title GFA exactly
  # without assigning any polygon less than its own footprint.
  dt[, upper_floor_weight := area_positive * pmax(floor_positive - 1, 0)]
  dt[, group_upper_weight_sum := sum(upper_floor_weight), by = group_key]
  dt[, excess_gfa := pmax(group_target_gfa - group_footprint_m2, 0)]
  dt[, excess_share := data.table::fifelse(
    group_upper_weight_sum > 0,
    upper_floor_weight / group_upper_weight_sum,
    data.table::fifelse(group_weight_sum > 0, volume_weight / group_weight_sum, 1 / pk_n)
  )]
  dt[, observed_allocated_gfa := data.table::fifelse(
    (is.finite(group_registry_gfa) & group_registry_gfa > 0) |
      (is.finite(group_minimum_gfa) & group_minimum_gfa > 0),
    area_positive + excess_gfa * excess_share,
    NA_real_
  )]
  dt[, allocation_share := data.table::fifelse(
    is.finite(observed_allocated_gfa) & observed_allocated_gfa >= 0 &
      is.finite(group_target_gfa) & group_target_gfa > 0,
    observed_allocated_gfa / group_target_gfa,
    data.table::fifelse(group_weight_sum > 0, volume_weight / group_weight_sum, 1 / pk_n)
  )]
  dt[, allocation_source := data.table::fifelse(
    !is.finite(group_registry_gfa) & !is.finite(group_minimum_gfa),
    "model-required",
    data.table::fifelse(
      !is.finite(group_registry_gfa) & is.finite(group_minimum_gfa),
      data.table::fifelse(pk_n > 1, "floor-overground-pk-volume-share", "floor-overground-unique"),
      data.table::fifelse(pk_n > 1, "title-pk-volume-share", "title-unique")
    )
  )]
  dt[order(row_id), .(
    building_pk,
    pk_n,
    group_registry_gfa,
    group_minimum_gfa,
    group_footprint_m2,
    group_target_gfa,
    allocation_share,
    observed_allocated_gfa,
    allocation_source
  )]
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
    list(
      y = y,
      low = low,
      high = high,
      n_low = sum(low, na.rm = TRUE),
      n_high = sum(high, na.rm = TRUE)
    )
  }

  area_clip <- clip_vec(work$AreaPerHouse, work$Area_min, work$Area_max)
  floor_clip <- clip_vec(work$Ground.Floor, work$Floor_min, work$Floor_max)
  year_clip <- clip_vec(work$Construction.Year, work$Year_min, work$Year_max)

  dt2$AreaPerHouse <- area_clip$y
  dt2$Ground.Floor <- floor_clip$y
  dt2$Construction.Year <- year_clip$y
  dt2$MIInputClipMask <- as.integer(area_clip$low | area_clip$high) +
    2L * as.integer(floor_clip$low | floor_clip$high) +
    4L * as.integer(year_clip$low | year_clip$high)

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

ensure_trailing_sep <- function(path) {
  if (grepl("[/\\\\]$", path)) return(path)
  paste0(path, .Platform$file.sep)
}

path_out <- normalizePath(OUT_DIR_ARG, mustWork = FALSE)
path_out <- ensure_trailing_sep(path_out)

path_data <- EXTERNAL_DATA_DIR

system.time({
  path_info <- file.path(path_data, "MART/")
  if (CORRECTED_ALLOCATION_RUN) {
    # Corrected runs use verified regional floor lookups and a compact SGG
    # residential-GFA aggregate. Avoid loading the 1 GB all-column MART table.
    mart_fullinfo_df <- NULL
    mart_title_sido_v <- numeric(0)
  } else {
    mart_fullinfo_df <- read_parquet(
      file = paste0(path_info, "MART_June2023_Attributes_ByTitlePK_18Nov2025.parquet")
    )
    mart_title_sido_v <- substr(mart_fullinfo_df$'시군구_코드', 1, 2) %>% as.numeric
  }
})

VER <- if (!is.na(OUTPUT_VER_ARG)) OUTPUT_VER_ARG else "4_5_8"
INPUT_GPKG_VER <- if (!is.na(INPUT_GPKG_VER_ARG)) INPUT_GPKG_VER_ARG else "4_5_2"

RES <- 10 # m
patch_size <- 256 # pix
patch_size_m <- patch_size * RES
BUFFER_WIDTH <- floor(patch_size / 2 * sqrt(2))

RUN_EXTRA_DIAGNOSTICS <- TRUE

L3_GRDP_sf <- read_sf(GRDP_GPKG_PATH)
gunwi_idx <- which(L3_GRDP_sf$Sigungu == "군위군")
if (length(gunwi_idx) != 1L ||
    suppressWarnings(as.integer(L3_GRDP_sf$SIG_CD_GRDP[gunwi_idx])) != 27720L) {
  stop("GRDP boundary must contain exactly one current-code 27720 Gunwi row")
}
# Preserve the GRDP-2021 stable key below, but keep administrative metadata
# aligned with the current 27720 boundary membership.
L3_GRDP_sf$Province[gunwi_idx] <- "대구광역시"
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
    # --start-region denotes one canonical province subset for every stage.
    # Preserve each stage's preferred processing order, but never let the
    # reverse MI loop and forward stock loop select different provinces.
    eligible <- seq.int(start_i, length(region_names))
    out_idx <- base_idx[base_idx %in% eligible]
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

default_gpkg_dir <- file.path(EXTERNAL_DATA_DIR, "GPKG_19June2025_unet_pinn_v6/")
path_MART_GIS_INPUT <- if (!is.na(INPUT_GPKG_DIR_ARG)) {
  normalizePath(INPUT_GPKG_DIR_ARG, mustWork = FALSE)
} else {
  default_gpkg_dir
}
path_MART_GIS_INPUT <- ensure_trailing_sep(path_MART_GIS_INPUT)
path_MART_GIS <- if (!is.na(OUTPUT_GPKG_DIR_ARG)) {
  normalizePath(OUTPUT_GPKG_DIR_ARG, mustWork = FALSE)
} else {
  path_MART_GIS_INPUT
}
path_MART_GIS <- ensure_trailing_sep(path_MART_GIS)
dir.create(path_out, recursive = TRUE, showWarnings = FALSE)
dir.create(path_MART_GIS, recursive = TRUE, showWarnings = FALSE)
message("Path config: input_ver=", INPUT_GPKG_VER,
        ", output_ver=", VER,
        ", stock_ratio_mode=", STOCK_RATIO_MODE,
        ", gfa_allocation_mode=", GFA_ALLOCATION_MODE,
        ", archetype_rule_tag=", ARCHETYPE_RULE_TAG,
        ", bhe_correction_mode=", BHE_CORRECTION_MODE,
        ", bhe_archetype_offsets=", if (length(BHE_ARCHETYPE_OFFSETS_M) == 0L) "none" else paste(names(BHE_ARCHETYPE_OFFSETS_M), BHE_ARCHETYPE_OFFSETS_M, sep = ":", collapse = ","),
        ", seed=", RUN_SEED,
        ", input_gpkg_dir=", path_MART_GIS_INPUT,
        ", output_gpkg_dir=", path_MART_GIS,
        ", stock_out_dir=", path_out)

FLOOR_RATIO_PARQUET_PATH <- if (!is.na(FLOOR_RATIO_PARQUET_ARG) && nzchar(FLOOR_RATIO_PARQUET_ARG)) {
  normalizePath(FLOOR_RATIO_PARQUET_ARG, mustWork = FALSE)
} else {
  file.path(
    EXTERNAL_DATA_DIR,
    "MART",
    "MART_June2023_Attributes_ByTitlePK_18Nov2025.parquet"
  )
}
FLOOR_RATIO_LOOKUP_DIR <- if (!is.na(FLOOR_RATIO_DIR_ARG) && nzchar(FLOOR_RATIO_DIR_ARG)) {
  normalizePath(FLOOR_RATIO_DIR_ARG, mustWork = FALSE)
} else {
  file.path(EXTERNAL_DATA_DIR, "MART", "residential_floor_lookup_v1")
}
floor_ratio_cols <- c(
  "Building_PK", "Overground_MART_m2",
  "MainUse_Residential_Overground_m2",
  "OtherUse_Residential_Overground_m2",
  "TitleMainUseCode"
)
floor_ratio_source_cols <- c(
  "Building_PK", "Overground_MART_m2",
  "MainUse_Residential_Overground_m2",
  "OtherUse_Residential_Overground_m2",
  "주_용도_코드"
)
floor_ratio_numeric_cols <- c(
  "Overground_MART_m2",
  "MainUse_Residential_Overground_m2",
  "OtherUse_Residential_Overground_m2"
)

normalize_floor_lookup <- function(x, source_label) {
  x <- data.table::as.data.table(x)
  if (!("TitleMainUseCode" %in% names(x)) && "주_용도_코드" %in% names(x)) {
    data.table::setnames(x, "주_용도_코드", "TitleMainUseCode")
  }
  missing_cols <- setdiff(floor_ratio_cols, names(x))
  if (length(missing_cols)) {
    stop("Floor lookup ", source_label, " is missing: ", paste(missing_cols, collapse = ", "))
  }
  x <- x[, ..floor_ratio_cols]
  data.table::setnames(x, "Building_PK", "building_pk")
  x[, building_pk := trimws(as.character(building_pk))]
  x[, TitleMainUseCode := trimws(as.character(TitleMainUseCode))]
  x[is.na(TitleMainUseCode) | !nzchar(TitleMainUseCode), TitleMainUseCode := NA_character_]
  if (any(is.na(x$building_pk) | !nzchar(x$building_pk))) {
    stop("Floor lookup contains blank Building_PK: ", source_label)
  }
  for (nm in floor_ratio_numeric_cols) {
    data.table::set(x, j = nm, value = suppressWarnings(as.numeric(x[[nm]])))
  }
  if (data.table::uniqueN(x$building_pk) != nrow(x)) {
    stop("Floor lookup must have one row per Building_PK: ", source_label)
  }
  data.table::setkey(x, building_pk)
  x
}

RESIDENTIAL_FLOOR_LOOKUP <- NULL
USE_REGIONAL_FLOOR_LOOKUP <- FALSE
if (CORRECTED_ALLOCATION_RUN) {
  regional_files <- file.path(FLOOR_RATIO_LOOKUP_DIR, paste0(PROVINCE_NAME, ".rds"))
  if (dir.exists(FLOOR_RATIO_LOOKUP_DIR) && all(file.exists(regional_files))) {
    USE_REGIONAL_FLOOR_LOOKUP <- TRUE
    message("Using verified regional floor lookups from ", FLOOR_RATIO_LOOKUP_DIR)
  } else {
    if (!is.na(FLOOR_RATIO_DIR_ARG) && nzchar(FLOOR_RATIO_DIR_ARG)) {
      stop("Requested --floor-ratio-dir is incomplete: ", FLOOR_RATIO_LOOKUP_DIR)
    }
    if (!file.exists(FLOOR_RATIO_PARQUET_PATH)) {
      stop("Missing floor-ratio source parquet: ", FLOOR_RATIO_PARQUET_PATH)
    }
    RESIDENTIAL_FLOOR_LOOKUP <- normalize_floor_lookup(
      arrow::read_parquet(
        FLOOR_RATIO_PARQUET_PATH,
        col_select = dplyr::all_of(floor_ratio_source_cols)
      ),
      FLOOR_RATIO_PARQUET_PATH
    )
    message(
      "Residential floor-ratio lookup loaded nationally: ",
      format(nrow(RESIDENTIAL_FLOOR_LOOKUP), big.mark = ","),
      " title PKs from ", FLOOR_RATIO_PARQUET_PATH
    )
  }
}

get_residential_floor_inputs <- function(building_pk, region_name = NA_character_) {
  n <- length(building_pk)
  lookup <- RESIDENTIAL_FLOOR_LOOKUP
  if (USE_REGIONAL_FLOOR_LOOKUP) {
    if (is.na(region_name) || !nzchar(region_name)) {
      stop("region_name is required for regional floor lookup")
    }
    regional_path <- file.path(FLOOR_RATIO_LOOKUP_DIR, paste0(region_name, ".rds"))
    if (!file.exists(regional_path)) stop("Missing regional floor lookup: ", regional_path)
    lookup <- normalize_floor_lookup(readRDS(regional_path), regional_path)
    message(
      "Residential floor lookup loaded for ", region_name, ": ",
      format(nrow(lookup), big.mark = ","), " title PKs"
    )
  }
  if (is.null(lookup)) {
    return(data.table::data.table(
      denominator_m2 = rep(NA_real_, n),
      title_main_use_code = rep(NA_character_, n),
      main_residential_m2 = rep(NA_real_, n),
      other_residential_m2 = rep(NA_real_, n),
      numerator_proxy_m2 = rep(NA_real_, n),
      numerator_upper_m2 = rep(NA_real_, n),
      denominator_valid = rep(FALSE, n)
    ))
  }
  pk <- trimws(as.character(building_pk))
  pk[is.na(pk) | !nzchar(pk)] <- NA_character_
  idx <- match(pk, lookup$building_pk)
  denominator <- lookup$Overground_MART_m2[idx]
  title_main_use_code <- lookup$TitleMainUseCode[idx]
  main_m2 <- lookup$MainUse_Residential_Overground_m2[idx]
  other_m2 <- lookup$OtherUse_Residential_Overground_m2[idx]
  main_zero <- ifelse(is.finite(main_m2), pmax(main_m2, 0), 0)
  other_zero <- ifelse(is.finite(other_m2), pmax(other_m2, 0), 0)
  numerator_proxy <- pmax(main_zero, other_zero)
  denominator_valid <- is.finite(denominator) & denominator > 0
  numerator_upper <- rep(NA_real_, n)
  numerator_upper[denominator_valid] <- pmin(
    main_zero[denominator_valid] + other_zero[denominator_valid],
    denominator[denominator_valid]
  )
  data.table::data.table(
    denominator_m2 = denominator,
    title_main_use_code = title_main_use_code,
    main_residential_m2 = main_zero,
    other_residential_m2 = other_zero,
    numerator_proxy_m2 = numerator_proxy,
    numerator_upper_m2 = numerator_upper,
    denominator_valid = denominator_valid
  )
}

sanitize_residential_floor_inputs <- function(floor_info, registry_gfa,
                                              area_poly, floor_count,
                                              building_pk = NULL) {
  # Floor attributes are title-PK values repeated onto GIS polygons. Sanitize
  # them once per title, using title-level registry/volume evidence, and only
  # then broadcast the corrected values back to polygons. Row-wise correction
  # can otherwise divide the same 1,834 m2 title value on one small polygon but
  # leave it unchanged on a larger sibling polygon.
  if (!is.null(building_pk)) {
    n_input <- nrow(floor_info)
    if (length(building_pk) != n_input) stop("building_pk length does not match floor_info")
    pk <- trimws(as.character(building_pk))
    blank <- is.na(pk) | !nzchar(pk)
    group_key <- pk
    group_key[blank] <- paste0("__ROW__", which(blank))
    registry_row <- suppressWarnings(as.numeric(registry_gfa))
    area_row <- suppressWarnings(as.numeric(area_poly))
    floor_row <- suppressWarnings(as.numeric(floor_count))
    volume_row <- pmax(area_row, 0) * pmax(floor_row, 1)
    volume_row[!is.finite(volume_row) | volume_row <= 0] <- 0

    grouped <- data.table::data.table(
      row_id = seq_len(n_input),
      group_key = group_key,
      denominator_m2 = floor_info$denominator_m2,
      main_residential_m2 = floor_info$main_residential_m2,
      other_residential_m2 = floor_info$other_residential_m2,
      numerator_proxy_m2 = floor_info$numerator_proxy_m2,
      numerator_upper_m2 = floor_info$numerator_upper_m2,
      registry_gfa = registry_row,
      volume_proxy_m2 = volume_row
    )
    collapse_title_value <- function(z, label, key) {
      z <- suppressWarnings(as.numeric(z))
      finite <- z[is.finite(z)]
      if (!length(finite)) return(NA_real_)
      tolerance <- max(1e-8, max(abs(finite)) * 1e-12)
      if (max(finite) - min(finite) > tolerance) {
        stop("Repeated floor lookup differs within title PK ", key, " for ", label)
      }
      finite[1]
    }
    group_input <- grouped[, .(
      denominator_m2 = collapse_title_value(denominator_m2, "denominator", group_key[1]),
      main_residential_m2 = collapse_title_value(main_residential_m2, "main", group_key[1]),
      other_residential_m2 = collapse_title_value(other_residential_m2, "other", group_key[1]),
      numerator_proxy_m2 = collapse_title_value(numerator_proxy_m2, "proxy", group_key[1]),
      numerator_upper_m2 = collapse_title_value(numerator_upper_m2, "upper", group_key[1]),
      registry_gfa = {
        z <- registry_gfa[is.finite(registry_gfa) & registry_gfa > 0]
        if (length(z)) stats::median(z) else NA_real_
      },
      volume_proxy_m2 = sum(volume_proxy_m2, na.rm = TRUE)
    ), by = group_key]
    group_floor_info <- group_input[, .(
      denominator_m2,
      main_residential_m2,
      other_residential_m2,
      numerator_proxy_m2,
      numerator_upper_m2,
      denominator_valid = is.finite(denominator_m2) & denominator_m2 > 0
    )]
    sanitized_group <- sanitize_residential_floor_inputs(
      floor_info = group_floor_info,
      registry_gfa = group_input$registry_gfa,
      area_poly = group_input$volume_proxy_m2,
      floor_count = rep(1, nrow(group_input)),
      building_pk = NULL
    )
    idx <- match(group_key, group_input$group_key)
    return(sanitized_group[idx])
  }

  out <- data.table::copy(floor_info)
  n <- nrow(out)
  registry <- suppressWarnings(as.numeric(registry_gfa))
  registry[!is.finite(registry) | registry <= 0] <- NA_real_
  registry[is.finite(registry) & registry > 1e6] <-
    registry[is.finite(registry) & registry > 1e6] / 1000
  proxy <- suppressWarnings(as.numeric(area_poly)) * pmax(
    1,
    suppressWarnings(as.numeric(floor_count))
  )
  proxy[!is.finite(proxy) | proxy <= 0] <- NA_real_
  reference <- pmax(registry, proxy, na.rm = TRUE)
  reference[!is.finite(reference) | reference <= 0] <- NA_real_

  out[, `:=`(
    denominator_raw_m2 = denominator_m2,
    main_residential_raw_m2 = main_residential_m2,
    other_residential_raw_m2 = other_residential_m2,
    numerator_proxy_raw_m2 = numerator_proxy_m2,
    numerator_upper_raw_m2 = numerator_upper_m2,
    floor_area_correction = rep("as-reported", n)
  )]

  # Correct the two residential components independently. Correcting their
  # already-collapsed pmax would discard a valid component whenever only the
  # other component carries the lost-decimal x1000 error.
  correct_floor_component <- function(value, component_name) {
    value <- suppressWarnings(as.numeric(value))
    value[!is.finite(value) | value < 0] <- 0
    bad <- value > 1e6 |
      (is.finite(reference) & reference > 0 & value > reference * 50)
    if (any(bad)) {
      idx <- which(bad)
      candidate <- value[idx] / 1000
      plausible <- is.finite(candidate) & candidate >= 0 &
        (!is.finite(reference[idx]) | candidate <= reference[idx] * 1.01)
      if (any(!plausible)) {
        stop(
          "Residential floor ", component_name,
          " anomaly cannot be reconciled at row(s): ",
          paste(head(idx[!plausible], 20), collapse = ",")
        )
      }
      value[idx] <- candidate
      out$floor_area_correction[idx] <<- ifelse(
        out$floor_area_correction[idx] == "as-reported",
        paste0(component_name, "-divide-1000"),
        paste0(out$floor_area_correction[idx], "+", component_name, "-divide-1000")
      )
    }
    value
  }
  out$main_residential_m2 <- correct_floor_component(
    out$main_residential_m2, "main-residential"
  )
  out$other_residential_m2 <- correct_floor_component(
    out$other_residential_m2, "other-residential"
  )
  out$numerator_proxy_m2 <- pmax(
    out$main_residential_m2,
    out$other_residential_m2
  )

  denominator_bad <- is.finite(out$denominator_m2) & out$denominator_m2 > 0 &
    (out$denominator_m2 > 1e6 |
       (is.finite(reference) & out$denominator_m2 > reference * 50))
  if (any(denominator_bad)) {
    idx <- which(denominator_bad)
    candidate <- out$denominator_m2[idx] / 1000
    if (any(!is.finite(candidate) | candidate <= 0)) {
      stop("Residential floor denominator anomaly cannot be divided at row(s): ",
           paste(head(idx[!is.finite(candidate) | candidate <= 0], 20), collapse = ","))
    }
    # Above-ground total must contain the residential proxy. For the identified
    # lost-decimal outliers, it also cannot exceed a reliable corrected total
    # GFA unless that total itself is smaller than the residential evidence.
    reconciled <- pmax(candidate, out$numerator_proxy_m2[idx])
    cap_ok <- is.finite(registry[idx]) & registry[idx] > 0 &
      registry[idx] >= out$numerator_proxy_m2[idx]
    reconciled[cap_ok] <- pmin(reconciled[cap_ok], registry[idx][cap_ok])
    out$denominator_m2[idx] <- reconciled
    denom_action <- ifelse(
      abs(reconciled - candidate) <= 1e-8,
      "denominator-divide-1000",
      "denominator-divide-1000-reconciled"
    )
    out$floor_area_correction[idx] <- ifelse(
      out$floor_area_correction[idx] == "as-reported",
      denom_action,
      paste0(out$floor_area_correction[idx], "+", denom_action)
    )
  }

  # Rebuild both proxies from the corrected components and denominator.
  # The lower pmax proxy is the validated near-exact union estimator; the sum is
  # retained only as an upper diagnostic bound.
  denominator_positive <- is.finite(out$denominator_m2) & out$denominator_m2 > 0
  below_proxy <- denominator_positive &
    out$denominator_m2 < out$numerator_proxy_m2 - 1e-8
  if (any(below_proxy)) {
    out$denominator_m2[below_proxy] <- out$numerator_proxy_m2[below_proxy]
    out$floor_area_correction[below_proxy] <- ifelse(
      out$floor_area_correction[below_proxy] == "as-reported",
      "denominator-raised-to-residential-proxy",
      paste0(out$floor_area_correction[below_proxy],
             "+denominator-raised-to-residential-proxy")
    )
  }
  denominator_positive <- is.finite(out$denominator_m2) & out$denominator_m2 > 0
  out$numerator_upper_m2 <- NA_real_
  out$numerator_upper_m2[denominator_positive] <- pmin(
    out$main_residential_m2[denominator_positive] +
      out$other_residential_m2[denominator_positive],
    out$denominator_m2[denominator_positive]
  )
  out$numerator_upper_m2[denominator_positive] <- pmax(
    out$numerator_upper_m2[denominator_positive],
    out$numerator_proxy_m2[denominator_positive]
  )

  out$denominator_valid <- is.finite(out$denominator_m2) & out$denominator_m2 > 0
  bad_order <- out$denominator_valid &
    out$numerator_proxy_m2 > out$denominator_m2 + 1e-8
  if (any(bad_order, na.rm = TRUE)) {
    stop("Sanitized residential numerator exceeds denominator at ", sum(bad_order), " row(s)")
  }
  out
}

apply_title_main_use_floor_zero_fallback <- function(
    floor_info, gpkg_title_main_use_code) {
  out <- data.table::copy(floor_info)
  if (!("title_main_use_code" %in% names(out))) {
    out[, title_main_use_code := NA_character_]
  }
  title_main_residential <- resolve_effective_title_main_residential(
    lookup_code = out$title_main_use_code,
    gpkg_code = gpkg_title_main_use_code
  )
  denominator_valid <- is.finite(out$denominator_m2) & out$denominator_m2 > 0
  both_components_zero <-
    (!is.finite(out$main_residential_m2) | out$main_residential_m2 <= 0) &
    (!is.finite(out$other_residential_m2) | out$other_residential_m2 <= 0)
  fallback <- denominator_valid & title_main_residential & both_components_zero

  # The title registry explicitly says residential, but the floor-use
  # aggregation has no classified residential component. Recover only the
  # verified above-ground denominator, never basement-inclusive total GFA.
  out$numerator_proxy_m2[fallback] <- out$denominator_m2[fallback]
  out$numerator_upper_m2[fallback] <- out$denominator_m2[fallback]
  if ("floor_area_correction" %in% names(out) && any(fallback)) {
    out$floor_area_correction[fallback] <- ifelse(
      out$floor_area_correction[fallback] == "as-reported",
      "title-main-use-zero-floor-fallback",
      paste0(
        out$floor_area_correction[fallback],
        "+title-main-use-zero-floor-fallback"
      )
    )
  }
  out[, `:=`(
    title_main_residential = title_main_residential,
    title_main_use_zero_floor_fallback = fallback
  )]
  out
}

get_building_gpkg <- function(region_name) {
  file.path(path_MART_GIS, paste0(region_name, "_buildingSHP_MARTinfo_v", VER, ".gpkg"))
}
get_building_input_gpkg <- function(region_name) {
  file.path(path_MART_GIS_INPUT, paste0(region_name, "_buildingSHP_MARTinfo_v", INPUT_GPKG_VER, ".gpkg"))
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

assign_sgg_by_surface_point <- function(buildingSHP, sgg_sf,
                                        code_col = "SIG_CD_GRDP",
                                        all_sgg_sf = NULL) {
  if (!nrow(buildingSHP)) {
    return(list(
      code = integer(0), method = character(0), hit_count = integer(0),
      empty = logical(0), existing_conflict = logical(0),
      multi_hit_existing_resolved = logical(0),
      multi_hit_unresolved = logical(0),
      cross_province_only = logical(0),
      cross_province_overlap = logical(0)
    ))
  }
  if (!nrow(sgg_sf) || !(code_col %in% names(sgg_sf))) {
    stop("Cannot assign buildings: missing SGG boundaries or code column ", code_col)
  }
  boundary_codes <- suppressWarnings(as.integer(sgg_sf[[code_col]]))
  if (any(!is.finite(boundary_codes)) || anyDuplicated(boundary_codes)) {
    stop("SGG boundaries have missing or duplicated codes")
  }
  all_boundary_codes <- NULL
  if (!is.null(all_sgg_sf)) {
    if (!nrow(all_sgg_sf) || !(code_col %in% names(all_sgg_sf))) {
      stop("National SGG boundaries lack code column ", code_col)
    }
    if (sf::st_crs(all_sgg_sf) != sf::st_crs(buildingSHP)) {
      stop("National SGG boundaries must use the building CRS")
    }
    all_boundary_codes <- suppressWarnings(as.integer(all_sgg_sf[[code_col]]))
    if (any(!is.finite(all_boundary_codes)) || anyDuplicated(all_boundary_codes)) {
      stop("National SGG boundaries have missing or duplicated codes")
    }
  }
  existing_fields <- intersect(
    c("SIG_CD", "RDS_SIG_CD", "시군구_코드"),
    names(buildingSHP)
  )
  existing_code <- rep(NA_integer_, nrow(buildingSHP))
  existing_conflict <- rep(FALSE, nrow(buildingSHP))
  if (length(existing_fields)) {
    harmonize_existing_vector <- function(x) {
      sig_num <- suppressWarnings(as.integer(trimws(as.character(x))))
      sig_num[sig_num == 27720L & 47720L %in% boundary_codes] <- 47720L
      out <- sig_num
      unresolved <- !is.na(out) & !(out %in% boundary_codes)
      sig_chr <- sprintf("%05d", sig_num)
      combined_4 <- suppressWarnings(as.integer(paste0(substr(sig_chr, 1, 4), "0")))
      use4 <- unresolved & combined_4 %in% boundary_codes
      out[use4] <- combined_4[use4]
      unresolved <- !is.na(out) & !(out %in% boundary_codes)
      combined_3 <- suppressWarnings(as.integer(paste0(substr(sig_chr, 1, 3), "00")))
      use3 <- unresolved & combined_3 %in% boundary_codes
      out[use3] <- combined_3[use3]
      out[!(out %in% boundary_codes)] <- NA_integer_
      out
    }
    code_matrix <- vapply(
      existing_fields,
      function(nm) harmonize_existing_vector(buildingSHP[[nm]]),
      integer(nrow(buildingSHP))
    )
    if (is.null(dim(code_matrix))) {
      code_matrix <- matrix(code_matrix, ncol = 1L)
    }
    # Use a unique plurality across the available registry code fields. This
    # preserves the two agreeing fields when one stale field disagrees, while
    # a true tie remains ambiguous and must fall back to spatial assignment.
    for (i in seq_len(nrow(code_matrix))) {
      row_codes <- code_matrix[i, ]
      row_codes <- row_codes[is.finite(row_codes)]
      if (!length(row_codes)) next
      counts <- table(row_codes)
      winners <- names(counts)[counts == max(counts)]
      if (length(winners) == 1L) {
        existing_code[i] <- as.integer(winners)
      } else {
        existing_conflict[i] <- TRUE
      }
    }
  }

  empty <- sf::st_is_empty(buildingSHP) | is.na(sf::st_geometry(buildingSHP))
  empty[is.na(empty)] <- TRUE
  assigned <- rep(NA_integer_, nrow(buildingSHP))
  method <- rep(NA_character_, nrow(buildingSHP))
  hit_count <- rep(0L, nrow(buildingSHP))
  multi_hit_existing_resolved <- rep(FALSE, nrow(buildingSHP))
  multi_hit_unresolved <- rep(FALSE, nrow(buildingSHP))
  cross_province_only <- rep(FALSE, nrow(buildingSHP))
  cross_province_overlap <- rep(FALSE, nrow(buildingSHP))
  nonempty_idx <- which(!empty)
  if (length(nonempty_idx)) {
    point_sf <- suppressWarnings(
      sf::st_point_on_surface(buildingSHP[nonempty_idx, , drop = FALSE])
    )
    hits <- sf::st_intersects(point_sf, sgg_sf)
    hit_count[nonempty_idx] <- lengths(hits)
    if (!is.null(all_sgg_sf)) {
      all_hits <- sf::st_intersects(point_sf, all_sgg_sf)
      for (k in seq_along(all_hits)) {
        all_candidates <- unique(all_boundary_codes[all_hits[[k]]])
        all_candidates <- all_candidates[is.finite(all_candidates)]
        other_candidates <- setdiff(all_candidates, boundary_codes)
        row_idx <- nonempty_idx[k]
        cross_province_only[row_idx] <-
          length(hits[[k]]) == 0L && length(other_candidates) > 0L
        cross_province_overlap[row_idx] <-
          length(hits[[k]]) > 0L && length(other_candidates) > 0L
      }
    }
    spatial <- vapply(seq_along(hits), function(k) {
      idx <- hits[[k]]
      candidates <- sort(unique(boundary_codes[idx]))
      candidates <- candidates[is.finite(candidates)]
      if (!length(candidates)) return(NA_integer_)
      if (length(candidates) == 1L) return(candidates[1L])
      row_idx <- nonempty_idx[k]
      if (is.finite(existing_code[row_idx]) &&
          !existing_conflict[row_idx] &&
          existing_code[row_idx] %in% candidates) {
        multi_hit_existing_resolved[row_idx] <<- TRUE
        return(existing_code[row_idx])
      }
      multi_hit_unresolved[row_idx] <<- TRUE
      NA_integer_
    }, integer(1))
    if (any(multi_hit_unresolved)) {
      stop(
        "Ambiguous multi-boundary point lacks one matching existing SGG code at row(s): ",
        paste(head(which(multi_hit_unresolved), 20), collapse = ",")
      )
    }
    has_hit <- is.finite(spatial)
    assigned[nonempty_idx[has_hit]] <- spatial[has_hit]
    method[nonempty_idx[has_hit]] <- "surface-point"

    no_hit_idx <- nonempty_idx[!has_hit]
    if (length(no_hit_idx)) {
      use_existing <- is.finite(existing_code[no_hit_idx]) &
        !existing_conflict[no_hit_idx]
      if (any(use_existing)) {
        idx <- no_hit_idx[use_existing]
        assigned[idx] <- existing_code[idx]
        method[idx] <- ifelse(
          cross_province_only[idx],
          "existing-code-cross-province-geometry",
          "existing-code-no-spatial-hit"
        )
      }
      nearest_idx <- no_hit_idx[!use_existing]
      if (length(nearest_idx)) {
        cross_without_existing <- nearest_idx[cross_province_only[nearest_idx]]
        if (length(cross_without_existing)) {
          stop(
            "Cross-province geometry lacks one valid registry SGG code at row(s): ",
            paste(head(cross_without_existing, 20), collapse = ",")
          )
        }
        nearest_points <- suppressWarnings(
          sf::st_point_on_surface(buildingSHP[nearest_idx, , drop = FALSE])
        )
        nearest <- sf::st_nearest_feature(nearest_points, sgg_sf)
        assigned[nearest_idx] <- boundary_codes[nearest]
        method[nearest_idx] <- "nearest-no-valid-code"
      }
    }
  }

  empty_idx <- which(empty)
  if (length(empty_idx)) {
    valid_empty <- is.finite(existing_code[empty_idx]) &
      !existing_conflict[empty_idx]
    if (any(!valid_empty)) {
      stop(
        "Empty building geometry lacks one unambiguous valid existing SGG code at row(s): ",
        paste(head(empty_idx[!valid_empty], 20), collapse = ",")
      )
    }
    assigned[empty_idx] <- existing_code[empty_idx]
    method[empty_idx] <- "existing-code-empty-geometry"
  }

  if (length(assigned) != nrow(buildingSHP) || any(!is.finite(assigned)) ||
      any(!(assigned %in% boundary_codes))) {
    stop("Failed to assign every building to exactly one SGG")
  }
  list(
    code = assigned,
    method = method,
    hit_count = hit_count,
    empty = empty,
    existing_conflict = existing_conflict,
    multi_hit_existing_resolved = multi_hit_existing_resolved,
    multi_hit_unresolved = multi_hit_unresolved,
    cross_province_only = cross_province_only,
    cross_province_overlap = cross_province_overlap
  )
}

YEAR <- 2023

USE_MULTIPROCESS <- TRUE
detected_cores <- suppressWarnings(parallel::detectCores(logical = TRUE))
if (!is.finite(detected_cores) || is.na(detected_cores)) detected_cores <- 8L
N_WORKERS <- as.integer(max(1L, min(8L, detected_cores)))
if (is.finite(WORKERS_ARG) && !is.na(WORKERS_ARG) && WORKERS_ARG > 0) {
  N_WORKERS <- as.integer(max(1L, WORKERS_ARG))
}
MI_PRED_CHUNK_SIZE <- 30000L
EC_CALC_CHUNK_SIZE <- 25000L
if (is.finite(MI_CHUNK_ARG) && !is.na(MI_CHUNK_ARG) && MI_CHUNK_ARG > 0) {
  MI_PRED_CHUNK_SIZE <- as.integer(MI_CHUNK_ARG)
}
if (is.finite(EC_CHUNK_ARG) && !is.na(EC_CHUNK_ARG) && EC_CHUNK_ARG > 0) {
  EC_CALC_CHUNK_SIZE <- as.integer(EC_CHUNK_ARG)
}
SHOW_PROGRESS <- TRUE

# Keep MI stage parallel, but force STOCK_SGG_CAL stage to single-process
# to avoid RAM spikes during large spatial intersections.
USE_MULTIPROCESS_STOCK <- FALSE
N_WORKERS_STOCK <- 1L

CALC_EC <- TRUE
EPD_BOOT_XLSX_PATH <- file.path(PACKAGE_CATEGORY_INPUT_DIR, "ST_EPD_GWP_Boot.xlsx")
EPD_RAW_XLSX_PATH <- file.path(PACKAGE_CATEGORY_INPUT_DIR, "RCR_review_EPD.xlsx")
EC_DIAGNOSTIC_XLSX_PATH <- file.path(PACKAGE_CATEGORY_INPUT_DIR, "MI_EC_by_category.xlsx")
EC_SANITY_LOG <- TRUE
EC_EF_CONCRETE_RANGE <- c(0.01, 2.00) # kgCO2/kg
EC_EF_STEEL_RANGE <- c(0.05, 5.00)    # kgCO2/kg
PARALLEL_MI_PRED <- isTRUE(USE_MULTIPROCESS) && N_WORKERS > 1L
LINEAR_CLIP_TO_TRAIN_RANGE <- TRUE
MF_FALLBACK_AREA_PER_HOUSE_M2 <- 70
LINEAR_FORCE_SINGLE_MI_PRED <- !HAS_LINEAR_PARALLEL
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

path_model <- PACKAGE_MODEL_DIR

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

MI_CATEGORY_ARTIFACT <- NULL
MI_CATEGORY_ARTIFACT_HASH <- NA_character_
MI_CATEGORY_CACHE_TAG <- NA_character_
MI_CATEGORY_AREA_MEDIAN_BY_METHOD <- numeric(0)
MI_CATEGORY_AREA_MIN_BY_METHOD <- numeric(0)
MI_CATEGORY_AREA_MAX_BY_METHOD <- numeric(0)
if (HAS_CATEGORY_TOTAL) {
  MI_category_artifact_path <- file.path(
    path_model,
    "MI_category_total_conditional_mean_v1.Rds"
  )
  if (!file.exists(MI_category_artifact_path)) {
    stop(
      "Missing direct category-total model artifact: ",
      MI_category_artifact_path,
      ". Build it with code/build_MI_category_total_models.R in the reproduction package."
    )
  }
  MI_CATEGORY_ARTIFACT <- readRDS(MI_category_artifact_path)
  validate_mi_category_artifact(MI_CATEGORY_ARTIFACT)
  MI_CATEGORY_ARTIFACT_HASH <- unname(tools::md5sum(MI_category_artifact_path))
  MI_CATEGORY_CACHE_TAG <- paste0(
    "CategoryTotalMeanV1_",
    substr(MI_CATEGORY_ARTIFACT_HASH, 1L, 10L)
  )
  MI_CATEGORY_AREA_MEDIAN_BY_METHOD <- tapply(
    suppressWarnings(as.numeric(MI_CATEGORY_ARTIFACT$training$AreaPerHouse)),
    as.character(MI_CATEGORY_ARTIFACT$training$Method),
    stats::median,
    na.rm = TRUE
  )
  MI_CATEGORY_AREA_MIN_BY_METHOD <- tapply(
    suppressWarnings(as.numeric(MI_CATEGORY_ARTIFACT$training$AreaPerHouse)),
    as.character(MI_CATEGORY_ARTIFACT$training$Method),
    min,
    na.rm = TRUE
  )
  MI_CATEGORY_AREA_MAX_BY_METHOD <- tapply(
    suppressWarnings(as.numeric(MI_CATEGORY_ARTIFACT$training$AreaPerHouse)),
    as.character(MI_CATEGORY_ARTIFACT$training$Method),
    max,
    na.rm = TRUE
  )
  if (!all(MI_CATEGORY_ARTIFACT$method_levels %in%
           names(MI_CATEGORY_AREA_MEDIAN_BY_METHOD)) ||
      any(!is.finite(MI_CATEGORY_AREA_MEDIAN_BY_METHOD[
        MI_CATEGORY_ARTIFACT$method_levels
      ])) ||
      any(!is.finite(MI_CATEGORY_AREA_MIN_BY_METHOD[
        MI_CATEGORY_ARTIFACT$method_levels
      ])) ||
      any(!is.finite(MI_CATEGORY_AREA_MAX_BY_METHOD[
        MI_CATEGORY_ARTIFACT$method_levels
      ]))) {
    stop("Category-total artifact lacks finite method-specific AreaPerHouse medians")
  }
  message(
    "Direct category-total conditional mean enabled: ",
    MI_category_artifact_path,
    " (md5=", MI_CATEGORY_ARTIFACT_HASH, ")"
  )
  message(
    "Missing residential AreaPerHouse predictor uses fixed training medians: ",
    paste(
      names(MI_CATEGORY_AREA_MEDIAN_BY_METHOD),
      signif(MI_CATEGORY_AREA_MEDIAN_BY_METHOD, 6),
      sep = "=",
      collapse = ","
    )
  )
}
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
  if (HAS_CATEGORY_TOTAL) {
    message(
      "Direct concrete/steel outputs use Duan-smearing conditional means; ",
      "component q50 predictions remain sidecar-only."
    )
  } else {
    message("Log-linear mean output disabled: q50 quantiles only.")
  }
}

LINEAR_CONCRETE_TOTAL_CAP_BY_METHOD <- numeric(0)
if (!HAS_CATEGORY_TOTAL && IS_LINEAR_ENGINE && isTRUE(LINEAR_CONCRETE_TOTAL_CAP_ENABLED)) {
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
} else if (HAS_CATEGORY_TOTAL && isTRUE(LINEAR_CONCRETE_TOTAL_CAP_ENABLED)) {
  message("Component-level concrete cap bypassed for direct category-total outputs.")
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
supp_xlsx_path <- file.path(
  PACKAGE_CATEGORY_INPUT_DIR,
  "Supplementary materials Table 1-5_backup.xlsx"
)

conversion_xlsx_path <- file.path(
  PACKAGE_CATEGORY_INPUT_DIR,
  "conversion_from_TableS4_MI_safe.xlsx"
)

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
material_classification_path <- file.path(
  PACKAGE_CATEGORY_INPUT_DIR,
  "material_classification.csv"
)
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

MI_mixed_fname <- file.path(
  PACKAGE_MIXEDUSE_INPUT_DIR,
  "MI_MixedUse_Mar2025.xlsx"
)
MI_mixed_df <- readxl::read_xlsx(MI_mixed_fname)
MI_mixed_df$Structure <- factor(MI_mixed_df$Structure, labels = c("RC", "SRC"), levels = c("철근콘크리트", "철근철골콘크리트"))

MI_mixed_df$NetArea <- MI_mixed_df$AreaMid_m2

rc_cd <- 21
src_cd_v <- c(40, 41, 42, 49)

str_levels <- c(rc_cd, src_cd_v)
str_labels <- c("RC", rep("SRC", length(src_cd_v)))

PROCESSMI <- !HAS_SGG_ONLY

if (HAS_SGG_ONLY) {
  message(
    "SGG-only resume mode: reusing completed regional building GPKGs; ",
    "the MI/building stage will not be recalculated."
  )
}

if (PROCESSMI) {

  seed_nonres_concrete <- set_stage_seed("nonres-concrete-ranger", offset = 101L)
  MI_nonres_m_concrete <- ranger(
    Concrete ~ NetArea + Structure,
    data = MI_mixed_df,
    num.threads = as.integer(N_WORKERS),
    seed = seed_nonres_concrete
  )
  seed_nonres_rebar <- set_stage_seed("nonres-rebar-ranger", offset = 102L)
  MI_nonres_m_rebar <- ranger(
    Rebar ~ NetArea + Structure,
    data = MI_mixed_df,
    num.threads = as.integer(N_WORKERS),
    seed = seed_nonres_rebar
  )

  getMIinfo <- function(buildingSHP_in, REGION_NAME_in) {

    bdtyp_num <- suppressWarnings(as.integer(as.character(buildingSHP_in$BDTYP_CD)))
    SF_YN_exact <- bdtyp_num %in% c(1000L, 1001L, 1002L, 1003L)
    MF_YN_exact <- bdtyp_num %in% c(2000L, 2001L, 2002L, 2003L)
    SF_YN_exact[is.na(SF_YN_exact)] <- FALSE
    MF_YN_exact[is.na(MF_YN_exact)] <- FALSE
    floor_info <- get_residential_floor_inputs(
      buildingSHP_in$Building_PK,
      region_name = REGION_NAME_in
    )

    if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      household_units <- get_numeric_coalesce_rows(
        buildingSHP_in,
        c("세대_수(세대)", "세대_수.세대.", "세대수", "세대_수"),
        positive_only = TRUE
      )
      room_units <- get_numeric_coalesce_rows(
        buildingSHP_in,
        c("호_수(호)", "호_수.호."),
        positive_only = TRUE
      )
      household_families <- get_numeric_coalesce_rows(
        buildingSHP_in,
        c("가구_수(가구)", "가구_수.가구.", "가구수", "가구_수"),
        positive_only = TRUE
      )
      choose_first_positive <- function(values, sources) {
        out <- rep(NA_real_, nrow(buildingSHP_in))
        source <- rep(NA_character_, nrow(buildingSHP_in))
        for (j in seq_along(values)) {
          z <- suppressWarnings(as.numeric(values[[j]]))
          fill <- !is.finite(out) & is.finite(z) & z > 0
          out[fill] <- z[fill]
          source[fill] <- sources[[j]][fill]
        }
        list(value = out, source = source)
      }
      mf_house <- choose_first_positive(
        list(household_units$value, room_units$value, household_families$value),
        list(household_units$source, room_units$source, household_families$source)
      )
      sf_house <- choose_first_positive(
        list(household_families$value, room_units$value, household_units$value),
        list(household_families$source, room_units$source, household_units$source)
      )
      other_house <- choose_first_positive(
        list(room_units$value, household_units$value, household_families$value),
        list(room_units$source, household_units$source, household_families$source)
      )
      NofHouses <- other_house$value
      NofHousesSource <- other_house$source
      NofHouses[MF_YN_exact] <- mf_house$value[MF_YN_exact]
      NofHousesSource[MF_YN_exact] <- mf_house$source[MF_YN_exact]
      NofHouses[SF_YN_exact] <- sf_house$value[SF_YN_exact]
      NofHousesSource[SF_YN_exact] <- sf_house$source[SF_YN_exact]
      # Never invent a household count. In particular, exact 01xxx codes can
      # represent multi-household/townhouse records whose count fields are
      # missing. The raw/gap-filled count remains NA; only the model predictor
      # AreaPerHouse is filled later from a fixed method-specific training
      # median, independently of national stock totals.
      residential_house_missing <- (SF_YN_exact | MF_YN_exact) &
        (!is.finite(NofHouses) | NofHouses <= 0)
      NofHouses[residential_house_missing] <- NA_real_
      NofHousesSource[residential_house_missing] <- "missing-not-invented"
    } else {
      NofHouses <- get_numeric_col(
        buildingSHP_in,
        c("호_수(호)", "호_수.호.", "세대_수(세대)", "세대_수.세대.", "세대수", "세대_수"),
        default = 1,
        warn_label = "호수/household count"
      )
      NofHouses[!is.finite(NofHouses) | NofHouses <= 0] <- 1
      NofHousesSource <- rep("legacy-first-column", nrow(buildingSHP_in))
    }

    GRO_FLO_CO_registry_raw <- suppressWarnings(as.numeric(buildingSHP_in$GRO_FLO_CO))
    GRO_FLO_CO <- GRO_FLO_CO_registry_raw
    GRO_FLO_CO[!is.finite(GRO_FLO_CO) | GRO_FLO_CO <= 0] <- NA_real_
    GroundFloorSource <- ifelse(
      is.finite(GRO_FLO_CO), "gis-gro-flo-co", "missing"
    )
    GroundFloorCorrectionReason <- ifelse(
      is.finite(GRO_FLO_CO), "not-needed", "missing"
    )
    GroundFloorConfidence <- ifelse(
      is.finite(GRO_FLO_CO), "reported-unvalidated", "missing"
    )
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO == 0))

    FLOOR_NO_MAX <- as.numeric(buildingSHP_in$FLOOR_NO_MAX)
    FLOOR_NO_MAX[!is.finite(FLOOR_NO_MAX)] <- NA
    FLOOR_NO_MAX[FLOOR_NO_MAX == 0] <- NA
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(FLOOR_NO_MAX))

    FLOOR_OVER <- suppressWarnings(as.numeric(buildingSHP_in$지상_층_수))
    FLOOR_OVER[!is.finite(FLOOR_OVER) | FLOOR_OVER <= 0] <- NA_real_
    pk_floor <- trimws(as.character(buildingSHP_in$Building_PK))
    pk_floor[is.na(pk_floor) | !nzchar(pk_floor)] <- NA_character_
    pk_floor_key <- pk_floor
    pk_floor_key[is.na(pk_floor_key)] <- paste0("__ROW__", which(is.na(pk_floor_key)))
    pk_floor_counts <- data.table::data.table(group_key = pk_floor_key)[
      , .N, by = group_key
    ]
    pk_floor_n <- pk_floor_counts$N[
      match(pk_floor_key, pk_floor_counts$group_key)
    ]
    title_floor_consensus <- is.finite(FLOOR_NO_MAX) & is.finite(FLOOR_OVER) &
      FLOOR_NO_MAX == FLOOR_OVER & FLOOR_NO_MAX >= 1 & FLOOR_NO_MAX <= 123
    title_floor_value <- FLOOR_NO_MAX
    title_height <- suppressWarnings(as.numeric(buildingSHP_in$HEIGHT_TOP))
    title_height[!is.finite(title_height) | title_height <= 0] <- NA_real_
    title_height_plausible <- title_floor_consensus & is.finite(title_height) &
      title_height / title_floor_value >= 2.0 &
      title_height / title_floor_value <= 5.0
    gro_height_plausible <- is.finite(GRO_FLO_CO) & is.finite(title_height) &
      title_height / GRO_FLO_CO >= 1.5 &
      title_height / GRO_FLO_CO <= 6.0
    # Auto-correct only one-to-one title matches where two title floor fields
    # agree and title height supports them while refuting the GIS floor value.
    # Duplicate-title polygons remain polygon-level review cases because the
    # title maximum cannot safely be broadcast to every geometry.
    non_pc_mf <- MF_YN_exact & !(buildingSHP_in$구조_코드 == 22)
    non_pc_mf[is.na(non_pc_mf)] <- FALSE
    changes_mf_height_class <- is.finite(GRO_FLO_CO) &
      ((GRO_FLO_CO <= 5 & title_floor_value > 5) |
         (GRO_FLO_CO > 5 & title_floor_value <= 5))
    cross_field_floor <- non_pc_mf & !is.na(pk_floor) & pk_floor_n == 1L &
      title_height_plausible & !gro_height_plausible &
      changes_mf_height_class
    if (any(cross_field_floor)) {
      GRO_FLO_CO[cross_field_floor] <- title_floor_value[cross_field_floor]
      GroundFloorSource[cross_field_floor] <- "title-floor-consensus"
      GroundFloorCorrectionReason[cross_field_floor] <-
        "one-to-one-title-height-refutes-gis"
      GroundFloorConfidence[cross_field_floor] <- "high-cross-field"
    }
    # Values above 200 floors are invalid even without an alternative source.
    # Safe title consensus is used when available; otherwise the value becomes
    # missing and is estimated from independent height below.
    extreme_floor <- is.finite(GRO_FLO_CO) & GRO_FLO_CO > 200
    extreme_with_title <- extreme_floor & title_floor_consensus &
      title_height_plausible
    if (any(extreme_with_title)) {
      GRO_FLO_CO[extreme_with_title] <- title_floor_value[extreme_with_title]
      GroundFloorSource[extreme_with_title] <- "title-floor-consensus"
      GroundFloorCorrectionReason[extreme_with_title] <-
        "extreme-gis-floor-replaced-by-title-consensus"
      GroundFloorConfidence[extreme_with_title] <- "high-cross-field"
    }
    extreme_without_title <- extreme_floor & !extreme_with_title
    if (any(extreme_without_title)) {
      GRO_FLO_CO[extreme_without_title] <- NA_real_
      GroundFloorSource[extreme_without_title] <- "pending-height-imputation"
      GroundFloorCorrectionReason[extreme_without_title] <-
        "extreme-gis-floor-invalidated"
      GroundFloorConfidence[extreme_without_title] <- "invalid-pending-imputation"
    }

    fill1_idx <- !is.finite(GRO_FLO_CO) & is.finite(FLOOR_NO_MAX) &
      GroundFloorSource != "pending-height-imputation"
    GRO_FLO_CO[fill1_idx] <- FLOOR_NO_MAX[fill1_idx]
    GroundFloorSource[fill1_idx] <- "floor-detail-max-fallback"
    GroundFloorCorrectionReason[fill1_idx] <- "missing-gis-floor"
    GroundFloorConfidence[fill1_idx] <- "registry-fallback"
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO == 0))

    fill2_idx <- !is.finite(GRO_FLO_CO) & is.finite(FLOOR_OVER) &
      GroundFloorSource != "pending-height-imputation"
    GRO_FLO_CO[fill2_idx] <- FLOOR_OVER[fill2_idx]
    GroundFloorSource[fill2_idx] <- "title-overground-floor-fallback"
    GroundFloorCorrectionReason[fill2_idx] <- "missing-gis-and-floor-detail"
    GroundFloorConfidence[fill2_idx] <- "registry-fallback"

    if (RUN_EXTRA_DIAGNOSTICS) {
      print(summary(GRO_FLO_CO == 0))
      print(summary(GRO_FLO_CO))
    }
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO))

    NetAreaColumn <- pick_existing_col(
      buildingSHP_in,
      c("연면적(㎡)", "연면적...")
    )
    NetAreaRawText <- if (is.na(NetAreaColumn)) {
      rep(NA_character_, nrow(buildingSHP_in))
    } else {
      trimws(as.character(buildingSHP_in[[NetAreaColumn]]))
    }
    NetArea <- get_numeric_col(
      buildingSHP_in,
      c("연면적(㎡)", "연면적..."),
      warn_label = "연면적/net area"
    )
    NetArea[!is.finite(NetArea) | NetArea <= 0] <- NA

    PC_YN_pre <- buildingSHP_in$구조_코드 == 22
    PC_YN_pre[is.na(PC_YN_pre)] <- FALSE
    MF_YN_pre <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      MF_YN_exact
    } else {
      str_starts(buildingSHP_in$BDTYP_CD, pattern = "02")
    }
    MF_YN_pre[is.na(MF_YN_pre)] <- FALSE
    HI_YN_pre <- GRO_FLO_CO > 5
    HI_YN_pre[is.na(HI_YN_pre)] <- FALSE
    SF_Title_InclExtra_YN_pre <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      SF_YN_exact
    } else {
      str_starts(buildingSHP_in$BDTYP_CD, pattern = "01")
    }
    SF_Title_InclExtra_YN_pre[is.na(SF_Title_InclExtra_YN_pre)] <- FALSE
    if (CORRECTED_ALLOCATION_RUN) {
      pre_floor_confirmed <- floor_info$denominator_valid &
        is.finite(floor_info$numerator_proxy_m2) &
        floor_info$numerator_proxy_m2 > 0
      pre_resolution <- resolve_corrected_archetype(
        mf_exact = MF_YN_pre,
        sf_exact = SF_Title_InclExtra_YN_pre,
        high_floor = HI_YN_pre,
        pc_structure = PC_YN_pre,
        title_main_use_code = floor_info$title_main_use_code,
        residential_floor_confirmed = pre_floor_confirmed
      )
      ArcheType_for_bhe <- pre_resolution$ArcheType
    } else {
      ArcheType_for_bhe <- ifelse(MF_YN_pre, "MF-WL-low", "NonResidential")
      ArcheType_for_bhe[MF_YN_pre & HI_YN_pre] <- "MF-WL-high"
      ArcheType_for_bhe[SF_Title_InclExtra_YN_pre & (!HI_YN_pre)] <- "SF-WL-low"
      ArcheType_for_bhe[MF_YN_pre & PC_YN_pre] <- "MF-PC-low"
    }

    Height_best <- buildingSHP_in$HEIGHT_GAPFILLED
    idx_bhe_fallback <- is.na(Height_best) & is.finite(buildingSHP_in$Height_BHE)
    bhe_offset_vec <- bhe_offset_for_archetype(ArcheType_for_bhe)
    Height_best[idx_bhe_fallback] <- buildingSHP_in$Height_BHE[idx_bhe_fallback] + bhe_offset_vec[idx_bhe_fallback]
    GroundFloorBHEOffset_m <- rep(NA_real_, nrow(buildingSHP_in))
    GroundFloorBHEOffset_m[idx_bhe_fallback] <- bhe_offset_vec[idx_bhe_fallback]
    GroundFloorHeightBest_m <- Height_best

    m_df <- data.frame(cbind(NetArea, AreaPoly = buildingSHP_in$AREA_POLY, GRO_FLO_CO, Height_best))
    colnames(m_df) <- c("NetArea", "AreaPoly", "GRO_FLO_CO", "Height_best")

    m0 <- lm(GRO_FLO_CO ~ Height_best, data = m_df)
    GRO_FLO_CO_est1 <- predict(m0, newdata = m_df)
    GRO_FLO_CO_est1[GRO_FLO_CO_est1 < 1] <- 1

    GRO_FLO_CO_gf <- GRO_FLO_CO
    floor_imputed_idx <- !is.finite(GRO_FLO_CO_gf) & is.finite(GRO_FLO_CO_est1)
    GRO_FLO_CO_gf[floor_imputed_idx] <- GRO_FLO_CO_est1[floor_imputed_idx]
    GroundFloorSource[floor_imputed_idx] <- "height-linear-imputation"
    GroundFloorCorrectionReason[floor_imputed_idx] <- ifelse(
      GroundFloorCorrectionReason[floor_imputed_idx] == "extreme-gis-floor-invalidated",
      "extreme-gis-floor-invalidated-height-imputed",
      "all-reported-floor-fields-missing-height-imputed"
    )
    GroundFloorConfidence[floor_imputed_idx] <- "model-height-imputed"
    message(
      "[Ground floor provenance] ", REGION_NAME_in,
      " | title-consensus-auto=", sum(cross_field_floor),
      " | extreme-title=", sum(extreme_with_title),
      " | extreme-imputed=", sum(extreme_without_title & floor_imputed_idx),
      " | registry-fallback=", sum(fill1_idx | fill2_idx),
      " | height-imputed=", sum(floor_imputed_idx)
    )
    if (RUN_EXTRA_DIAGNOSTICS) print(summary(GRO_FLO_CO_gf))

    NetArea_RF_fname <- paste0(path_MART_GIS, REGION_NAME_in, "_buildingSHP_NetArea_RF_v", VER, ".Rds")
    NetArea_file_exists <- file.exists(NetArea_RF_fname)
    if (REBUILD_MI_FROM_SCRATCH) {
      NetArea_file_exists <- FALSE
    }

    RegistryGFA_Raw <- NetArea
    RegistryGFA_Corrected <- NetArea
    RegistryGFAAllocated <- NetArea
    RegistryGFACorrection <- ifelse(is.finite(NetArea), "as-reported", "missing")
    RegistryGFACorrectionEvidence <- ifelse(is.finite(NetArea), "not-needed", "missing")
    GFAAllocationPKCount <- rep(1L, nrow(buildingSHP_in))
    GFAAllocationShare <- rep(1, nrow(buildingSHP_in))
    GFAAllocationSource <- rep("legacy", nrow(buildingSHP_in))
    GFAGroupTarget_m2 <- NetArea
    NetAreaSource <- ifelse(is.finite(NetArea), "registry", "rf-gapfill")

    if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      independent_gfa <- get_numeric_coalesce_rows(
        buildingSHP_in,
        c(
          "총_동_연면적(㎡)", "총_동_연면적...",
          "용적_률_산정_연면적(㎡)", "용적_률_산정_연면적..."
        ),
        positive_only = TRUE
      )$value
      gfa_fix <- correct_registry_gfa_decimal(
        gfa = RegistryGFA_Raw,
        area_poly = buildingSHP_in$AREA_POLY,
        floor_count = GRO_FLO_CO_gf,
        independent_gfa = independent_gfa,
        raw_text = NetAreaRawText,
        building_pk = buildingSHP_in$Building_PK,
        floor_denominator = floor_info$denominator_m2
      )
      RegistryGFA_Corrected <- gfa_fix$value
      RegistryGFACorrection <- gfa_fix$action
      RegistryGFACorrectionEvidence <- gfa_fix$evidence
      floor_title_main_use_code <- floor_info$title_main_use_code
      floor_info <- sanitize_residential_floor_inputs(
        floor_info = floor_info,
        registry_gfa = RegistryGFA_Corrected,
        area_poly = buildingSHP_in$AREA_POLY,
        floor_count = GRO_FLO_CO_gf,
        building_pk = buildingSHP_in$Building_PK
      )
      floor_info[, title_main_use_code := floor_title_main_use_code]
      floor_info <- apply_title_main_use_floor_zero_fallback(
        floor_info,
        gpkg_title_main_use_code = buildingSHP_in$주_용도_코드
      )

      allocation <- allocate_title_gfa_once(
        building_pk = buildingSHP_in$Building_PK,
        registry_gfa = RegistryGFA_Corrected,
        area_poly = buildingSHP_in$AREA_POLY,
        floor_count = GRO_FLO_CO_gf,
        minimum_group_gfa = floor_info$denominator_m2
      )
      NetArea_observed <- allocation$observed_allocated_gfa
      RegistryGFAAllocated <- NetArea_observed
      GFAAllocationPKCount <- allocation$pk_n
      GFAAllocationShare <- allocation$allocation_share
      GFAAllocationSource <- allocation$allocation_source
      GFAGroupTarget_m2 <- allocation$group_target_gfa

      predictor_df <- data.table::data.table(
        AreaPoly = suppressWarnings(as.numeric(buildingSHP_in$AREA_POLY)),
        GRO_FLO_CO_gf = suppressWarnings(as.numeric(GRO_FLO_CO_gf)),
        Height_best = suppressWarnings(as.numeric(Height_best))
      )
      predictor_df[!is.finite(AreaPoly) | AreaPoly <= 0, AreaPoly := NA_real_]
      predictor_df[!is.finite(GRO_FLO_CO_gf) | GRO_FLO_CO_gf <= 0, GRO_FLO_CO_gf := NA_real_]
      predictor_df[!is.finite(Height_best) | Height_best <= 0, Height_best := NA_real_]
      predictor_df[is.na(Height_best) & is.finite(GRO_FLO_CO_gf), Height_best := GRO_FLO_CO_gf * 3]

      match_source <- as.character(buildingSHP_in$MATCH_SRC)
      reliable_match <- match_source %in% c("KEY1", "BUN_JI", "BUN_JI_BDNAME")
      reliable_train <- is.finite(NetArea_observed) & NetArea_observed > 0 &
        is.finite(RegistryGFA_Corrected) & RegistryGFA_Corrected > 0 &
        GFAAllocationPKCount == 1L & reliable_match &
        RegistryGFACorrection != "ambiguous-repredict"

      if (!NetArea_file_exists) {
        predictor_medians <- vapply(predictor_df, function(z) {
          z <- z[reliable_train & is.finite(z)]
          if (length(z)) stats::median(z) else NA_real_
        }, numeric(1))
        for (nm in names(predictor_medians)) {
          if (!is.finite(predictor_medians[[nm]])) {
            z <- predictor_df[[nm]][is.finite(predictor_df[[nm]])]
            predictor_medians[[nm]] <- if (length(z)) stats::median(z) else 1
          }
        }
        predictor_complete <- data.table::copy(predictor_df)
        for (nm in names(predictor_medians)) {
          predictor_complete[!is.finite(get(nm)), (nm) := predictor_medians[[nm]]]
        }
        train_idx <- reliable_train & complete.cases(predictor_complete)
        if (sum(train_idx) < 1000L) {
          warning(REGION_NAME_in, ": fewer than 1,000 reliable 1:1 GFA training rows; using all unique observed rows")
          train_idx <- is.finite(NetArea_observed) & NetArea_observed > 0 &
            GFAAllocationPKCount == 1L & complete.cases(predictor_complete)
        }
        train_df <- data.frame(
          NetArea = NetArea_observed[train_idx],
          predictor_complete[train_idx]
        )
        print("Modelling allocated Net Area using observed clean 1:1 title matches")
        system.time({
          m_NetArea <- ranger(
            NetArea ~ AreaPoly + GRO_FLO_CO_gf + Height_best,
            data = train_df,
            num.threads = as.integer(N_WORKERS),
            seed = set_stage_seed("netarea-ranger-pk-clean", REGION_NAME_in, offset = 202L)
          )
        })
        netarea_artifact <- list(
          schema = "netarea-title-pk-volume-observed-only-v1",
          model = m_NetArea,
          predictor_medians = predictor_medians,
          n_train = sum(train_idx),
          reliable_match_sources = c("KEY1", "BUN_JI", "BUN_JI_BDNAME")
        )
        saveRDS(netarea_artifact, NetArea_RF_fname, version = 3)
      } else {
        netarea_artifact <- readRDS(NetArea_RF_fname)
        if (!is.list(netarea_artifact) ||
            !identical(netarea_artifact$schema, "netarea-title-pk-volume-observed-only-v1")) {
          stop("Incompatible corrected NetArea cache: ", NetArea_RF_fname)
        }
        m_NetArea <- netarea_artifact$model
        predictor_medians <- netarea_artifact$predictor_medians
        predictor_complete <- data.table::copy(predictor_df)
        for (nm in names(predictor_medians)) {
          predictor_complete[!is.finite(get(nm)), (nm) := predictor_medians[[nm]]]
        }
      }

      NetArea_est1 <- predict(
        m_NetArea,
        data = predictor_complete,
        num.threads = as.integer(N_WORKERS)
      )$predictions
      NetArea_est1[!is.finite(NetArea_est1) | NetArea_est1 <= 0] <- NA_real_
      NetArea_gf <- NetArea_observed
      missing_area <- !is.finite(NetArea_gf) | NetArea_gf <= 0
      NetArea_gf[missing_area] <- NetArea_est1[missing_area]
      area_poly_num <- suppressWarnings(as.numeric(buildingSHP_in$AREA_POLY))
      floor_min <- missing_area & is.finite(area_poly_num) & area_poly_num > 0
      NetArea_gf[floor_min] <- pmax(NetArea_gf[floor_min], area_poly_num[floor_min], na.rm = TRUE)
      NetAreaSource <- ifelse(missing_area, "rf-observed-only", GFAAllocationSource)
      NetArea_gf[!is.finite(NetArea_gf) | NetArea_gf <= 0] <- NA_real_
      if (any(NetArea_gf > 1e6, na.rm = TRUE)) {
        stop(REGION_NAME_in, ": corrected NetArea still exceeds 1,000,000 m2")
      }
      message(
        "[GFA correction] ", REGION_NAME_in,
        " | decimal-/1000=", sum(RegistryGFACorrection == "divide-1000-validated"),
        " | ambiguous-repredict=", sum(RegistryGFACorrection == "ambiguous-repredict"),
        " | duplicate-title-rows=", sum(GFAAllocationPKCount > 1L),
        " | model-filled=", sum(missing_area),
        " | train-n=", if (exists("netarea_artifact")) netarea_artifact$n_train else NA_integer_
      )
    } else {
      m1_df <- data.frame(cbind(NetArea, AreaPoly = buildingSHP_in$AREA_POLY, GRO_FLO_CO_gf, Height_best))

      set_stage_seed("netarea-mice", REGION_NAME_in, offset = 201L)
      imp <- mice(m1_df, m = 1, method = "pmm", maxit = 5, printFlag = FALSE)
      completed <- complete(imp, 1)
      m1_df <- as.data.table(completed)

      if (!NetArea_file_exists) {
        print("Modelling Net Area using RF")
        system.time({
          m_NetArea <- ranger(
            NetArea ~ AreaPoly + GRO_FLO_CO_gf + Height_best,
            data = m1_df,
            num.threads = as.integer(N_WORKERS),
            seed = set_stage_seed("netarea-ranger", REGION_NAME_in, offset = 202L)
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
      NetArea_gf <- pmax_robust(NetArea_gf, buildingSHP_in$AREA_POLY)
      NetArea_gf[NetArea_gf <= 0] <- NA
    }

    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(is.na(NetArea_gf)))
      print(summary(NetArea_gf))
    }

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

    MF_YN <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      MF_YN_exact
    } else {
      str_starts(buildingSHP_in$BDTYP_CD, pattern = "02")
    }
    MF_YN[is.na(MF_YN)] <- FALSE
    HI_YN <- GRO_FLO_CO_gf > 5
    HI_YN[is.na(HI_YN)] <- FALSE

    SF_Title_InclExtra_YN <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      SF_YN_exact
    } else {
      str_starts(buildingSHP_in$BDTYP_CD, pattern = "01")
    }
    SF_Title_InclExtra_YN[is.na(SF_Title_InclExtra_YN)] <- FALSE

    Resid_Title_YN <- as.numeric(buildingSHP_in$BDTYP_CD) %in% Res_Standard
    Resid_Title_InclExtra_YN <- SF_Title_InclExtra_YN | MF_YN
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(buildingSHP_in$주_용도_코드_명 == "공동주택"))
      print(table(Resid_Title_YN))
      print(table(Resid_Title_InclExtra_YN))
    }

    FloorResidentialDenominator_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorTitleMainUseCode <- rep(NA_character_, nrow(buildingSHP_in))
    FloorTitleMainResidentialYN <- rep(FALSE, nrow(buildingSHP_in))
    FloorTitleMainUseZeroFallbackYN <- rep(FALSE, nrow(buildingSHP_in))
    FloorMainUseResidential_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorOtherUseResidential_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorResidentialNumeratorProxy_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorResidentialNumeratorUpper_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorResidentialDenominatorRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorMainUseResidentialRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorOtherUseResidentialRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorResidentialNumeratorProxyRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorResidentialNumeratorUpperRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    FloorResidentialAreaCorrection <- rep("legacy", nrow(buildingSHP_in))
    ResidentialFloorRatioCorrected <- rep(NA_real_, nrow(buildingSHP_in))
    ResidentialFloorRatioUpper <- rep(NA_real_, nrow(buildingSHP_in))
    ResidentialFloorRatioSource <- rep("legacy", nrow(buildingSHP_in))
    AbovegroundFloorCoverageRatio <- rep(NA_real_, nrow(buildingSHP_in))
    ResidentialEffectiveArea_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    ResidentialEffectiveAreaUpper_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    StockResidentialRatioCorrected <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorMainUseResidentialRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorOtherUseResidentialRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorMainUseResidentialCorrected_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorOtherUseResidentialCorrected_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialNumeratorProxyRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialNumeratorProxyCorrectedUncapped_m2 <-
      rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialNumeratorUpperRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialNumeratorUpperCorrectedUncapped_m2 <-
      rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialNumeratorProxy_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialNumeratorUpper_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialDenominator_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialAllocationTarget_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialDenominatorSource <- rep("not-applied", nrow(buildingSHP_in))
    AllFloorResidentialRatio <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialRatioUpper <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialArchetypeFull_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorNonResidentialDenominator_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialResidualProxyRaw_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialResidualProxy_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorResidentialResidualUpper_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorNonResidentialResidualRatio <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorNonResidentialResidualRatioUpper <- rep(NA_real_, nrow(buildingSHP_in))
    AllFloorMixedArchetypeTitleYN <- rep(FALSE, nrow(buildingSHP_in))
    AllFloorResidentialEvidenceBelowFullYN <- rep(FALSE, nrow(buildingSHP_in))
    AllFloorResidentialNumeratorCappedYN <- rep(FALSE, nrow(buildingSHP_in))
    AllFloorResidentialAreaCorrection <- rep("not-applied", nrow(buildingSHP_in))
    ResidentialAttributionSource <- rep("legacy", nrow(buildingSHP_in))
    SubmittedFormulaVersion <- rep(NA_character_, nrow(buildingSHP_in))
    SubmittedFormulaContract <- rep(NA_character_, nrow(buildingSHP_in))
    SubmittedFormulaArchetypeRule <- rep(NA_character_, nrow(buildingSHP_in))
    SubmittedFormulaArchetype <- rep(NA_character_, nrow(buildingSHP_in))
    SubmittedFormulaTitleRowCount <- rep(NA_integer_, nrow(buildingSHP_in))
    SubmittedFormulaDuplicateTitleYN <- rep(FALSE, nrow(buildingSHP_in))
    SubmittedFormulaMainResidentialOverground_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaOtherResidentialOverground_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaF_AG_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaTitleMainZeroFloorFallbackYN <- rep(FALSE, nrow(buildingSHP_in))
    SubmittedFormulaNumeratorSource <- rep(NA_character_, nrow(buildingSHP_in))
    SubmittedFormulaBaseTotalGFA_D_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaBaseTotalGFASource <- rep(NA_character_, nrow(buildingSHP_in))
    SubmittedFormulaVerifiedOvergroundDenominator_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaDenominatorUsed_m2 <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaDenominatorSource <- rep(NA_character_, nrow(buildingSHP_in))
    SubmittedFormulaExactResidentialTitleYN <- rep(FALSE, nrow(buildingSHP_in))
    SubmittedFormulaExactResidentialTitleAnyYN <- rep(FALSE, nrow(buildingSHP_in))
    SubmittedFormulaExactResidentialTitleConflictYN <- rep(FALSE, nrow(buildingSHP_in))
    SubmittedFormulaRatioRaw <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaRatioClippedYN <- rep(FALSE, nrow(buildingSHP_in))
    SubmittedFormulaGapfillScaleVsBase <- rep(NA_real_, nrow(buildingSHP_in))
    SubmittedFormulaEffectiveAreaIdentityError_m2 <- rep(NA_real_, nrow(buildingSHP_in))

    if (CORRECTED_ALLOCATION_RUN) {
      FloorResidentialDenominator_m2 <- floor_info$denominator_m2
      FloorTitleMainUseCode <- floor_info$title_main_use_code
      FloorTitleMainResidentialYN <- floor_info$title_main_residential
      FloorTitleMainUseZeroFallbackYN <-
        floor_info$title_main_use_zero_floor_fallback
      FloorMainUseResidential_m2 <- floor_info$main_residential_m2
      FloorOtherUseResidential_m2 <- floor_info$other_residential_m2
      FloorResidentialNumeratorProxy_m2 <- floor_info$numerator_proxy_m2
      FloorResidentialNumeratorUpper_m2 <- floor_info$numerator_upper_m2
      FloorResidentialDenominatorRaw_m2 <- floor_info$denominator_raw_m2
      FloorMainUseResidentialRaw_m2 <- floor_info$main_residential_raw_m2
      FloorOtherUseResidentialRaw_m2 <- floor_info$other_residential_raw_m2
      FloorResidentialNumeratorProxyRaw_m2 <- floor_info$numerator_proxy_raw_m2
      FloorResidentialNumeratorUpperRaw_m2 <- floor_info$numerator_upper_raw_m2
      FloorResidentialAreaCorrection <- floor_info$floor_area_correction
      denominator_valid <- floor_info$denominator_valid
      title_main_residential <- FloorTitleMainResidentialYN
      fallback_residential <- Resid_Title_YN | title_main_residential

      # Reverse-completeness invariant for the upstream zero-floor selection.
      # The lookup title code has priority; the GPKG title code is consulted
      # only when the lookup code is blank.  Every qualifying row must be
      # flagged, and every flagged row must qualify under that same predicate.
      expected_effective_title_residential <-
        resolve_effective_title_main_residential(
          lookup_code = FloorTitleMainUseCode,
          gpkg_code = buildingSHP_in$주_용도_코드
        )
      expected_zero_floor_fallback <- denominator_valid &
        expected_effective_title_residential &
        (!is.finite(FloorMainUseResidential_m2) |
           FloorMainUseResidential_m2 <= 0) &
        (!is.finite(FloorOtherUseResidential_m2) |
           FloorOtherUseResidential_m2 <= 0)
      zero_floor_reverse_mismatch <- xor(
        FloorTitleMainUseZeroFallbackYN,
        expected_zero_floor_fallback
      )
      zero_floor_reverse_mismatch[is.na(zero_floor_reverse_mismatch)] <- TRUE
      if (any(zero_floor_reverse_mismatch)) {
        stop(
          REGION_NAME_in,
          ": title-main zero-floor fallback reverse-completeness failed at ",
          sum(zero_floor_reverse_mismatch), " row(s)"
        )
      }

      ResidentialFloorRatioCorrected[denominator_valid] <- pmin(
        1,
        pmax(
          0,
          FloorResidentialNumeratorProxy_m2[denominator_valid] /
            FloorResidentialDenominator_m2[denominator_valid]
        )
      )
      ResidentialFloorRatioUpper[denominator_valid] <- pmin(
        1,
        pmax(
          0,
          FloorResidentialNumeratorUpper_m2[denominator_valid] /
            FloorResidentialDenominator_m2[denominator_valid]
        )
      )
      fallback_idx <- !denominator_valid & fallback_residential
      ResidentialFloorRatioCorrected[fallback_idx] <- NA_real_
      ResidentialFloorRatioUpper[fallback_idx] <- NA_real_
      ResidentialFloorRatioCorrected[!is.finite(ResidentialFloorRatioCorrected)] <- 0
      ResidentialFloorRatioUpper[!is.finite(ResidentialFloorRatioUpper)] <- 0
      AbovegroundFloorCoverageRatio <- FloorResidentialDenominator_m2 / GFAGroupTarget_m2
      AbovegroundFloorCoverageRatio[!is.finite(AbovegroundFloorCoverageRatio)] <- NA_real_

      # Direct area conservation: for a title PK with floor data, distribute the
      # title-level residential above-ground area itself. Do not multiply an
      # above-ground use share by total (basement-inclusive) GFA.
      ResidentialEffectiveArea_m2[denominator_valid] <-
        FloorResidentialNumeratorProxy_m2[denominator_valid] *
          GFAAllocationShare[denominator_valid]
      ResidentialEffectiveAreaUpper_m2[denominator_valid] <-
        FloorResidentialNumeratorUpper_m2[denominator_valid] *
          GFAAllocationShare[denominator_valid]
      ResidentialEffectiveArea_m2[fallback_idx] <- NetArea_gf[fallback_idx]
      ResidentialEffectiveAreaUpper_m2[fallback_idx] <- NetArea_gf[fallback_idx]
      ResidentialEffectiveArea_m2[!is.finite(ResidentialEffectiveArea_m2) |
                                    ResidentialEffectiveArea_m2 < 0] <- 0
      ResidentialEffectiveAreaUpper_m2[!is.finite(ResidentialEffectiveAreaUpper_m2) |
                                         ResidentialEffectiveAreaUpper_m2 < 0] <- 0
      StockResidentialRatioCorrected <- ResidentialEffectiveArea_m2 / NetArea_gf
      StockResidentialRatioCorrected[!is.finite(StockResidentialRatioCorrected) |
                                       StockResidentialRatioCorrected < 0] <- 0
      if (any(StockResidentialRatioCorrected > 1 + 1e-8, na.rm = TRUE)) {
        stop(REGION_NAME_in, ": directly conserved residential area exceeds corrected total GFA")
      }
      StockResidentialRatioCorrected <- pmin(1, StockResidentialRatioCorrected)

      ResidentialFloorRatioSource[denominator_valid] <- "floor-pmax-proxy-direct-area"
      ResidentialFloorRatioSource[FloorTitleMainUseZeroFallbackYN] <-
        "floor-title-main-use-zero-fallback-direct-area"
      ResidentialFloorRatioSource[fallback_idx] <- "missing-floor-title-code-fallback"
      ResidentialFloorRatioSource[!denominator_valid & !fallback_residential] <- "no-residential-evidence"

      if (any(FloorResidentialNumeratorProxy_m2 > FloorResidentialDenominator_m2 + 1e-8, na.rm = TRUE)) {
        stop(REGION_NAME_in, ": residential floor numerator exceeds actual overground denominator")
      }
      pk_qc <- trimws(as.character(buildingSHP_in$Building_PK))
      pk_qc[is.na(pk_qc) | !nzchar(pk_qc)] <- NA_character_
      qc_dt <- data.table::data.table(
        pk = pk_qc,
        valid = denominator_valid,
        expected = FloorResidentialNumeratorProxy_m2,
        allocated = ResidentialEffectiveArea_m2,
        allocation_share = GFAAllocationShare
      )
      qc_by_pk <- qc_dt[valid & !is.na(pk), .(
        n = .N,
        expected = max(expected, na.rm = TRUE),
        expected_min = min(expected, na.rm = TRUE),
        allocated = sum(allocated, na.rm = TRUE),
        share_sum = sum(allocation_share, na.rm = TRUE)
      ), by = pk]
      qc_by_pk[, error_m2 := allocated - expected]
      max_conservation_error <- if (nrow(qc_by_pk)) {
        max(abs(qc_by_pk$error_m2), na.rm = TRUE)
      } else {
        0
      }
      if (!is.finite(max_conservation_error) || max_conservation_error > 1e-5) {
        worst <- qc_by_pk[which.max(abs(error_m2))]
        stop(
          REGION_NAME_in,
          ": PK residential-area conservation failed; pk=", worst$pk,
          ", n=", worst$n,
          ", expected-range=", worst$expected_min, "..", worst$expected,
          ", share-sum=", worst$share_sum,
          ", allocated=", worst$allocated,
          ", error-m2=", worst$error_m2
        )
      }

      Resid_Floor_YN <- denominator_valid & ResidentialEffectiveArea_m2 > 0
      ResidentialYN <- ResidentialEffectiveArea_m2 > 0
      message(
        "[Residential floor allocation] ", REGION_NAME_in,
        " | partial=", sum(ResidentialFloorRatioCorrected > 0 & ResidentialFloorRatioCorrected < 1),
        " | floor-zero=", sum(denominator_valid & ResidentialFloorRatioCorrected == 0),
        " | title-main zero-floor fallback=", sum(FloorTitleMainUseZeroFallbackYN),
        " | missing-floor fallback=", sum(fallback_idx),
        " | direct-area m2=", round(sum(ResidentialEffectiveArea_m2)),
        " | PK conservation max-error m2=", signif(max_conservation_error, 4),
        " | proxy-upper area gap m2=", round(sum(
          FloorResidentialNumeratorUpper_m2 - FloorResidentialNumeratorProxy_m2,
          na.rm = TRUE
        ))
      )
    } else {
      Resid_Main_YN <- buildingSHP_in$MainUse_Residential_AreaPerc > RESIDENTIAL_TH
      Resid_Other_YN <- buildingSHP_in$OtherUse_Residential_AreaPerc > RESIDENTIAL_TH
      Resid_Floor_YN <- Resid_Main_YN | Resid_Other_YN
      ResidentialYN <- Resid_Floor_YN
      ResidentialYN[is.na(ResidentialYN)] <- Resid_Title_YN[is.na(ResidentialYN)]
      StockResidentialRatioCorrected <- rep(NA_real_, nrow(buildingSHP_in))
    }
    if (RUN_EXTRA_DIAGNOSTICS) print(table(Resid_Title_YN, Resid_Floor_YN))

    ResidentialFloorConfirmedYN <- is.finite(FloorResidentialDenominator_m2) &
      FloorResidentialDenominator_m2 > 0 &
      is.finite(FloorResidentialNumeratorProxy_m2) &
      FloorResidentialNumeratorProxy_m2 > 0 &
      is.finite(ResidentialEffectiveArea_m2) &
      ResidentialEffectiveArea_m2 > 0
    ResidentialFloorConfirmedYN[is.na(ResidentialFloorConfirmedYN)] <- FALSE
    if (CORRECTED_ALLOCATION_RUN) {
      archetype_resolution <- resolve_corrected_archetype(
        mf_exact = MF_YN,
        sf_exact = SF_Title_InclExtra_YN,
        high_floor = HI_YN,
        pc_structure = PC_YN,
        title_main_use_code = FloorTitleMainUseCode,
        residential_floor_confirmed = ResidentialFloorConfirmedYN
      )
      ArcheType <- archetype_resolution$ArcheType
      ArchetypeAssignmentSource <- archetype_resolution$ArchetypeAssignmentSource
      ArchetypeOutOfSupportYN <- archetype_resolution$ArchetypeOutOfSupportYN
      ArchetypeUseFloorConflictYN <- archetype_resolution$ArchetypeUseFloorConflictYN
      MIModelFamily <- archetype_resolution$MIModelFamily
      ExactSFHighYN <- archetype_resolution$ExactSFHighYN
      ExactSFHighToMFYN <- archetype_resolution$ExactSFHighToMFYN
      ExactSFHighToMixedYN <- archetype_resolution$ExactSFHighToMixedYN
      ExactSFHighToSFOOSYN <- archetype_resolution$ExactSFHighToSFOOSYN
      TitleMainUseClass <- archetype_resolution$TitleMainUseClass
      if (any(ExactSFHighYN & ArcheType == "NonResidential" &
              !ExactSFHighToMixedYN)) {
        stop(REGION_NAME_in, ": exact-SF high-rise fell through to NonResidential")
      }
      message(
        "[Exact SF-high resolution] ", REGION_NAME_in,
        " | target=", sum(ExactSFHighYN),
        " | title-mf=", sum(ExactSFHighToMFYN),
        " | title-other-resfloor-mixed=", sum(ExactSFHighToMixedYN),
        " | sf-clipped-oos=", sum(ExactSFHighToSFOOSYN),
        " | bad-fallthrough=", sum(
          ExactSFHighYN & ArcheType == "NonResidential" &
            !ExactSFHighToMixedYN
        )
      )
    } else {
      ArcheType <- ifelse(MF_YN, "MF-WL-low", "NonResidential")
      ArcheType[MF_YN & HI_YN] <- "MF-WL-high"
      ArcheType[SF_Title_InclExtra_YN & (!HI_YN)] <- "SF-WL-low"
      ArcheType[MF_YN & PC_YN] <- "MF-PC-low"
      ArchetypeAssignmentSource <- rep("legacy-rule", nrow(buildingSHP_in))
      ArchetypeOutOfSupportYN <- rep(FALSE, nrow(buildingSHP_in))
      ArchetypeUseFloorConflictYN <- rep(FALSE, nrow(buildingSHP_in))
      MIModelFamily <- rep("legacy", nrow(buildingSHP_in))
      ExactSFHighYN <- SF_Title_InclExtra_YN & HI_YN
      ExactSFHighToMFYN <- rep(FALSE, nrow(buildingSHP_in))
      ExactSFHighToMixedYN <- rep(FALSE, nrow(buildingSHP_in))
      ExactSFHighToSFOOSYN <- rep(FALSE, nrow(buildingSHP_in))
      TitleMainUseClass <- classify_title_main_use(FloorTitleMainUseCode)
    }

    if (identical(STOCK_RATIO_MODE, "submitted-aboveground-base-share")) {
      # Submitted Methods equation:
      #   residential-attributed above-ground GFA =
      #     NetArea_gf * (F_AG / D_base)
      # where F_AG is the sanitized pmax of the two above-ground residential
      # components and D_base is the physically reconciled pre-gap title GFA.
      # The same
      # title ratio applies to SF, MF, and mixed/non-residential archetypes.
      # Model-filled NetArea_gf is deliberately excluded from the denominator.
      base_total_gfa_valid <-
        GFAAllocationSource != "model-required" &
        is.finite(GFAGroupTarget_m2) & GFAGroupTarget_m2 > 0
      SubmittedBaseTotalGFA_m2 <- rep(NA_real_, nrow(buildingSHP_in))
      SubmittedBaseTotalGFA_m2[base_total_gfa_valid] <-
        GFAGroupTarget_m2[base_total_gfa_valid]
      SubmittedBaseTotalGFASource <- rep("unavailable-model-required", nrow(buildingSHP_in))
      SubmittedBaseTotalGFASource[base_total_gfa_valid] <- paste0(
        "pre-gap-title-target:",
        GFAAllocationSource[base_total_gfa_valid]
      )
      SubmittedMainResidentialOverground_m2 <- FloorMainUseResidential_m2
      SubmittedOtherResidentialOverground_m2 <- FloorOtherUseResidential_m2
      no_verified_floor_record <-
        !is.finite(FloorResidentialDenominator_m2) |
        FloorResidentialDenominator_m2 <= 0
      SubmittedMainResidentialOverground_m2[no_verified_floor_record] <- NA_real_
      SubmittedOtherResidentialOverground_m2[no_verified_floor_record] <- NA_real_

      attribution <- build_v458_submitted_formula_attribution(
        building_pk = buildingSHP_in$Building_PK,
        main_residential_overground_m2 = SubmittedMainResidentialOverground_m2,
        other_residential_overground_m2 = SubmittedOtherResidentialOverground_m2,
        base_total_gfa_m2 = SubmittedBaseTotalGFA_m2,
        base_total_gfa_source = SubmittedBaseTotalGFASource,
        verified_overground_denominator_m2 = FloorResidentialDenominator_m2,
        netarea_gf_m2 = NetArea_gf,
        archetype = ArcheType,
        exact_residential_title_yn = fallback_residential,
        title_main_zero_floor_fallback_yn = FloorTitleMainUseZeroFallbackYN
      )
      SubmittedFormulaVersion <- attribution$SubmittedFormulaVersion
      SubmittedFormulaContract <- attribution$SubmittedFormulaContract
      SubmittedFormulaArchetypeRule <- attribution$SubmittedFormulaArchetypeRule
      SubmittedFormulaArchetype <- attribution$SubmittedFormulaArchetype
      SubmittedFormulaTitleRowCount <- attribution$SubmittedFormulaTitleRowCount
      SubmittedFormulaDuplicateTitleYN <- attribution$SubmittedFormulaDuplicateTitleYN
      SubmittedFormulaMainResidentialOverground_m2 <-
        attribution$SubmittedFormulaMainResidentialOverground_m2
      SubmittedFormulaOtherResidentialOverground_m2 <-
        attribution$SubmittedFormulaOtherResidentialOverground_m2
      SubmittedFormulaF_AG_m2 <- attribution$SubmittedFormulaF_AG_m2
      SubmittedFormulaTitleMainZeroFloorFallbackYN <-
        attribution$SubmittedFormulaTitleMainZeroFloorFallbackYN
      SubmittedFormulaNumeratorSource <- attribution$SubmittedFormulaNumeratorSource
      SubmittedFormulaBaseTotalGFA_D_m2 <-
        attribution$SubmittedFormulaBaseTotalGFA_D_m2
      SubmittedFormulaBaseTotalGFASource <-
        attribution$SubmittedFormulaBaseTotalGFASource
      SubmittedFormulaVerifiedOvergroundDenominator_m2 <-
        attribution$SubmittedFormulaVerifiedOvergroundDenominator_m2
      SubmittedFormulaDenominatorUsed_m2 <-
        attribution$SubmittedFormulaDenominatorUsed_m2
      SubmittedFormulaDenominatorSource <-
        attribution$SubmittedFormulaDenominatorSource
      SubmittedFormulaExactResidentialTitleYN <-
        attribution$SubmittedFormulaExactResidentialTitleYN
      SubmittedFormulaExactResidentialTitleAnyYN <-
        attribution$SubmittedFormulaExactResidentialTitleAnyYN
      SubmittedFormulaExactResidentialTitleConflictYN <-
        attribution$SubmittedFormulaExactResidentialTitleConflictYN
      SubmittedFormulaRatioRaw <- attribution$SubmittedFormulaRatioRaw
      SubmittedFormulaRatioClippedYN <- attribution$SubmittedFormulaRatioClippedYN
      SubmittedFormulaGapfillScaleVsBase <-
        attribution$SubmittedFormulaGapfillScaleVsBase
      SubmittedFormulaEffectiveAreaIdentityError_m2 <-
        attribution$SubmittedFormulaEffectiveAreaIdentityError_m2
      ResidentialAttributionSource <- attribution$ResidentialAttributionSource
      StockResidentialRatioCorrected <- attribution$StockResidentialRatioCorrected
      ResidentialEffectiveArea_m2 <- attribution$ResidentialEffectiveArea_m2
      ResidentialEffectiveAreaUpper_m2 <- ResidentialEffectiveArea_m2
      ResidentialYN <- ResidentialEffectiveArea_m2 > 0

      formula_rows <- is.finite(SubmittedFormulaBaseTotalGFA_D_m2) &
        SubmittedFormulaF_AG_m2 > 0
      missing_floor_residential <-
        SubmittedFormulaDenominatorSource == "missing-floor-residential-title-fallback"
      no_residential_evidence <-
        SubmittedFormulaDenominatorSource == "no-residential-evidence"
      partial_ratio <- StockResidentialRatioCorrected > 0 &
        StockResidentialRatioCorrected < 1
      if (!any(partial_ratio)) {
        stop(REGION_NAME_in, ": submitted formula produced no partial residential ratios")
      }
      if (any(abs(
        ResidentialEffectiveArea_m2 - NetArea_gf * StockResidentialRatioCorrected
      ) > 1e-5, na.rm = TRUE)) {
        stop(REGION_NAME_in, ": submitted-formula effective-area identity failed")
      }
      if (any(abs(
        StockResidentialRatioCorrected[formula_rows] -
          pmin(1, SubmittedFormulaF_AG_m2[formula_rows] /
            SubmittedFormulaBaseTotalGFA_D_m2[formula_rows])
      ) > 1e-8, na.rm = TRUE)) {
        stop(REGION_NAME_in, ": submitted-formula F_AG/D identity failed")
      }
      message(
        "[Residential submitted formula] ", REGION_NAME_in,
        " | formula rows=", sum(formula_rows),
        " | partial ratios=", sum(partial_ratio),
        " | missing-floor residential fallback=", sum(missing_floor_residential),
        " | no-residential-evidence=", sum(no_residential_evidence),
        " | ratio-clipped=", sum(SubmittedFormulaRatioClippedYN),
        " | base-area m2=", round(sum(
          RegistryGFAAllocated * StockResidentialRatioCorrected,
          na.rm = TRUE
        )),
        " | gap-filled area m2=", round(sum(ResidentialEffectiveArea_m2, na.rm = TRUE))
      )
    } else if (identical(STOCK_RATIO_MODE, "allfloor-share-total-gfa")) {
      required_allfloor_cols <- c(
        "MainUse_Residential_m2",
        "OtherUse_Residential_m2"
      )
      missing_allfloor_cols <- setdiff(required_allfloor_cols, names(buildingSHP_in))
      if (length(missing_allfloor_cols)) {
        stop(
          REGION_NAME_in,
          ": missing required all-floor residential-area field(s): ",
          paste(missing_allfloor_cols, collapse = ",")
        )
      }
      attribution <- build_v457_residential_attribution(
        building_pk = buildingSHP_in$Building_PK,
        main_residential_allfloor_m2 = get_numeric_col(
          buildingSHP_in,
          c("MainUse_Residential_m2"),
          default = 0,
          warn_label = "all-floor main-use residential area"
        ),
        other_residential_allfloor_m2 = get_numeric_col(
          buildingSHP_in,
          c("OtherUse_Residential_m2"),
          default = 0,
          warn_label = "all-floor other-use residential area"
        ),
        group_total_gfa_m2 = GFAGroupTarget_m2,
        netarea_gf_m2 = NetArea_gf,
        archetype = ArcheType
      )
      AllFloorMainUseResidentialRaw_m2 <-
        attribution$AllFloorMainUseResidentialRaw_m2
      AllFloorOtherUseResidentialRaw_m2 <-
        attribution$AllFloorOtherUseResidentialRaw_m2
      AllFloorMainUseResidentialCorrected_m2 <-
        attribution$AllFloorMainUseResidentialCorrected_m2
      AllFloorOtherUseResidentialCorrected_m2 <-
        attribution$AllFloorOtherUseResidentialCorrected_m2
      AllFloorResidentialNumeratorProxyRaw_m2 <-
        attribution$AllFloorResidentialNumeratorProxyRaw_m2
      AllFloorResidentialNumeratorProxyCorrectedUncapped_m2 <-
        attribution$AllFloorResidentialNumeratorProxyCorrectedUncapped_m2
      AllFloorResidentialNumeratorUpperRaw_m2 <-
        attribution$AllFloorResidentialNumeratorUpperRaw_m2
      AllFloorResidentialNumeratorUpperCorrectedUncapped_m2 <-
        attribution$AllFloorResidentialNumeratorUpperCorrectedUncapped_m2
      AllFloorResidentialNumeratorProxy_m2 <-
        attribution$AllFloorResidentialNumeratorProxy_m2
      AllFloorResidentialNumeratorUpper_m2 <-
        attribution$AllFloorResidentialNumeratorUpper_m2
      AllFloorResidentialDenominator_m2 <-
        attribution$AllFloorResidentialDenominator_m2
      AllFloorResidentialAllocationTarget_m2 <-
        attribution$AllFloorResidentialAllocationTarget_m2
      AllFloorResidentialDenominatorSource <-
        attribution$AllFloorResidentialDenominatorSource
      AllFloorResidentialRatio <- attribution$AllFloorResidentialRatio
      AllFloorResidentialRatioUpper <- attribution$AllFloorResidentialRatioUpper
      AllFloorResidentialArchetypeFull_m2 <-
        attribution$AllFloorResidentialArchetypeFull_m2
      AllFloorNonResidentialDenominator_m2 <-
        attribution$AllFloorNonResidentialDenominator_m2
      AllFloorResidentialResidualProxyRaw_m2 <-
        attribution$AllFloorResidentialResidualProxyRaw_m2
      AllFloorResidentialResidualProxy_m2 <-
        attribution$AllFloorResidentialResidualProxy_m2
      AllFloorResidentialResidualUpper_m2 <-
        attribution$AllFloorResidentialResidualUpper_m2
      AllFloorNonResidentialResidualRatio <-
        attribution$AllFloorNonResidentialResidualRatio
      AllFloorNonResidentialResidualRatioUpper <-
        attribution$AllFloorNonResidentialResidualRatioUpper
      AllFloorMixedArchetypeTitleYN <-
        attribution$AllFloorMixedArchetypeTitleYN
      AllFloorResidentialEvidenceBelowFullYN <-
        attribution$AllFloorResidentialEvidenceBelowFullYN
      AllFloorResidentialNumeratorCappedYN <-
        attribution$AllFloorResidentialNumeratorCappedYN
      AllFloorResidentialAreaCorrection <-
        attribution$AllFloorResidentialAreaCorrection
      ResidentialAttributionSource <- attribution$ResidentialAttributionSource
      StockResidentialRatioCorrected <- attribution$StockResidentialRatioCorrected
      ResidentialEffectiveArea_m2 <- attribution$ResidentialEffectiveArea_m2
      ResidentialEffectiveAreaUpper_m2 <-
        attribution$ResidentialEffectiveAreaUpper_m2
      ResidentialYN <- ResidentialEffectiveArea_m2 > 0

      pure_residential <- ArcheType != "NonResidential"
      pure_residential[is.na(pure_residential)] <- FALSE
      nonresidential <- !pure_residential
      if (any(abs(StockResidentialRatioCorrected[pure_residential] - 1) > 1e-8)) {
        stop(REGION_NAME_in, ": SF/MF residential ratio is not exactly one")
      }
      if (any(abs(
        StockResidentialRatioCorrected[nonresidential] -
          AllFloorNonResidentialResidualRatio[nonresidential]
      ) > 1e-8)) {
        stop(
          REGION_NAME_in,
          ": NonResidential applied ratio differs from exact-first residual share"
        )
      }
      if (any(abs(
        ResidentialEffectiveArea_m2 -
          NetArea_gf * StockResidentialRatioCorrected
      ) > 1e-5, na.rm = TRUE)) {
        stop(REGION_NAME_in, ": total-GFA residential area identity failed")
      }
      message(
        "[Residential total-GFA attribution] ", REGION_NAME_in,
        " | residential-full rows=", sum(pure_residential),
        " | nonres-share rows=", sum(
          nonresidential & StockResidentialRatioCorrected > 0
        ),
        " | nonres-zero rows=", sum(
          nonresidential & StockResidentialRatioCorrected == 0
        ),
        " | all-floor /1000 rows=", sum(grepl(
          "divide-1000", AllFloorResidentialAreaCorrection, fixed = TRUE
        )),
        " | numerator-capped rows=", sum(AllFloorResidentialNumeratorCappedYN),
        " | mixed-archetype-title rows=", sum(AllFloorMixedArchetypeTitleYN),
        " | residential-evidence-below-full rows=",
        sum(AllFloorResidentialEvidenceBelowFullYN),
        " | effective-area m2=", round(sum(ResidentialEffectiveArea_m2, na.rm = TRUE))
      )
    } else if (identical(STOCK_RATIO_MODE, "floor-union-overground")) {
      ResidentialAttributionSource <- ResidentialFloorRatioSource
    }

    NofHouses_gf <- NofHouses
    NofHousesAllocationSource <- NofHousesSource
    NofHousesTitleCount <- rep(NA_real_, nrow(buildingSHP_in))
    NofHousesTitleSource <- rep(NA_character_, nrow(buildingSHP_in))
    NofHousesCorrectionReason <- rep("not-applicable", nrow(buildingSHP_in))
    if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      pk_raw <- trimws(as.character(buildingSHP_in$Building_PK))
      pk_blank <- is.na(pk_raw) | !nzchar(pk_raw)
      pk <- pk_raw
      pk[pk_blank] <- paste0("__ROW__", which(pk_blank))
      hh_dt <- data.table::data.table(
        row_id = seq_len(nrow(buildingSHP_in)),
        group_key = pk,
        is_blank_pk = pk_blank,
        is_mf = MF_YN,
        is_sf = SF_Title_InclExtra_YN,
        household_units = suppressWarnings(as.numeric(household_units$value)),
        room_units = suppressWarnings(as.numeric(room_units$value)),
        household_families = suppressWarnings(as.numeric(household_families$value)),
        title_main_use_code = suppressWarnings(as.integer(FloorTitleMainUseCode)),
        group_target_gfa = suppressWarnings(as.numeric(GFAGroupTarget_m2))
      )
      positive_median <- function(z) {
        z <- z[is.finite(z) & z > 0]
        if (length(z)) stats::median(z) else NA_real_
      }
      hh_group <- hh_dt[, .(
        is_blank_pk = all(is_blank_pk),
        has_mf = any(is_mf),
        has_sf = any(is_sf),
        household_units = positive_median(household_units),
        room_units = positive_median(room_units),
        household_families = positive_median(household_families),
        title_main_use_code = {
          z <- unique(title_main_use_code[is.finite(title_main_use_code)])
          if (length(z) == 1L) as.integer(z) else NA_integer_
        },
        group_target_gfa = positive_median(group_target_gfa)
      ), by = group_key]
      hh_group[, mixed_sf_mf := has_mf & has_sf]
      hh_group[, title_semantics := data.table::fifelse(
        mixed_sf_mf & title_main_use_code %in% c(1000L, 1001L, 1002L, 1003L),
        "sf",
        data.table::fifelse(
          mixed_sf_mf & title_main_use_code %in% c(2000L, 2001L, 2002L, 2003L),
          "mf",
          data.table::fifelse(mixed_sf_mf, "ambiguous", "row-unanimous")
        )
      )]
      hh_group[, household_semantics_mf :=
        (!mixed_sf_mf & has_mf) | (mixed_sf_mf & title_semantics == "mf")]
      hh_group[, household_semantics_sf :=
        (!mixed_sf_mf & !has_mf & has_sf) |
          (mixed_sf_mf & title_semantics == "sf")]
      hh_group[, ambiguous_mixed_title :=
        mixed_sf_mf & title_semantics == "ambiguous"]
      hh_group[, `:=`(
        selected_count = NA_real_,
        selected_source = NA_character_,
        correction_reason = "reported-priority"
      )]
      fill_household_choice <- function(idx, value, source) {
        fill <- idx & !is.finite(hh_group$selected_count) &
          is.finite(value) & value > 0
        if (any(fill)) {
          hh_group[fill, `:=`(
            selected_count = value[fill],
            selected_source = source
          )]
        }
      }
      fill_household_choice(hh_group$household_semantics_mf,
                            hh_group$household_units, "title-household-units")
      fill_household_choice(hh_group$household_semantics_mf,
                            hh_group$room_units, "title-room-units-fallback")
      fill_household_choice(hh_group$household_semantics_mf,
                            hh_group$household_families, "title-household-families-fallback")
      fill_household_choice(hh_group$household_semantics_sf,
                            hh_group$household_families, "title-household-families")
      fill_household_choice(hh_group$household_semantics_sf,
                            hh_group$room_units, "title-room-units-fallback")
      fill_household_choice(hh_group$household_semantics_sf,
                            hh_group$household_units, "title-household-units-fallback")
      fill_household_choice(!hh_group$has_mf & !hh_group$has_sf,
                            hh_group$room_units, "title-room-units")
      fill_household_choice(!hh_group$has_mf & !hh_group$has_sf,
                            hh_group$household_units, "title-household-units-fallback")
      fill_household_choice(!hh_group$has_mf & !hh_group$has_sf,
                            hh_group$household_families, "title-household-families-fallback")

      # A duplicated title can contain both exact SF and exact MF polygons. If
      # the title-level main-use code resolves that mix, use its household-field
      # semantics. Otherwise quarantine the predictor rather than choosing one
      # field arbitrarily; the MI model then uses its fixed archetype median.
      if (any(hh_group$ambiguous_mixed_title)) {
        hh_group[ambiguous_mixed_title == TRUE, `:=`(
          selected_count = NA_real_,
          selected_source = "ambiguous-mixed-title-use",
          correction_reason = "ambiguous-mixed-title-use"
        )]
      }

      # Two nationwide apartment titles have a clearly corrupted primary
      # household-unit field (1/2) but a plausible family-count field
      # (131/138).  Apply a declared, data-wide discordance rule rather than
      # hard-coding PKs: exact apartment title, >=20x disagreement, gross GFA
      # above 10,000 m2 per primary unit, and below 1,000 m2 per alternative.
      apartment_count_discordance <- hh_group$has_mf &
        hh_group$title_main_use_code == 2000L &
        is.finite(hh_group$household_units) & hh_group$household_units > 0 &
        is.finite(hh_group$household_families) & hh_group$household_families >= 10 &
        hh_group$household_families >= hh_group$household_units * 20 &
        is.finite(hh_group$group_target_gfa) &
        hh_group$group_target_gfa / hh_group$household_units > 10000 &
        hh_group$group_target_gfa / hh_group$household_families < 1000
      apartment_count_discordance[is.na(apartment_count_discordance)] <- FALSE
      if (any(apartment_count_discordance)) {
        hh_group$selected_count[apartment_count_discordance] <-
          hh_group$household_families[apartment_count_discordance]
        hh_group$selected_source[apartment_count_discordance] <-
          "title-household-families-cross-field"
        hh_group$correction_reason[apartment_count_discordance] <-
          "apartment-primary-count-discordance"
      }

      hh_group_idx <- match(pk, hh_group$group_key)
      NofHousesTitleCount <- hh_group$selected_count[hh_group_idx]
      NofHousesTitleSource <- hh_group$selected_source[hh_group_idx]
      NofHousesCorrectionReason <- hh_group$correction_reason[hh_group_idx]
      ambiguous_mixed_household <- hh_group$ambiguous_mixed_title[hh_group_idx]
      ambiguous_mixed_household[is.na(ambiguous_mixed_household)] <- FALSE
      title_count_available <- !pk_blank & is.finite(NofHousesTitleCount) &
        NofHousesTitleCount > 0 & is.finite(GFAAllocationShare) &
        GFAAllocationShare >= 0
      NofHouses_gf[title_count_available] <-
        NofHousesTitleCount[title_count_available] *
          GFAAllocationShare[title_count_available]
      NofHousesAllocationSource[title_count_available] <- ifelse(
        GFAAllocationPKCount[title_count_available] > 1L,
        paste0(NofHousesTitleSource[title_count_available], "-pk-conserved"),
        NofHousesTitleSource[title_count_available]
      )
      ambiguous_residential_household <- ambiguous_mixed_household &
        (MF_YN | SF_Title_InclExtra_YN)
      NofHouses_gf[ambiguous_residential_household] <- NA_real_
      NofHousesAllocationSource[ambiguous_residential_household] <-
        "ambiguous-mixed-title-use"
      # Missing residential counts remain NA. Predictor-only imputation below
      # uses the independent MI training distribution, never NetArea/count
      # reverse engineering.
      missing_residential_house <- (MF_YN | SF_Title_InclExtra_YN) &
        (!is.finite(NofHouses_gf) | NofHouses_gf <= 0)
      NofHouses_gf[missing_residential_house] <- NA_real_
      NofHousesAllocationSource[
        missing_residential_house & !ambiguous_residential_household
      ] <-
        "missing-predictor-training-median"
      message(
        "[Household title semantics] ", REGION_NAME_in,
        " | mixed-groups=", sum(hh_group$mixed_sf_mf),
        " | title-sf=", sum(hh_group$title_semantics == "sf"),
        " | title-mf=", sum(hh_group$title_semantics == "mf"),
        " | ambiguous-quarantined=", sum(hh_group$ambiguous_mixed_title)
      )
    } else {
      idx_est_households <- MF_YN & (!is.finite(NofHouses_gf) | NofHouses_gf <= 1)
      if (any(idx_est_households, na.rm = TRUE)) {
        est_households <- pmax(1, round(NetArea_gf / MF_FALLBACK_AREA_PER_HOUSE_M2))
        NofHouses_gf[idx_est_households] <- est_households[idx_est_households]
      }
    }
    AreaPerHouse <- NetArea_gf / NofHouses_gf
    AreaPerHouse[!is.finite(AreaPerHouse) | AreaPerHouse <= 0] <- NA
    AreaPerHouse_raw <- AreaPerHouse
    AreaPerHouseImputationSource <- ifelse(
      is.finite(AreaPerHouse),
      "reported-household-derived",
      ifelse(
        MF_YN | SF_Title_InclExtra_YN,
        "pending-training-method-median",
        "not-used-by-nonres-headline"
      )
    )
    Ground.Floor_raw <- GRO_FLO_CO_gf
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(MF_YN, NofHouses_gf <= 1, useNA = "ifany"))
      print(quantile(AreaPerHouse[MF_YN], c(0.5, 0.9, 0.99), na.rm = TRUE))
    }
    if (RUN_EXTRA_DIAGNOSTICS) {
      print(table(is.na(ResidentialYN)))
      print(table(ResidentialYN))
    }

    MI_info <- data.table(
      ResidentialYN, Resid_Title_YN, Resid_Title_InclExtra_YN, Resid_Floor_YN,
      NetArea_gf, ArcheType, ArchetypeAssignmentSource,
      ArchetypeOutOfSupportYN, ArchetypeUseFloorConflictYN, MIModelFamily,
      ExactSFHighYN, ExactSFHighToMFYN, ExactSFHighToMixedYN,
      ExactSFHighToSFOOSYN, TitleMainUseClass, ResidentialFloorConfirmedYN,
      AreaPerHouse = AreaPerHouse,
      AreaPerHouse_raw, AreaPerHouseImputationSource,
      Ground.Floor = GRO_FLO_CO_gf, Ground.Floor_raw,
      GroundFloorGRO_Raw = GRO_FLO_CO_registry_raw,
      GroundFloorTitleMax = FLOOR_NO_MAX,
      GroundFloorTitleDeclared = FLOOR_OVER,
      GroundFloorSource, GroundFloorCorrectionReason, GroundFloorConfidence,
      GroundFloorHeightBest_m, GroundFloorBHEOffset_m,
      Construction.Year = YRgf, Structure,
      NofHouses_raw = NofHouses, NofHouses_gf, NofHousesSource,
      NofHousesAllocationSource, NofHousesTitleCount,
      NofHousesTitleSource, NofHousesCorrectionReason,
      RegistryGFA_Raw, RegistryGFA_Corrected, RegistryGFACorrection,
      RegistryGFACorrectionEvidence, RegistryGFARawText = NetAreaRawText,
      RegistryGFAAllocated,
      GFAAllocationPKCount, GFAAllocationShare, GFAAllocationSource,
      GFAGroupTarget_m2, NetAreaSource,
      FloorResidentialDenominator_m2,
      FloorTitleMainUseCode,
      FloorTitleMainResidentialYN,
      FloorTitleMainUseZeroFallbackYN,
      FloorMainUseResidential_m2,
      FloorOtherUseResidential_m2,
      FloorResidentialNumeratorProxy_m2,
      FloorResidentialNumeratorUpper_m2,
      FloorResidentialDenominatorRaw_m2,
      FloorMainUseResidentialRaw_m2,
      FloorOtherUseResidentialRaw_m2,
      FloorResidentialNumeratorProxyRaw_m2,
      FloorResidentialNumeratorUpperRaw_m2,
      FloorResidentialAreaCorrection,
      ResidentialFloorRatioCorrected,
      ResidentialFloorRatioUpper,
      ResidentialFloorRatioSource,
      AbovegroundFloorCoverageRatio,
      AllFloorMainUseResidentialRaw_m2,
      AllFloorOtherUseResidentialRaw_m2,
      AllFloorMainUseResidentialCorrected_m2,
      AllFloorOtherUseResidentialCorrected_m2,
      AllFloorResidentialNumeratorProxyRaw_m2,
      AllFloorResidentialNumeratorProxyCorrectedUncapped_m2,
      AllFloorResidentialNumeratorUpperRaw_m2,
      AllFloorResidentialNumeratorUpperCorrectedUncapped_m2,
      AllFloorResidentialNumeratorProxy_m2,
      AllFloorResidentialNumeratorUpper_m2,
      AllFloorResidentialDenominator_m2,
      AllFloorResidentialAllocationTarget_m2,
      AllFloorResidentialDenominatorSource,
      AllFloorResidentialRatio,
      AllFloorResidentialRatioUpper,
      AllFloorResidentialArchetypeFull_m2,
      AllFloorNonResidentialDenominator_m2,
      AllFloorResidentialResidualProxyRaw_m2,
      AllFloorResidentialResidualProxy_m2,
      AllFloorResidentialResidualUpper_m2,
      AllFloorNonResidentialResidualRatio,
      AllFloorNonResidentialResidualRatioUpper,
      AllFloorMixedArchetypeTitleYN,
      AllFloorResidentialEvidenceBelowFullYN,
      AllFloorResidentialNumeratorCappedYN,
      AllFloorResidentialAreaCorrection,
      ResidentialAttributionSource,
      SubmittedFormulaVersion,
      SubmittedFormulaContract,
      SubmittedFormulaArchetypeRule,
      SubmittedFormulaArchetype,
      SubmittedFormulaTitleRowCount,
      SubmittedFormulaDuplicateTitleYN,
      SubmittedFormulaMainResidentialOverground_m2,
      SubmittedFormulaOtherResidentialOverground_m2,
      SubmittedFormulaF_AG_m2,
      SubmittedFormulaTitleMainZeroFloorFallbackYN,
      SubmittedFormulaNumeratorSource,
      SubmittedFormulaBaseTotalGFA_D_m2,
      SubmittedFormulaBaseTotalGFASource,
      SubmittedFormulaVerifiedOvergroundDenominator_m2,
      SubmittedFormulaDenominatorUsed_m2,
      SubmittedFormulaDenominatorSource,
      SubmittedFormulaExactResidentialTitleYN,
      SubmittedFormulaExactResidentialTitleAnyYN,
      SubmittedFormulaExactResidentialTitleConflictYN,
      SubmittedFormulaRatioRaw,
      SubmittedFormulaRatioClippedYN,
      SubmittedFormulaGapfillScaleVsBase,
      SubmittedFormulaEffectiveAreaIdentityError_m2,
      ResidentialEffectiveArea_m2,
      ResidentialEffectiveAreaUpper_m2,
      StockResidentialRatioCorrected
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

    if (identical(GFA_ALLOCATION_MODE, "legacy")) {
      if (r_idx == 1) {
        buildingSHP[436202, NETAREA_COL] <- "15297.327"
      } else if (r_idx == 17) {
        buildingSHP[which(buildingSHP[[NETAREA_COL]] == "11177663"), NETAREA_COL] <- "11177.663"
      }
    }

    MI_pred_fname <- paste0(
      path_MART_GIS, REGION_NAME, "_buildingSHP_MI_", MI_CACHE_TAG,
      "_", ARCHETYPE_RULE_TAG, "_v", VER, ".Rds"
    )
    MI_input_fname <- paste0(
      path_MART_GIS, REGION_NAME, "_buildingSHP_MI_Input_", MI_CACHE_TAG,
      "_", ARCHETYPE_RULE_TAG, "_v", VER, ".Rds"
    )
    MI_mean_fname <- paste0(
      path_MART_GIS, REGION_NAME, "_buildingSHP_MI_Mean_", MI_CACHE_TAG,
      "_", ARCHETYPE_RULE_TAG, "_v", VER, ".Rds"
    )
    MI_category_fname <- if (HAS_CATEGORY_TOTAL) {
      paste0(
        path_MART_GIS,
        REGION_NAME,
        "_buildingSHP_MI_",
        MI_CATEGORY_CACHE_TAG,
        "_", ARCHETYPE_RULE_TAG,
        "_v", VER, ".Rds"
      )
    } else {
      NA_character_
    }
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

      residential_missing_aph <- MI_input_tmp$ArcheType %in% ARCHETYPE_v &
        (!is.finite(MI_input_tmp$AreaPerHouse) | MI_input_tmp$AreaPerHouse <= 0)
      area_median_lookup <- MI_CATEGORY_AREA_MEDIAN_BY_METHOD
      area_min_lookup <- MI_CATEGORY_AREA_MIN_BY_METHOD
      area_max_lookup <- MI_CATEGORY_AREA_MAX_BY_METHOD
      if (!length(area_median_lookup) && !is.null(MI_feature_ranges)) {
        area_median_lookup <- setNames(
          suppressWarnings(as.numeric(MI_feature_ranges$Area_med)),
          as.character(MI_feature_ranges$Method)
        )
        area_min_lookup <- setNames(
          suppressWarnings(as.numeric(MI_feature_ranges$Area_min)),
          as.character(MI_feature_ranges$Method)
        )
        area_max_lookup <- setNames(
          suppressWarnings(as.numeric(MI_feature_ranges$Area_max)),
          as.character(MI_feature_ranges$Method)
        )
      }
      archetype_for_area <- as.character(MI_input_tmp$ArcheType)
      MI_input_tmp$AreaPerHouseTrainingMedian <- suppressWarnings(
        as.numeric(area_median_lookup[archetype_for_area])
      )
      MI_input_tmp$AreaPerHouseTrainingMin <- suppressWarnings(
        as.numeric(area_min_lookup[archetype_for_area])
      )
      MI_input_tmp$AreaPerHouseTrainingMax <- suppressWarnings(
        as.numeric(area_max_lookup[archetype_for_area])
      )
      if (any(residential_missing_aph)) {
        area_fill <- MI_input_tmp$AreaPerHouseTrainingMedian[residential_missing_aph]
        if (length(area_fill) != sum(residential_missing_aph) ||
            any(!is.finite(area_fill) | area_fill <= 0)) {
          stop(
            REGION_NAME,
            ": missing residential AreaPerHouse lacks a fixed method training median"
          )
        }
        MI_input_tmp$AreaPerHouse[residential_missing_aph] <- area_fill
        MI_input_tmp$AreaPerHouseImputationSource[residential_missing_aph] <-
          "training-method-median"
      }
      aph_impute_counts <- table(
        factor(
          as.character(MI_input_tmp$ArcheType[residential_missing_aph]),
          levels = ARCHETYPE_v
        )
      )
      message(
        "[AreaPerHouse training-median imputation] ", REGION_NAME,
        " | n=", sum(residential_missing_aph),
        " | ", paste(names(aph_impute_counts), aph_impute_counts,
                       sep = "=", collapse = ",")
      )

      cols_roughfix_num <- c("AreaPerHouse", "Ground.Floor", "Construction.Year")
      set_stage_seed("mi-input-mice", REGION_NAME, offset = 301L)
      imp <- mice(
        MI_input_tmp[, ..cols_roughfix_num],
        m = 1,
        method = "pmm",
        maxit = 5,
        printFlag = FALSE
      )
      completed <- complete(imp, 1)
      MI_input_tmp[, (cols_roughfix_num) := as.data.table(completed)]
      MI_input_tmp$MIInputClipMask <- 0L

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
      if (CORRECTED_ALLOCATION_RUN) {
        sf_oos <- as.logical(MI_input_tmp$ArchetypeOutOfSupportYN)
        sf_oos[is.na(sf_oos)] <- FALSE
        sf_floor_max <- suppressWarnings(as.numeric(
          MI_feature_ranges$Floor_max[
            match("SF-WL-low", as.character(MI_feature_ranges$Method))
          ]
        ))
        if (length(sf_floor_max) != 1L || !is.finite(sf_floor_max)) {
          stop("Missing authoritative SF-WL-low floor maximum")
        }
        bad_sf_oos <- sf_oos & (
          as.character(MI_input_tmp$ArcheType) != "SF-WL-low" |
            as.character(MI_input_tmp$Method) != "SF-WL-low" |
            !is.finite(MI_input_tmp$Ground.Floor_raw) |
            MI_input_tmp$Ground.Floor_raw <= 5 |
            !is.finite(MI_input_tmp$Ground.Floor) |
            abs(MI_input_tmp$Ground.Floor - sf_floor_max) > 1e-8 |
            bitwAnd(as.integer(MI_input_tmp$MIInputClipMask), 2L) == 0L
        )
        bad_sf_oos[is.na(bad_sf_oos)] <- TRUE
        if (any(bad_sf_oos)) {
          stop(
            REGION_NAME,
            ": exact-SF high-rise clipped-predictor contract failed for ",
            sum(bad_sf_oos), " row(s)"
          )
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

    MI_category_pred_l <- NULL
    if (HAS_CATEGORY_TOTAL) {
      category_cache_exists <- !REBUILD_MI_FROM_SCRATCH && file.exists(MI_category_fname)
      if (category_cache_exists) {
        MI_category_pred_l <- readRDS(MI_category_fname)
      } else {
        MI_category_pred_l <- lapply(
          MI_CATEGORY_ARTIFACT$models,
          function(model) {
            predict_mi_category_total_chunked(
              model,
              newdata = MI_input_tmp,
              interval = TRUE,
              chunk_size = MI_PRED_CHUNK_SIZE
            )
          }
        )
        names(MI_category_pred_l) <- names(MI_CATEGORY_ARTIFACT$models)
        saveRDS(MI_category_pred_l, MI_category_fname, version = 3)
      }
      if (!identical(
        sort(names(MI_category_pred_l)),
        sort(unname(MI_CATEGORY_NAMES))
      )) {
        stop("Direct category-total cache has unexpected category names: ", MI_category_fname)
      }
    }

    if (!HAS_CATEGORY_TOTAL && IS_LINEAR_ENGINE && isTRUE(LINEAR_CONCRETE_TOTAL_CAP_ENABLED) &&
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

    # Non-residential mixed-use training has only RC and SRC. Map supported SRC
    # codes explicitly and document every other structure as the RC fallback,
    # instead of silently passing factor NA into ranger.
    MI_structure_num <- suppressWarnings(as.integer(as.character(MI_input_tmp$Structure)))
    MI_nonres_structure_chr <- ifelse(MI_structure_num %in% src_cd_v, "SRC", "RC")
    MI_nonres_structure_fallback <- !(MI_structure_num %in% c(rc_cd, src_cd_v))
    MI_nonres_structure_fallback[is.na(MI_nonres_structure_fallback)] <- TRUE
    MI_Structure_cd_v <- factor(MI_nonres_structure_chr, levels = c("RC", "SRC"))
    MI_input_tmp$NonresStructureClass <- MI_nonres_structure_chr
    MI_input_tmp$NonresStructureFallback <- MI_nonres_structure_fallback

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

    nonres_idx <- MI_input_tmp$ArcheType == "NonResidential"
    nonres_idx[is.na(nonres_idx)] <- FALSE
    if (CORRECTED_ALLOCATION_RUN) {
      sf_high_nonres <- nonres_idx & as.logical(MI_input_tmp$ExactSFHighYN)
      sf_high_mixed <- as.logical(MI_input_tmp$ExactSFHighToMixedYN)
      sf_high_nonres[is.na(sf_high_nonres)] <- FALSE
      sf_high_mixed[is.na(sf_high_mixed)] <- FALSE
      if (!identical(sf_high_nonres, sf_high_mixed)) {
        stop(
          REGION_NAME,
          ": exact-SF high-rise NonResidential override is not exactly the ",
          "declared title-other residential-floor mixed-use branch"
        )
      }
    }
    filtered_vector <- MI_nonres_concrete_m[nonres_idx]
    filtered_vector2 <- MI_nonres_rebar_m[nonres_idx]

    if (HAS_CATEGORY_TOTAL) {
      # The mixed-use models already return category totals in kg/m2. Replace the
      # category-total predictions themselves so no residential component can
      # survive underneath a NonResidential estimate.
      MI_category_pred_l[[MI_CATEGORY_NAMES[["concrete"]]]][nonres_idx, ] <-
        matrix(filtered_vector, nrow = length(filtered_vector), ncol = 3L)
      MI_category_pred_l[[MI_CATEGORY_NAMES[["steel"]]]][nonres_idx, ] <-
        matrix(filtered_vector2, nrow = length(filtered_vector2), ncol = 3L)
      # Persist the final cache after the mixed-use override so the cache alone
      # reproduces the GPKG, rather than retaining pre-override residential values.
      saveRDS(MI_category_pred_l, MI_category_fname, version = 3)
    } else {
      # Legacy path retained for exact R1 reproduction only.
      dt_conc_tb <- as.data.table(replicate(3, filtered_vector, simplify = FALSE))
      MI_pred_df_l[["MI_Concrete Strength, 30MPa"]][nonres_idx, ] <- dt_conc_tb
      if (!is.null(MI_pred_mean_l)) {
        MI_pred_mean_l[["MI_Concrete Strength, 30MPa"]][nonres_idx] <- filtered_vector
      }

      dt_steel_tb <- as.data.table(replicate(3, filtered_vector2, simplify = FALSE))
      MI_pred_df_l[["MI_Deformed rebar"]][nonres_idx, ] <- dt_steel_tb
      if (!is.null(MI_pred_mean_l)) {
        MI_pred_mean_l[["MI_Deformed rebar"]][nonres_idx] <- filtered_vector2
      }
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
    main_use_code <- as.character(buildingSHP$주_용도_코드)
    MainUseResidentialYN <- main_use_code %in% c("01000", "02000")
    MainUseResidentialYN[is.na(MainUseResidentialYN)] <- FALSE

    StockResidentialRatio <- switch(
      STOCK_RATIO_MODE,
      "legacy-over" = ResidentialRatio_over,
      "fixed" = ResidentialRatio_over_fixed,
      "floor-pmax" = Residential_FloorBased,
      "over-pmax" = Over_FloorBased,
      "title-overmain" = ifelse(
        MI_input_tmp$Resid_Title_YN,
        suppressWarnings(as.numeric(buildingSHP$Over_MainUse_Residential_AreaPerc)),
        suppressWarnings(as.numeric(buildingSHP$Over_OtherUse_Residential_AreaPerc))
      ),
      "mainuse-overother" = ifelse(
        MainUseResidentialYN,
        1,
        suppressWarnings(as.numeric(buildingSHP$Over_OtherUse_Residential_AreaPerc))
      ),
      "mainuse-over-pmax" = ifelse(
        MainUseResidentialYN,
        1,
        Over_FloorBased
      ),
      "mainres-overother" = ifelse(
        MI_input_tmp$Resid_Title_YN | MainUseResidentialYN,
        1,
        suppressWarnings(as.numeric(buildingSHP$Over_OtherUse_Residential_AreaPerc))
      ),
      "floor-union-overground" = suppressWarnings(
        as.numeric(MI_input_tmp$StockResidentialRatioCorrected)
      ),
      "allfloor-share-total-gfa" = suppressWarnings(
        as.numeric(MI_input_tmp$StockResidentialRatioCorrected)
      ),
      "submitted-aboveground-base-share" = suppressWarnings(
        as.numeric(MI_input_tmp$StockResidentialRatioCorrected)
      )
    )
    StockResidentialRatio[!is.finite(StockResidentialRatio) | StockResidentialRatio < 0] <- 0
    StockResidentialRatio[StockResidentialRatio > 1] <- 1
    netarea_baseline <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      suppressWarnings(as.numeric(MI_input_tmp$RegistryGFAAllocated))
    } else {
      suppressWarnings(as.numeric(buildingSHP[[NETAREA_COL]]))
    }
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
    direct_category_names <- if (HAS_CATEGORY_TOTAL) unname(MI_CATEGORY_NAMES) else character(0)
    headline_category_names <- if (HAS_CATEGORY_TOTAL) {
      unname(MI_CATEGORY_NAMES[c("concrete", "steel")])
    } else {
      character(0)
    }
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

      # The ratio mode is configurable because v4_5_3 contains both binary
      # residential-presence columns and fractional mixed-use area columns.
      stock_weight <- MI_input_tmp$NetArea_gf[idx] * StockResidentialRatio[idx]
      stock_weight[!is.finite(stock_weight)] <- 0
      stock_weight_base <- NULL
      if (COMPARE_MS_EC_VS_BASE) {
        stock_weight_base <- netarea_baseline[idx] * StockResidentialRatio[idx]
        stock_weight_base[!is.finite(stock_weight_base)] <- 0
      }

      if (CALC_EC) {
        ec_combo_by_cat <- lapply(cat_fullnames, function(x) matrix(0, nrow = chunk_n, ncol = 9))
        names(ec_combo_by_cat) <- cat_fullnames
        ec_combo_total <- matrix(0, nrow = chunk_n, ncol = 9)
        direct_ec_by_cat <- list()
        direct_ec_total <- matrix(0, nrow = chunk_n, ncol = 3L)
        if (COMPARE_MS_EC_VS_BASE) {
          ec_combo_by_cat_base <- lapply(cat_fullnames, function(x) matrix(0, nrow = chunk_n, ncol = 9))
          names(ec_combo_by_cat_base) <- cat_fullnames
          ec_combo_total_base <- matrix(0, nrow = chunk_n, ncol = 9)
          direct_ec_by_cat_base <- list()
          direct_ec_total_base <- matrix(0, nrow = chunk_n, ncol = 3L)
        }
      }

      for (j in seq_len(n_models)) {
        mat_key <- make.names(sub("^MI_", "", names(MI_pred_df_l)[j]))
        cat_nm <- mat_to_cat[[mat_key]]
        if (is.null(cat_nm) || is.na(cat_nm) || !(cat_nm %in% cat_fullnames)) next
        if (HAS_CATEGORY_TOTAL && cat_nm %in% direct_category_names) next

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

      if (HAS_CATEGORY_TOTAL) {
        for (cat_nm in direct_category_names) {
          pred_chunk <- as.matrix(MI_category_pred_l[[cat_nm]][idx, , drop = FALSE])
          pred_chunk[!is.finite(pred_chunk) | pred_chunk < 0] <- 0
          stock_chunk <- pred_chunk * stock_weight
          stock_cat_acc[[cat_nm]][idx, ] <- stock_cat_acc[[cat_nm]][idx, ] + stock_chunk

          stock_chunk_base <- NULL
          if (COMPARE_MS_EC_VS_BASE) {
            stock_chunk_base <- pred_chunk * stock_weight_base
            stock_base_cat_acc[[cat_nm]][idx, ] <-
              stock_base_cat_acc[[cat_nm]][idx, ] + stock_chunk_base
          }

          if (CALC_EC) {
            ef_chunk <- lookup_effective_ef(
              MI_CATEGORY_ARTIFACT,
              category_name = cat_nm,
              method = MI_input_tmp$Method[idx],
              nonres = nonres_idx[idx]
            )
            ec_direct <- cbind(
              lwr025 = stock_chunk[, "lwr025"] * ef_chunk[, "lower"],
              pred = stock_chunk[, "pred"] * ef_chunk[, "mean"],
              upr975 = stock_chunk[, "upr975"] * ef_chunk[, "upper"]
            )
            direct_ec_by_cat[[cat_nm]] <- ec_direct
            direct_ec_total <- direct_ec_total + ec_direct

            if (COMPARE_MS_EC_VS_BASE) {
              ec_direct_base <- cbind(
                lwr025 = stock_chunk_base[, "lwr025"] * ef_chunk[, "lower"],
                pred = stock_chunk_base[, "pred"] * ef_chunk[, "mean"],
                upr975 = stock_chunk_base[, "upr975"] * ef_chunk[, "upper"]
              )
              direct_ec_by_cat_base[[cat_nm]] <- ec_direct_base
              direct_ec_total_base <- direct_ec_total_base + ec_direct_base
            }
          }
        }
      }

      if (CALC_EC) {
        for (cat_nm in cat_fullnames) {
          ec_cat_q_acc[[cat_nm]][idx, ] <- row_q3(ec_combo_by_cat[[cat_nm]])
        }
        ec_cat_q_acc[["EC_Total"]][idx, ] <- row_q3(ec_combo_total)
        if (HAS_CATEGORY_TOTAL) {
          for (cat_nm in direct_category_names) {
            ec_cat_q_acc[[cat_nm]][idx, ] <-
              ec_cat_q_acc[[cat_nm]][idx, ] + direct_ec_by_cat[[cat_nm]]
          }
          ec_cat_q_acc[["EC_Total"]][idx, ] <-
            ec_cat_q_acc[["EC_Total"]][idx, ] + direct_ec_total
        }
        if (COMPARE_MS_EC_VS_BASE) {
          for (cat_nm in cat_fullnames) {
            ec_base_cat_q_acc[[cat_nm]][idx, ] <- row_q3(ec_combo_by_cat_base[[cat_nm]])
          }
          ec_base_cat_q_acc[["EC_Total"]][idx, ] <- row_q3(ec_combo_total_base)
          if (HAS_CATEGORY_TOTAL) {
            for (cat_nm in direct_category_names) {
              ec_base_cat_q_acc[[cat_nm]][idx, ] <-
                ec_base_cat_q_acc[[cat_nm]][idx, ] + direct_ec_by_cat_base[[cat_nm]]
            }
            ec_base_cat_q_acc[["EC_Total"]][idx, ] <-
              ec_base_cat_q_acc[["EC_Total"]][idx, ] + direct_ec_total_base
          }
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
    if (!is.null(MI_category_pred_l)) rm(MI_category_pred_l)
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

    # The paper's headline residential stock and EC scope is concrete + steel.
    # Keep all other categories in the sidecar arrays, but make EC_Total and the
    # public total fields match that declared scope on the revised path.
    if (HAS_CATEGORY_TOTAL) {
      EC_by_category_combined2_arr[, "EC_Total", ] <- Reduce(
        `+`,
        lapply(headline_category_names, function(cat_nm) {
          EC_by_category_combined2_arr[, cat_nm, ]
        })
      )
      if (COMPARE_MS_EC_VS_BASE) {
        EC_base_by_category_combined2_arr[, "EC_Total", ] <- Reduce(
          `+`,
          lapply(headline_category_names, function(cat_nm) {
            EC_base_by_category_combined2_arr[, cat_nm, ]
          })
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
    if (HAS_CATEGORY_TOTAL) {
      Stock_by_category_sums <- array(
        Reduce(
          `+`,
          lapply(headline_category_names, function(cat_nm) {
            Stock_by_category_arr[, cat_nm, ]
          })
        ),
        dim = c(dim(Stock_by_category_arr)[1], 1, dim(Stock_by_category_arr)[3]),
        dimnames = list(NULL, "Stock_Total", q_names)
      )
    } else {
      Stock_by_category_sums <- array(
        apply(Stock_by_category_arr, c(1, 3), sum, na.rm = TRUE),
        dim = c(dim(Stock_by_category_arr)[1], 1, dim(Stock_by_category_arr)[3])
      )
      dimnames(Stock_by_category_sums)[[2]] <- "Stock_Total"
    }
    Stock_by_category_combined <- abind(Stock_by_category_arr, Stock_by_category_sums, along = 2)

    Stock_Residential_pred_df <- if (HAS_CATEGORY_TOTAL) {
      Stock_by_category_combined[, "Stock_Total", ]
    } else {
      apply(
        Stock_by_category_combined[, "Stock_Total", ],
        MARGIN = 1,
        FUN = function(x) quantile(x, probs = c(0.025, 0.5, 0.975))
      ) %>% t
    }
    colnames(Stock_Residential_pred_df) <- paste0("Stock_GF_Resid_", c("lwr025", "pred", "upr975"))
    Stock_Base_Residential_pred_df <- NULL
    Stock_base_by_category_combined <- NULL
    if (COMPARE_MS_EC_VS_BASE) {
      Stock_base_by_category_arr <- abind(Stock_base_by_category_l, along = 1.5)
      if (HAS_CATEGORY_TOTAL) {
        Stock_base_by_category_sums <- array(
          Reduce(
            `+`,
            lapply(headline_category_names, function(cat_nm) {
              Stock_base_by_category_arr[, cat_nm, ]
            })
          ),
          dim = c(dim(Stock_base_by_category_arr)[1], 1, dim(Stock_base_by_category_arr)[3]),
          dimnames = list(NULL, "Stock_Total", q_names)
        )
      } else {
        Stock_base_by_category_sums <- array(
          apply(Stock_base_by_category_arr, c(1, 3), sum, na.rm = TRUE),
          dim = c(dim(Stock_base_by_category_arr)[1], 1, dim(Stock_base_by_category_arr)[3])
        )
        dimnames(Stock_base_by_category_sums)[[2]] <- "Stock_Total"
      }
      Stock_base_by_category_combined <- abind(Stock_base_by_category_arr, Stock_base_by_category_sums, along = 2)

      Stock_Base_Residential_pred_df <- if (HAS_CATEGORY_TOTAL) {
        Stock_base_by_category_combined[, "Stock_Total", ]
      } else {
        apply(
          Stock_base_by_category_combined[, "Stock_Total", ],
          MARGIN = 1,
          FUN = function(x) quantile(x, probs = c(0.025, 0.5, 0.975))
        ) %>% t
      }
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
      "ResidentialRatio", "ResidentialRatio_over", "ResidentialRatio_over_fixed",
      "StockResidentialRatio"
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
      data.frame(ResidentialRatio_over_fixed = ResidentialRatio_over_fixed),
      data.frame(StockResidentialRatio = StockResidentialRatio)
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
  # Gunwi moved to Daegu in 2023, while the GRDP-2021 canonical key remains
  # the former 47720 code. Preserve one stable 229-key national geography.
  if (sig_num == 27720L && 47720L %in% target_codes) return(47720L)
  if (sig_num %in% target_codes) return(sig_num)

  sig_chr <- sprintf("%05d", sig_num)
  combined_4 <- suppressWarnings(as.integer(paste0(substr(sig_chr, 1, 4), "0")))
  if (!is.na(combined_4) && combined_4 %in% target_codes) return(combined_4)

  combined_3 <- suppressWarnings(as.integer(paste0(substr(sig_chr, 1, 3), "00")))
  if (!is.na(combined_3) && combined_3 %in% target_codes) return(combined_3)

  sig_num
}

STOCK_SGG_CAL <- !HAS_SKIP_SGG
if (!STOCK_SGG_CAL) {
  message("Municipal StockSocialData aggregation disabled by --skip-sgg")
}
MART_RESIDENTIAL_SGG_SUMMARY <- NULL
MART_RESIDENTIAL_SGG_SUMMARY_PATH <- MART_SGG_GFA_PATH
if (STOCK_SGG_CAL && CORRECTED_ALLOCATION_RUN) {
  if (is.na(MART_RESIDENTIAL_SGG_SUMMARY_PATH) ||
      !file.exists(MART_RESIDENTIAL_SGG_SUMMARY_PATH)) {
    stop("Missing corrected MART SGG residential-GFA summary: ",
         MART_RESIDENTIAL_SGG_SUMMARY_PATH)
  }
  MART_RESIDENTIAL_SGG_SUMMARY <- data.table::fread(
    MART_RESIDENTIAL_SGG_SUMMARY_PATH,
    colClasses = list(character = c("province_code", "sigungu_code"))
  )
  required_mart_sgg_cols <- c(
    "province_code", "province", "sigungu_code", "n_title",
    "n_gfa_negative", "residential_gfa_m2"
  )
  missing_mart_sgg_cols <- setdiff(
    required_mart_sgg_cols, names(MART_RESIDENTIAL_SGG_SUMMARY)
  )
  if (length(missing_mart_sgg_cols)) {
    stop("MART SGG summary is missing: ", paste(missing_mart_sgg_cols, collapse = ", "))
  }
  if (anyDuplicated(MART_RESIDENTIAL_SGG_SUMMARY$sigungu_code) > 0L ||
      any(!is.finite(MART_RESIDENTIAL_SGG_SUMMARY$residential_gfa_m2)) ||
      any(MART_RESIDENTIAL_SGG_SUMMARY$residential_gfa_m2 < 0)) {
    stop("MART SGG summary failed uniqueness/nonnegative-area checks")
  }
  MART_RESIDENTIAL_SGG_SUMMARY[, harmonized_sgg_code := vapply(
    sigungu_code,
    harmonize_mart_sig_code,
    integer(1),
    target_codes = TARGET_SGG_CODES
  )]
  message(
    "Loaded corrected MART SGG residential-GFA summary: ",
    nrow(MART_RESIDENTIAL_SGG_SUMMARY), " raw SGG rows; ",
    format(sum(MART_RESIDENTIAL_SGG_SUMMARY$n_title), big.mark = ","),
    " exact-code residential titles"
  )
}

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
  get_stock_summary_ratio <- function(buildingSHP) {
    if ("StockResidentialRatio" %in% colnames(buildingSHP)) {
      out <- suppressWarnings(as.numeric(buildingSHP$StockResidentialRatio))
    } else {
      residential_ratio_over <- suppressWarnings(as.numeric(buildingSHP$ResidentialRatio_over))
      residential_ratio_over_fixed <- suppressWarnings(as.numeric(buildingSHP$ResidentialRatio_over_fixed))
      floor_based <- pmax_robust(
        buildingSHP$MainUse_Residential_AreaPerc,
        buildingSHP$OtherUse_Residential_AreaPerc
      )
      over_floor_based <- pmax_robust(
        buildingSHP$Over_MainUse_Residential_AreaPerc,
        buildingSHP$Over_OtherUse_Residential_AreaPerc
      )
      main_use_code <- as.character(buildingSHP$주_용도_코드)
      main_use_residential <- main_use_code %in% c("01000", "02000")
      main_use_residential[is.na(main_use_residential)] <- FALSE
      out <- switch(
        STOCK_RATIO_MODE,
        "legacy-over" = residential_ratio_over,
        "fixed" = residential_ratio_over_fixed,
        "floor-pmax" = floor_based,
        "over-pmax" = over_floor_based,
        "title-overmain" = ifelse(
          buildingSHP$Resid_Title_YN,
          suppressWarnings(as.numeric(buildingSHP$Over_MainUse_Residential_AreaPerc)),
          suppressWarnings(as.numeric(buildingSHP$Over_OtherUse_Residential_AreaPerc))
        ),
        "mainuse-overother" = ifelse(
          main_use_residential,
          1,
          suppressWarnings(as.numeric(buildingSHP$Over_OtherUse_Residential_AreaPerc))
        ),
        "mainuse-over-pmax" = ifelse(
          main_use_residential,
          1,
          over_floor_based
        ),
        "mainres-overother" = ifelse(
          buildingSHP$Resid_Title_YN | main_use_residential,
          1,
          suppressWarnings(as.numeric(buildingSHP$Over_OtherUse_Residential_AreaPerc))
        ),
        "floor-union-overground" = suppressWarnings(
          as.numeric(buildingSHP$StockResidentialRatioCorrected)
        ),
        "allfloor-share-total-gfa" = suppressWarnings(
          as.numeric(buildingSHP$StockResidentialRatioCorrected)
        ),
        "submitted-aboveground-base-share" = suppressWarnings(
          as.numeric(buildingSHP$StockResidentialRatioCorrected)
        )
      )
    }
    out[!is.finite(out) | out < 0] <- 0
    out[out > 1] <- 1
    out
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
  # cbind.sf/data.frame persists non-syntactic archetype names with make.names()
  # (for example, MF-PC-low -> MF.PC.low).  Keep that regional artifact schema
  # unchanged when the XLSX files are read back for national aggregation.
  stock_summary_output_colnames <- make.names(
    stock_summary_colnames,
    unique = TRUE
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

    if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      bdtyp_stock_num <- suppressWarnings(as.integer(as.character(buildingSHP$BDTYP_CD)))
      SF_Extra_Title_YN <- bdtyp_stock_num %in% c(1000L, 1001L, 1002L, 1003L)
      MF_Extra_Title_YN <- bdtyp_stock_num %in% c(2000L, 2001L, 2002L, 2003L)
    } else {
      SF_Extra_Title_YN <- str_starts(buildingSHP$BDTYP_CD, pattern = "01")
      MF_Extra_Title_YN <- str_starts(buildingSHP$BDTYP_CD, pattern = "02")
    }
    SF_Extra_Title_YN[is.na(SF_Extra_Title_YN)] <- FALSE
    MF_Extra_Title_YN[is.na(MF_Extra_Title_YN)] <- FALSE
    Resid_Title_InclAdditional_YN <- SF_Extra_Title_YN | MF_Extra_Title_YN

    fit_safe_footprint_model <- function(df) {
      x <- suppressWarnings(as.numeric(df$AREA_POLY))
      y <- suppressWarnings(as.numeric(df$AREA_MART_FOOTPRINT))
      ok <- is.finite(x) & is.finite(y)
      if (sum(ok) < 2L || length(unique(x[ok])) < 2L) return(NULL)
      tryCatch(
        stats::lm(y[ok] ~ x[ok]),
        error = function(e) NULL
      )
    }
    if (CORRECTED_ALLOCATION_RUN) {
      province_code_chr <- sprintf("%02d", as.integer(province_code_tmp))
      # Region membership follows the current boundary province, not the first
      # two digits of the stable GRDP-2021 key (Gunwi is 47720 but belongs to
      # Daegu in the current boundary table).
      region_boundary_idx <- which(
        str_starts(
          as.character(L3_GRDP_sf$SIG_CD_GRDP_2025),
          province_code_chr
        )
      )
      region_target_codes <- as.integer(L3_GRDP_sf$SIG_CD_GRDP[region_boundary_idx])
      mart_sgg_region_df <- MART_RESIDENTIAL_SGG_SUMMARY[
        harmonized_sgg_code %in% region_target_codes
      ]
      MART_NetArea_Gov <- sum(
        mart_sgg_region_df$residential_gfa_m2,
        na.rm = TRUE
      )
      MART_NetArea_InclExtra <- MART_NetArea_Gov
    } else {
      mart_fullinfo_region_df <- mart_fullinfo_df[
        mart_title_sido_v %in% province_code_tmp,
      ]
      MART_Resid_Title_YN <- as.numeric(mart_fullinfo_region_df$주_용도_코드) %in%
        Res_Standard
      MART_SF_Title_InclExtra_YN <- str_starts(mart_fullinfo_region_df$주_용도_코드, pattern = "01")
      MART_MF_Title_InclExtra_YN <- str_starts(mart_fullinfo_region_df$주_용도_코드, pattern = "02")
      MART_Resid_Title_InclExtra_YN <- MART_SF_Title_InclExtra_YN | MART_MF_Title_InclExtra_YN
      MART_SGG_Code <- vapply(
        mart_fullinfo_region_df$시군구_코드,
        harmonize_mart_sig_code,
        integer(1),
        target_codes = TARGET_SGG_CODES
      )
      MART_NetArea_Gov <- sum(
        suppressWarnings(as.numeric(
          mart_fullinfo_region_df[MART_Resid_Title_YN, ]$`연면적(㎡)`
        )),
        na.rm = TRUE
      )
      MART_NetArea_InclExtra <- sum(
        suppressWarnings(as.numeric(
          mart_fullinfo_region_df[MART_Resid_Title_InclExtra_YN, ]$`연면적(㎡)`
        )),
        na.rm = TRUE
      )
    }

    province_code_chr <- sprintf("%02d", as.integer(province_code_tmp))
    SGG_reg_idxs <- which(
      str_starts(
        as.character(L3_GRDP_sf$SIG_CD_GRDP_2025),
        province_code_chr
      )
    )
    L3_region_sf <- L3_GRDP_sf[SGG_reg_idxs, ] %>% st_transform(crs = st_crs(buildingSHP))
    L3_all_sf <- L3_GRDP_sf %>% st_transform(crs = st_crs(buildingSHP))
    print(SGG_NAMES[SGG_reg_idxs])
    building_sgg_code <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      assignment <- assign_sgg_by_surface_point(
        buildingSHP,
        L3_region_sf,
        all_sgg_sf = L3_all_sf
      )
      message(
        "[SGG one-building-one-assignment] ", REGION_NAME,
        " | buildings=", length(assignment$code),
        " | assigned=", sum(is.finite(assignment$code)),
        " | surface=", sum(assignment$method == "surface-point"),
        " | existing-no-hit=", sum(assignment$method == "existing-code-no-spatial-hit"),
        " | existing-cross-province=", sum(
          assignment$method == "existing-code-cross-province-geometry"
        ),
        " | nearest=", sum(assignment$method == "nearest-no-valid-code"),
        " | empty-existing=", sum(assignment$method == "existing-code-empty-geometry"),
        " | existing-conflict=", sum(assignment$existing_conflict),
        " | multi-hit=", sum(assignment$hit_count > 1L),
        " | multi-hit-existing-resolved=", sum(assignment$multi_hit_existing_resolved),
        " | multi-hit-unresolved=", sum(assignment$multi_hit_unresolved),
        " | cross-province-only=", sum(assignment$cross_province_only),
        " | cross-province-overlap=", sum(assignment$cross_province_overlap)
      )
      assignment$code
    } else {
      NULL
    }

    Stock_L3_l <- foreach(SGG_idx = SGG_reg_idxs) %do% {

      SGG_code_tmp <- SGG_CODE[SGG_idx]
      SGG_sf <- L3_region_sf[L3_region_sf$SIG_CD_GRDP == SGG_code_tmp, ]

      SGG_NAME <- SGG_NAMES[SGG_idx]
      print(SGG_NAME)

      if (CORRECTED_ALLOCATION_RUN) {
        MART_SGG_Gov <- sum(
          mart_sgg_region_df$residential_gfa_m2[
            mart_sgg_region_df$harmonized_sgg_code == as.integer(SGG_code_tmp)
          ],
          na.rm = TRUE
        )
        MART_SGG_InclExtra <- MART_SGG_Gov
      } else {
        MART_SGG_idx <- which(MART_SGG_Code == SGG_code_tmp)
        MART_SGG_Gov <- sum(
          suppressWarnings(as.numeric(
            mart_fullinfo_region_df$`연면적(㎡)`[
              MART_SGG_idx[MART_Resid_Title_YN[MART_SGG_idx]]
            ]
          )),
          na.rm = TRUE
        )
        MART_SGG_InclExtra <- sum(
          suppressWarnings(as.numeric(
            mart_fullinfo_region_df$`연면적(㎡)`[
              MART_SGG_idx[MART_Resid_Title_InclExtra_YN[MART_SGG_idx]]
            ]
          )),
          na.rm = TRUE
        )
      }

      buildingSHP_L3 <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
        buildingSHP[building_sgg_code == as.integer(SGG_code_tmp), , drop = FALSE]
      } else {
        intersect_sgg_subset(buildingSHP, SGG_sf)
      }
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

      if (CORRECTED_ALLOCATION_RUN &&
          "GroundFloorHeightBest_m" %in% names(buildingSHP_L3)) {
        # Reuse the exact per-building height that drove floor/GFA estimation.
        # Recomputing a BHE offset from the final archetype can create a second,
        # inconsistent height after an exact-SF high-rise conflict is resolved.
        L3_Height_best <- suppressWarnings(as.numeric(
          buildingSHP_L3$GroundFloorHeightBest_m
        ))
      } else {
        L3_Height_best <- buildingSHP_L3$HEIGHT_GAPFILLED
        L3_idx_bhe_fallback <- is.na(L3_Height_best) &
          is.finite(buildingSHP_L3$Height_BHE)
        L3_bhe_offset_vec <- bhe_offset_for_archetype(buildingSHP_L3$ArcheType)
        L3_Height_best[L3_idx_bhe_fallback] <-
          buildingSHP_L3$Height_BHE[L3_idx_bhe_fallback] +
            L3_bhe_offset_vec[L3_idx_bhe_fallback]
      }

      L3_footprint_m1 <- fit_safe_footprint_model(buildingSHP_L3)
      L3_footprint_source <- "municipality"
      if (is.null(L3_footprint_m1)) {
        # A province-wide regression can badly inflate a small municipality
        # whose MART footprint is entirely missing (Gunwi was 1.92x its GIS
        # polygon area in the failing v4.5.6 run).  With no estimable local
        # relationship, the observed building polygon is the conservative,
        # traceable footprint fallback for this social-volume diagnostic.
        L3_footprint_source <- "polygon-area"
        message(
          "[SGG footprint model fallback] ", REGION_NAME, " / ", SGG_NAME,
          " | local-complete=", sum(
            is.finite(suppressWarnings(as.numeric(buildingSHP_L3$AREA_POLY))) &
              is.finite(suppressWarnings(as.numeric(
                buildingSHP_L3$AREA_MART_FOOTPRINT
              )))
          ),
          " | source=", L3_footprint_source
        )
      }
      if (is.null(L3_footprint_m1)) {
        L3_Area_pred <- suppressWarnings(as.numeric(buildingSHP_L3$AREA_POLY))
      } else {
        pred_x <- suppressWarnings(as.numeric(buildingSHP_L3$AREA_POLY))
        model_coef <- stats::coef(L3_footprint_m1)
        L3_Area_pred <- model_coef[[1L]] + model_coef[[2L]] * pred_x
      }

      L3_Area_best <- suppressWarnings(as.numeric(
        buildingSHP_L3$AREA_MART_FOOTPRINT
      ))
      area_missing <- !is.finite(L3_Area_best) | L3_Area_best < 0
      L3_Area_best[area_missing] <- L3_Area_pred[area_missing]
      area_missing <- !is.finite(L3_Area_best) | L3_Area_best < 0
      if (any(area_missing)) {
        area_poly_fallback <- suppressWarnings(as.numeric(buildingSHP_L3$AREA_POLY))
        L3_Area_best[area_missing] <- area_poly_fallback[area_missing]
      }
      L3_Area_best[!is.finite(L3_Area_best) | L3_Area_best < 0] <- 0

      L3_TotalVol_GF <- sum(L3_Height_best * L3_Area_best, na.rm = TRUE)

      L3_TotalNetArea_MART <- if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
        # Use the same one-title-once baseline that drives base stock.  The raw
        # registry GFA is repeated on every linked polygon and would otherwise
        # reintroduce duplicate-title overcounting in municipal area summaries.
        suppressWarnings(as.numeric(buildingSHP_L3$RegistryGFAAllocated))
      } else {
        buildingSHP_L3$연면적... %>% as.numeric()
      }
      L3_TotalNetArea_base <- sum(L3_TotalNetArea_MART, na.rm = TRUE)
      L3_TotalNetArea_GF <- sum(buildingSHP_L3$NetArea_gf, na.rm = TRUE)

      L3_over <- get_stock_summary_ratio(buildingSHP_L3)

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

    if (identical(GFA_ALLOCATION_MODE, "title-pk-volume")) {
      assert_aggregate_close <- function(actual, expected, label) {
        tolerance <- max(1e-5, abs(expected) * 1e-10)
        if (!is.finite(actual) || !is.finite(expected) ||
            abs(actual - expected) > tolerance) {
          stop(
            REGION_NAME, ": SGG one-assignment conservation failed for ", label,
            "; municipal=", signif(actual, 15),
            ", direct-building=", signif(expected, 15),
            ", tolerance=", signif(tolerance, 6)
          )
        }
      }
      assert_aggregate_close(
        sum(Stock_L3_df$N_Building, na.rm = TRUE),
        nrow(buildingSHP),
        "building count"
      )
      assert_aggregate_close(
        sum(Stock_L3_df$Concrete_gf, na.rm = TRUE),
        sum(buildingSHP$Stock_GF_Concrete_Resid_pred, na.rm = TRUE),
        "concrete stock"
      )
      assert_aggregate_close(
        sum(Stock_L3_df$Steel_gf, na.rm = TRUE),
        sum(buildingSHP$Stock_GF_Steel_Resid_pred, na.rm = TRUE),
        "steel stock"
      )
      assert_aggregate_close(
        sum(Stock_L3_df$ResidNetArea_gf_over, na.rm = TRUE),
        sum(buildingSHP$ResidentialEffectiveArea_m2, na.rm = TRUE),
        "residential effective area"
      )
      assert_aggregate_close(
        sum(Stock_L3_df$ResidNetArea_base_over, na.rm = TRUE),
        sum(
          suppressWarnings(as.numeric(buildingSHP$RegistryGFAAllocated)) *
            get_stock_summary_ratio(buildingSHP),
          na.rm = TRUE
        ),
        "one-title-once baseline residential area"
      )
      assert_aggregate_close(
        sum(Stock_L3_df$MART_NetArea_Gov, na.rm = TRUE),
        MART_NetArea_Gov,
        "MART exact-code residential GFA"
      )
      assert_aggregate_close(
        sum(Stock_L3_df$MART_NetArea_InclExtra, na.rm = TRUE),
        MART_NetArea_InclExtra,
        "MART exact-code residential GFA alias"
      )
    }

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
is_full_region_run <- is.na(ONLY_REGION) && is.na(START_REGION)
if (!STOCK_SGG_CAL) {
  message("Skipping national StockSocialData aggregation because --skip-sgg is active")
} else if (is_full_region_run) {
  L3_xls_paths <- path.expand(
    paste0(path_out, "StockSocialData_", PROVINCE_NAME, "_", VER, ".xlsx")
  )
  missing_region_xlsx <- L3_xls_paths[!file.exists(L3_xls_paths)]
  if (length(missing_region_xlsx)) {
    stop(
      "National aggregation requires all 17 provincial outputs from this version; missing: ",
      paste(basename(missing_region_xlsx), collapse = ", ")
    )
  }
  canonicalize_stock_summary_names <- function(df) {
    current_names <- names(df)
    for (i in seq_along(stock_summary_colnames)) {
      internal_name <- stock_summary_colnames[[i]]
      output_name <- stock_summary_output_colnames[[i]]
      if (output_name %in% current_names) next
      hit <- which(current_names == internal_name)
      if (length(hit) == 1L) current_names[hit] <- output_name
    }
    names(df) <- current_names
    if (anyDuplicated(names(df)) > 0L) {
      stop("Provincial StockSocialData has duplicated columns after schema normalization")
    }
    df
  }
  L3_xls_l <- lapply(L3_xls_paths, FUN = function(x) {
    canonicalize_stock_summary_names(readxl::read_xlsx(x, sheet = 1))
  })
  Stock_L3_all_df <- bind_rows(L3_xls_l)
  missing_national_metric_cols <- setdiff(
    stock_summary_output_colnames,
    names(Stock_L3_all_df)
  )
  if (length(missing_national_metric_cols)) {
    stop(
      "Provincial StockSocialData files are missing national join metrics: ",
      paste(missing_national_metric_cols, collapse = ", ")
    )
  }
  if (!("SIG_CD_GRDP" %in% names(Stock_L3_all_df)) ||
      anyDuplicated(Stock_L3_all_df$SIG_CD_GRDP) > 0L) {
    stop("Provincial StockSocialData has a missing or duplicated SIG_CD_GRDP key")
  }
  national_metric_df <- Stock_L3_all_df[, c(
    "SIG_CD_GRDP", stock_summary_output_colnames
  )]
  optional_national_mean_cols <- c(
    "Concrete_gf_mean", "Steel_gf_mean",
    "EC_Concrete_gf_mean", "EC_Steel_gf_mean"
  )
  if (COMPARE_MS_EC_VS_BASE) {
    optional_national_mean_cols <- c(
      optional_national_mean_cols,
      "Concrete_base_mean", "Steel_base_mean",
      "EC_Concrete_base_mean", "EC_Steel_base_mean"
    )
  }
  required_national_metric_cols <- setdiff(
    stock_summary_output_colnames,
    optional_national_mean_cols
  )
  invalid_required_metric_cols <- required_national_metric_cols[vapply(
    national_metric_df[required_national_metric_cols],
    function(z) {
      z_num <- suppressWarnings(as.numeric(z))
      any(!is.finite(z_num) | z_num < 0)
    },
    logical(1)
  )]
  invalid_optional_metric_cols <- optional_national_mean_cols[vapply(
    national_metric_df[optional_national_mean_cols],
    function(z) {
      z_num <- suppressWarnings(as.numeric(z))
      any(!is.na(z_num) & (!is.finite(z_num) | z_num < 0))
    },
    logical(1)
  )]
  if (length(invalid_required_metric_cols) ||
      length(invalid_optional_metric_cols)) {
    stop(
      "Provincial StockSocialData has invalid national metric values: ",
      paste(
        c(invalid_required_metric_cols, invalid_optional_metric_cols),
        collapse = ", "
      )
    )
  }
  boundary_sgg_keys <- as.character(L3_GRDP_sf$SIG_CD_GRDP)
  metric_sgg_keys <- as.character(national_metric_df$SIG_CD_GRDP)
  if (nrow(national_metric_df) != nrow(L3_GRDP_sf) ||
      !setequal(metric_sgg_keys, boundary_sgg_keys)) {
    stop(
      "Provincial StockSocialData SGG key set does not exactly match the ",
      "national boundary key set"
    )
  }
  # Join by stable names, never positional column removal. The historical
  # [, -c(2:10)] expression also dropped TotalVol_base when boundary metadata
  # changed width.
  boundary_metric_conflicts <- intersect(
    setdiff(names(L3_GRDP_sf), "SIG_CD_GRDP"),
    stock_summary_output_colnames
  )
  if (length(boundary_metric_conflicts)) {
    stop(
      "National boundary unexpectedly contains stock metric columns: ",
      paste(boundary_metric_conflicts, collapse = ", ")
    )
  }
  L3_GRDP_sf2 <- left_join(L3_GRDP_sf, national_metric_df, by = "SIG_CD_GRDP")
  national_join_core_metrics <- c(
    "N_Building", "TotalVol_base", "ResidNetArea_gf_over",
    "Concrete_gf", "Steel_gf"
  )
  if (any(vapply(
    L3_GRDP_sf2[national_join_core_metrics],
    function(z) any(is.na(z)),
    logical(1)
  ))) {
    stop("National name-based SGG join produced NA in a core stock metric")
  }
  L3_GRDP_sf2$Area_Km2 <- st_area(L3_GRDP_sf) / 1E6

  atomic_write_sf(L3_GRDP_sf2, paste0(path_out, "StockSocialData_Korea", VER, ".gpkg"))
  L3_GRDP_sf2$geom <- NULL
  atomic_write_xlsx(L3_GRDP_sf2, paste0(path_out, "StockSocialData_Korea", VER, ".xlsx"))
} else {
  message(
    "Skipping Korea-labelled national aggregation for a filtered regional run. ",
    "Provincial test outputs remain available under ", path_out
  )
}

finalize_run_warning_log()

if (!is.null(RUN_LOG_CONNECTION)) {
  message("[Run complete] internal provenance log finalized: ", RUN_LOG_PATH)
  flush(RUN_LOG_CONNECTION)
  sink(type = "message")
  sink()
  close(RUN_LOG_CONNECTION)
}
