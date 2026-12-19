# Residential attribution that implements the formula stated in the submitted
# Scientific Data manuscript.
#
# Contract (title level):
#   F_AG = pmax(cleaned above-ground main-use residential area,
#               cleaned above-ground other-use residential area)
#   D    = corrected observed/pre-gap total all-use GFA
#   r    = clip(F_AG / D, 0, 1)
#
# Contract (building-polygon row):
#   effective residential area = NetArea_gf * r
#
# The same rule is applied to every archetype.  Title-level inputs may be
# repeated over multiple linked polygons, but must agree within a title PK.  A
# single title ratio is then broadcast to every row while NetArea_gf remains the
# row-level allocated/gap-filled value.

build_v458_submitted_formula_attribution <- function(
    building_pk,
    main_residential_overground_m2,
    other_residential_overground_m2,
    base_total_gfa_m2,
    netarea_gf_m2,
    archetype,
    base_total_gfa_source = rep(
      "corrected-observed/pre-gap-total-gfa",
      length(netarea_gf_m2)
    ),
    verified_overground_denominator_m2 = rep(NA_real_, length(netarea_gf_m2)),
    exact_residential_title_yn = rep(FALSE, length(netarea_gf_m2)),
    title_main_zero_floor_fallback_yn = rep(FALSE, length(netarea_gf_m2)),
    tolerance = 1e-8) {
  n <- length(netarea_gf_m2)
  inputs <- list(
    building_pk = building_pk,
    main_residential_overground_m2 = main_residential_overground_m2,
    other_residential_overground_m2 = other_residential_overground_m2,
    base_total_gfa_m2 = base_total_gfa_m2,
    archetype = archetype,
    base_total_gfa_source = base_total_gfa_source,
    verified_overground_denominator_m2 = verified_overground_denominator_m2,
    exact_residential_title_yn = exact_residential_title_yn,
    title_main_zero_floor_fallback_yn = title_main_zero_floor_fallback_yn
  )
  bad_length <- names(inputs)[vapply(inputs, length, integer(1)) != n]
  if (length(bad_length)) {
    stop(
      "v4.5.8 submitted-formula input length mismatch: ",
      paste(bad_length, collapse = ",")
    )
  }
  if (!is.finite(tolerance) || tolerance <= 0) {
    stop("v4.5.8 tolerance must be finite and positive")
  }

  normalize_numeric <- function(x, label, allow_zero, allow_missing = TRUE) {
    original <- x
    out <- suppressWarnings(as.numeric(x))
    original_chr <- trimws(as.character(original))
    supplied <- !is.na(original) & nzchar(original_chr)
    failed_conversion <- supplied & is.na(out)
    if (any(failed_conversion)) {
      stop(
        "v4.5.8 non-numeric ", label, " at row(s): ",
        paste(head(which(failed_conversion), 20), collapse = ",")
      )
    }
    if (any(is.infinite(out), na.rm = TRUE)) {
      stop(
        "v4.5.8 non-finite ", label, " at row(s): ",
        paste(head(which(is.infinite(out)), 20), collapse = ",")
      )
    }
    if (!allow_missing && any(is.na(out))) {
      stop(
        "v4.5.8 missing ", label, " at row(s): ",
        paste(head(which(is.na(out)), 20), collapse = ",")
      )
    }
    invalid <- if (allow_zero) {
      is.finite(out) & out < 0
    } else {
      is.finite(out) & out <= 0
    }
    if (any(invalid)) {
      stop(
        "v4.5.8 invalid ", label, " at row(s): ",
        paste(head(which(invalid), 20), collapse = ",")
      )
    }
    out
  }

  normalize_exact_flag <- function(x) {
    out <- rep(FALSE, length(x))
    missing <- is.na(x) | !nzchar(trimws(as.character(x)))
    if (is.logical(x)) {
      out[!missing] <- x[!missing]
      return(out)
    }
    value <- tolower(trimws(as.character(x)))
    true_value <- value %in% c("true", "t", "yes", "y", "1")
    false_value <- value %in% c("false", "f", "no", "n", "0")
    invalid <- !missing & !(true_value | false_value)
    if (any(invalid)) {
      stop(
        "v4.5.8 invalid exact-residential-title flag at row(s): ",
        paste(head(which(invalid), 20), collapse = ",")
      )
    }
    out[true_value] <- TRUE
    out
  }

  pk <- trimws(as.character(building_pk))
  blank_pk <- is.na(pk) | !nzchar(pk)
  pk[blank_pk] <- NA_character_
  group_key <- pk
  group_key[blank_pk] <- paste0("__ROW__", which(blank_pk))

  main_area <- normalize_numeric(
    main_residential_overground_m2,
    "sanitized above-ground main-use residential area",
    allow_zero = TRUE
  )
  other_area <- normalize_numeric(
    other_residential_overground_m2,
    "sanitized above-ground other-use residential area",
    allow_zero = TRUE
  )
  base_denominator <- normalize_numeric(
    base_total_gfa_m2,
    "corrected observed/pre-gap total all-use GFA",
    allow_zero = TRUE
  )
  base_denominator[is.finite(base_denominator) & base_denominator == 0] <- NA_real_
  overground_denominator <- normalize_numeric(
    verified_overground_denominator_m2,
    "verified above-ground denominator",
    allow_zero = TRUE
  )
  overground_denominator[
    is.finite(overground_denominator) & overground_denominator == 0
  ] <- NA_real_
  netarea <- normalize_numeric(
    netarea_gf_m2,
    "row-level NetArea_gf",
    allow_zero = FALSE,
    allow_missing = FALSE
  )
  exact_title <- normalize_exact_flag(exact_residential_title_yn)
  zero_floor_fallback <- normalize_exact_flag(title_main_zero_floor_fallback_yn)
  base_source <- trimws(as.character(base_total_gfa_source))
  base_source[is.na(base_source) | !nzchar(base_source)] <- "unavailable"
  archetype_chr <- trimws(as.character(archetype))
  invalid_archetype <- is.na(archetype_chr) | !nzchar(archetype_chr)
  if (any(invalid_archetype)) {
    stop(
      "v4.5.8 missing archetype provenance at row(s): ",
      paste(head(which(invalid_archetype), 20), collapse = ",")
    )
  }

  dt <- data.table::data.table(
    row_id = seq_len(n),
    group_key = group_key,
    building_pk = pk,
    main_area_m2 = main_area,
    other_area_m2 = other_area,
    base_denominator_m2 = base_denominator,
    base_denominator_source = base_source,
    overground_denominator_m2 = overground_denominator,
    netarea_gf_m2 = netarea,
    exact_residential_title = exact_title,
    title_main_zero_floor_fallback = zero_floor_fallback,
    archetype = archetype_chr
  )

  collapse_numeric <- function(z, label, key) {
    finite <- is.finite(z)
    if (!any(finite)) return(NA_real_)
    if (any(!finite)) {
      stop(
        "v4.5.8 repeated title-PK missing/value mismatch for ", label,
        "; PK=", key
      )
    }
    tol <- max(tolerance, max(abs(z)) * 1e-12)
    if (max(z) - min(z) > tol) {
      stop(
        "v4.5.8 repeated title-PK value mismatch for ", label,
        "; PK=", key, ", range=", min(z), "..", max(z)
      )
    }
    z[1]
  }

  collapse_logical <- function(z, label, key) {
    if (length(unique(z)) != 1L) {
      stop(
        "v4.5.8 repeated title-PK value mismatch for ", label,
        "; PK=", key
      )
    }
    z[1]
  }

  collapse_character <- function(z, label, key) {
    z <- trimws(as.character(z))
    z[is.na(z) | !nzchar(z)] <- "unavailable"
    if (length(unique(z)) != 1L) {
      stop(
        "v4.5.8 repeated title-PK value mismatch for ", label,
        "; PK=", key
      )
    }
    z[1]
  }

  title <- dt[, .(
    title_row_count = .N,
    main_area_m2 = collapse_numeric(
      main_area_m2,
      "above-ground main-use residential area",
      group_key[1]
    ),
    other_area_m2 = collapse_numeric(
      other_area_m2,
      "above-ground other-use residential area",
      group_key[1]
    ),
    base_denominator_m2 = collapse_numeric(
      base_denominator_m2,
      "corrected observed/pre-gap total GFA",
      group_key[1]
    ),
    base_denominator_source = collapse_character(
      base_denominator_source,
      "base-total-GFA source",
      group_key[1]
    ),
    overground_denominator_m2 = collapse_numeric(
      overground_denominator_m2,
      "verified above-ground denominator",
      group_key[1]
    ),
    exact_residential_title = any(exact_residential_title),
    exact_residential_title_conflict =
      length(unique(exact_residential_title)) > 1L,
    title_main_zero_floor_fallback = any(title_main_zero_floor_fallback),
    title_netarea_gf_m2 = sum(netarea_gf_m2)
  ), by = group_key]

  title[, main_available := is.finite(main_area_m2)]
  title[, other_available := is.finite(other_area_m2)]
  title[, F_AG_raw_m2 := pmax(
    data.table::fifelse(main_available, main_area_m2, 0),
    data.table::fifelse(other_available, other_area_m2, 0)
  )]
  title[, base_denominator_valid :=
          is.finite(base_denominator_m2) & base_denominator_m2 > 0]
  title[, overground_denominator_valid :=
          is.finite(overground_denominator_m2) & overground_denominator_m2 > 0]
  bad_zero_floor_fallback <- title$title_main_zero_floor_fallback &
    !title$overground_denominator_valid
  if (any(bad_zero_floor_fallback)) {
    stop(
      "v4.5.8 title-main zero-floor fallback lacks a verified above-ground ",
      "denominator at title PK(s): ",
      paste(head(title$group_key[bad_zero_floor_fallback], 20), collapse = ",")
    )
  }
  title[, F_AG_m2 := data.table::fifelse(
    title_main_zero_floor_fallback,
    overground_denominator_m2,
    F_AG_raw_m2
  )]
  title[, numerator_positive := F_AG_m2 > tolerance]
  title[, numerator_source := data.table::fcase(
    title_main_zero_floor_fallback,
    "title-main-use-zero-floor-fallback-to-overground",
    main_available & other_available,
    "pmax-sanitized-main-other-aboveground",
    main_available,
    "sanitized-main-only-aboveground",
    other_available,
    "sanitized-other-only-aboveground",
    default = "no-aboveground-numerator-record"
  )]

  unresolved_positive <- !title$base_denominator_valid &
    !title$overground_denominator_valid & title$numerator_positive
  if (any(unresolved_positive)) {
    stop(
      "v4.5.8 positive above-ground residential numerator has no valid ",
      "observed or verified fallback denominator at title PK(s): ",
      paste(head(title$group_key[unresolved_positive], 20), collapse = ",")
    )
  }

  title[, denominator_used_m2 := data.table::fcase(
    exact_residential_title & !overground_denominator_valid & !numerator_positive,
    NA_real_,
    base_denominator_valid,
    base_denominator_m2,
    !base_denominator_valid & overground_denominator_valid,
    overground_denominator_m2,
    default = NA_real_
  )]
  title[, denominator_source := data.table::fcase(
    exact_residential_title & !overground_denominator_valid & !numerator_positive,
    "missing-floor-residential-title-fallback",
    base_denominator_valid,
    paste0("base-total-gfa:", base_denominator_source),
    !base_denominator_valid & overground_denominator_valid,
    "verified-overground-denominator-fallback",
    default = "no-residential-evidence"
  )]
  title[, ratio_raw := data.table::fcase(
    exact_residential_title & !overground_denominator_valid & !numerator_positive,
    1,
    base_denominator_valid,
    F_AG_m2 / base_denominator_m2,
    !base_denominator_valid & overground_denominator_valid,
    F_AG_m2 / overground_denominator_m2,
    default = 0
  )]
  title[, ratio_clipped := pmin(pmax(ratio_raw, 0), 1)]
  title[, ratio_clipped_yn := abs(ratio_clipped - ratio_raw) > tolerance]

  if (any(!is.finite(title$ratio_raw)) ||
      any(!is.finite(title$ratio_clipped)) ||
      any(title$ratio_clipped < -tolerance) ||
      any(title$ratio_clipped > 1 + tolerance)) {
    stop("v4.5.8 title-level residential ratio contract failed")
  }
  observed_idx <- title$base_denominator_valid & title$numerator_positive
  if (any(abs(
    title$ratio_raw[observed_idx] -
      title$F_AG_m2[observed_idx] /
        title$base_denominator_m2[observed_idx]
  ) > tolerance)) {
    stop("v4.5.8 observed-denominator formula identity failed")
  }
  fallback_idx <- !title$base_denominator_valid &
    title$overground_denominator_valid
  if (any(abs(
    title$ratio_raw[fallback_idx] -
      title$F_AG_m2[fallback_idx] /
        title$overground_denominator_m2[fallback_idx]
  ) > tolerance)) {
    stop("v4.5.8 verified-overground fallback identity failed")
  }
  exact_missing_idx <- !title$overground_denominator_valid &
    title$exact_residential_title & !title$numerator_positive
  if (any(abs(title$ratio_clipped[exact_missing_idx] - 1) > tolerance)) {
    stop("v4.5.8 exact-residential missing-area fallback failed")
  }
  no_evidence_idx <- !title$overground_denominator_valid &
    !title$exact_residential_title & !title$numerator_positive
  if (any(abs(title$ratio_clipped[no_evidence_idx]) > tolerance)) {
    stop("v4.5.8 no-residential-evidence rule failed")
  }

  title_idx <- match(group_key, title$group_key)
  if (anyNA(title_idx)) stop("v4.5.8 title-PK ratio broadcast failed")
  ratio <- title$ratio_clipped[title_idx]
  ratio_raw <- title$ratio_raw[title_idx]
  denominator_source <- title$denominator_source[title_idx]
  denominator_used <- title$denominator_used_m2[title_idx]
  conflicting_missing_floor_fallback <-
    title$exact_residential_title_conflict[title_idx] &
    denominator_source == "missing-floor-residential-title-fallback"
  if (any(conflicting_missing_floor_fallback)) {
    # A duplicated title can contain both an exact residential polygon code and
    # a non-residential sibling while lacking all floor-use evidence.  Preserve
    # the established row-level exact-code fallback only for this exceptional
    # evidence conflict; valid F_AG/D formula rows still share one title ratio.
    ratio[conflicting_missing_floor_fallback] <- as.numeric(
      exact_title[conflicting_missing_floor_fallback]
    )
    ratio_raw[conflicting_missing_floor_fallback] <-
      ratio[conflicting_missing_floor_fallback]
    denominator_source[
      conflicting_missing_floor_fallback & exact_title
    ] <- "missing-floor-residential-row-code-fallback"
    denominator_source[
      conflicting_missing_floor_fallback & !exact_title
    ] <- "missing-floor-title-code-conflict-no-residential-row-evidence"
    denominator_used[conflicting_missing_floor_fallback] <- NA_real_
  }
  effective_area <- netarea * ratio

  if (any(!is.finite(effective_area)) ||
      any(effective_area < -tolerance) ||
      any(effective_area > netarea + tolerance) ||
      any(abs(effective_area - netarea * ratio) > tolerance)) {
    stop("v4.5.8 row-level effective-area identity failed")
  }

  ratio_check <- data.table::data.table(
    group_key = group_key,
    ratio = ratio,
    effective_area_m2 = effective_area,
    netarea_gf_m2 = netarea
  )[, .(
    ratio_min = min(ratio),
    ratio_max = max(ratio),
    effective_sum_m2 = sum(effective_area_m2),
    netarea_sum_m2 = sum(netarea_gf_m2)
  ), by = group_key]
  title_check_idx <- match(title$group_key, ratio_check$group_key)
  uniform_title_required <- !(
    title$exact_residential_title_conflict &
      title$denominator_source == "missing-floor-residential-title-fallback"
  )
  if (anyNA(title_check_idx) ||
      any(
        uniform_title_required &
          ratio_check$ratio_max[title_check_idx] -
            ratio_check$ratio_min[title_check_idx] > tolerance
      ) ||
      any(uniform_title_required & abs(
        ratio_check$effective_sum_m2[title_check_idx] -
          title$ratio_clipped * ratio_check$netarea_sum_m2[title_check_idx]
      ) > tolerance)) {
    stop("v4.5.8 duplicate-title broadcast/allocation identity failed")
  }

  data.table::data.table(
    SubmittedFormulaVersion = rep("v4.5.8-submitted-formula", n),
    SubmittedFormulaContract = rep(
      "NetArea_gf*(F_AG/D_physically_reconciled_pre-gap)",
      n
    ),
    SubmittedFormulaArchetypeRule = rep("same-formula-all-archetypes", n),
    SubmittedFormulaArchetype = archetype_chr,
    SubmittedFormulaTitleRowCount = title$title_row_count[title_idx],
    SubmittedFormulaDuplicateTitleYN = title$title_row_count[title_idx] > 1L,
    SubmittedFormulaMainResidentialOverground_m2 =
      title$main_area_m2[title_idx],
    SubmittedFormulaOtherResidentialOverground_m2 =
      title$other_area_m2[title_idx],
    SubmittedFormulaF_AG_m2 = title$F_AG_m2[title_idx],
    SubmittedFormulaTitleMainZeroFloorFallbackYN =
      title$title_main_zero_floor_fallback[title_idx],
    SubmittedFormulaNumeratorSource = title$numerator_source[title_idx],
    SubmittedFormulaBaseTotalGFA_D_m2 =
      title$base_denominator_m2[title_idx],
    SubmittedFormulaBaseTotalGFASource =
      title$base_denominator_source[title_idx],
    SubmittedFormulaVerifiedOvergroundDenominator_m2 =
      title$overground_denominator_m2[title_idx],
    SubmittedFormulaDenominatorUsed_m2 = denominator_used,
    SubmittedFormulaDenominatorSource = denominator_source,
    SubmittedFormulaExactResidentialTitleAnyYN =
      title$exact_residential_title[title_idx],
    SubmittedFormulaExactResidentialTitleYN = exact_title,
    SubmittedFormulaExactResidentialTitleConflictYN =
      title$exact_residential_title_conflict[title_idx],
    SubmittedFormulaRatioRaw = ratio_raw,
    SubmittedFormulaRatioClippedYN = title$ratio_clipped_yn[title_idx],
    SubmittedFormulaGapfillScaleVsBase = data.table::fifelse(
      is.finite(title$base_denominator_m2[title_idx]) &
        title$base_denominator_m2[title_idx] > 0,
      title$title_netarea_gf_m2[title_idx] /
        title$base_denominator_m2[title_idx],
      NA_real_
    ),
    ResidentialAttributionSource = denominator_source,
    StockResidentialRatioCorrected = ratio,
    ResidentialEffectiveArea_m2 = effective_area,
    SubmittedFormulaEffectiveAreaIdentityError_m2 =
      effective_area - netarea * ratio
  )
}
