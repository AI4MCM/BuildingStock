#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Reproducible downstream analysis pipeline for domestic gap decomposition,
stock/EC QC, contextual international benchmarks, and draft results text.

Source of truth for variable semantics:
    - BHENET_3_MIandEC.R
    - MART_Common.R
Optional legacy references checked for plotting/social-data logic:
    - BHENET_4_Plotting.R
    - BHENET_5_SocialData.R

Main outputs:
    - enriched municipality table
    - analysis summary workbook
    - figures (waterfalls, decomposition, correlations, QC, maps)
    - draft results markdown
    - scan/inventory of relevant project files
"""
from __future__ import annotations

import argparse
from collections import defaultdict
import json
import math
import os
import re
import sqlite3
from datetime import datetime
from pathlib import Path
from typing import Dict, Iterable, List, Optional, Sequence, Tuple

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.backends.backend_pdf import PdfPages
from scipy import stats

try:
    import geopandas as gpd
    HAS_GPD = True
except Exception:
    HAS_GPD = False


DEFAULT_STOCK_EXCEL = "/Users/parkseongjun/Dropbox/Sustainable AI/Analysis/Output/StockSocialData_Korea4_5_3.xlsx"
DEFAULT_MART_PARQUET = "/Users/parkseongjun/Dropbox/Sustainable AI/Data/MART/MART_June2023_Attributes_ByTitlePK_18Nov2025.parquet"
DEFAULT_GRDP_GPKG = "/Users/parkseongjun/BDMI/BuildingMI/GRDP/GRDP_2021.gpkg"
DEFAULT_BUILDING_GPKG_DIR = "/Users/parkseongjun/BDMI/R/data/GPKG_19June2025_unet_pinn_v6"
DEFAULT_MART_COMMON = "/Users/parkseongjun/BDMI/BuildingMI/RScripts/MART_Common.R"
DEFAULT_INVENTORY_XLSX = "/Users/parkseongjun/BDMI/BuildingMI/results_analysis_data_inventory.xlsx"
DEFAULT_OUTDIR = "/Users/parkseongjun/BDMI/BuildingMI/Output/results_analysis_pipeline"
DEFAULT_CACHE_DIR = "/Users/parkseongjun/BDMI/BuildingMI/Output/analysis_cache"

METRO_PROVINCES = {
    "서울특별시", "부산광역시", "대구광역시", "인천광역시",
    "광주광역시", "대전광역시", "울산광역시", "세종특별자치시",
}
PROVINCE_ROMAN: Dict[str, str] = {
    "서울특별시": "Seoul",
    "부산광역시": "Busan",
    "대구광역시": "Daegu",
    "인천광역시": "Incheon",
    "광주광역시": "Gwangju",
    "대전광역시": "Daejeon",
    "울산광역시": "Ulsan",
    "세종특별자치시": "Sejong",
    "경기도": "Gyeonggi",
    "강원도": "Gangwon",
    "강원특별자치도": "Gangwon",
    "충청북도": "Chungbuk",
    "충청남도": "Chungnam",
    "전라북도": "Jeonbuk",
    "전북특별자치도": "Jeonbuk",
    "전라남도": "Jeonnam",
    "경상북도": "Gyeongbuk",
    "경상남도": "Gyeongnam",
    "제주특별자치도": "Jeju",
}
ARCHETYPES = ["MF-PC-low", "MF-WL-high", "MF-WL-low", "SF-WL-low"]
FLOOR_BIN_ORDER = ["1-2F", "3-4F", "5-9F", "10F+", "Unknown"]
YEAR_BIN_ORDER = ["<=1989", "1990s", "2000s", "2010s", "2020+", "Unknown"]
GAPFILL_SCENARIO_LABELS = {
    "Gapfill_total": "Gap-fill total",
    "Omission": "Omission",
    "Undercoverage_positive": "Under-coverage",
}
GAPFILL_SCENARIO_COLORS = {
    "Gapfill_total": "#2b83ba",
    "Omission": "#c44e52",
    "Undercoverage_positive": "#3b9c7c",
}
OUTLIER_SIGUNGU = "군위군"


def log(msg: str) -> None:
    print(msg, flush=True)


def ensure_dir(path: str | Path) -> str:
    path = str(path)
    os.makedirs(path, exist_ok=True)
    return path


def create_run_outdir(base_outdir: str) -> str:
    ensure_dir(base_outdir)
    stamp = datetime.now().strftime("run_%Y%m%d_%H%M%S")
    outdir = os.path.join(base_outdir, stamp)
    n = 1
    while os.path.exists(outdir):
        outdir = os.path.join(base_outdir, f"{stamp}_{n:02d}")
        n += 1
    os.makedirs(outdir, exist_ok=False)
    return outdir


def safe_div(numer: pd.Series | np.ndarray | float, denom: pd.Series | np.ndarray | float) -> pd.Series | np.ndarray | float:
    with np.errstate(divide="ignore", invalid="ignore"):
        out = np.asarray(numer, dtype=float) / np.asarray(denom, dtype=float)
    if np.isscalar(out):
        return out if np.isfinite(out) else np.nan
    out[~np.isfinite(out)] = np.nan
    return out


def qstats(x: pd.Series) -> Dict[str, float]:
    s = pd.to_numeric(x, errors="coerce")
    return {
        "median": float(s.median()),
        "q1": float(s.quantile(0.25)),
        "q3": float(s.quantile(0.75)),
        "p10": float(s.quantile(0.10)),
        "p90": float(s.quantile(0.90)),
    }


def first_sheet_excel(path: str) -> pd.DataFrame:
    xls = pd.ExcelFile(path)
    return pd.read_excel(path, sheet_name=xls.sheet_names[0])


def read_inventory_sheet(path: str, sheet_name: str) -> pd.DataFrame:
    raw = pd.read_excel(path, sheet_name=sheet_name, header=None)
    header_idx = None
    for idx in range(min(len(raw), 10)):
        vals = raw.iloc[idx].astype(str).str.strip().tolist()
        if "Metric" in vals or ("Section" in vals and "Metric" in vals):
            header_idx = idx
            break
    if header_idx is None:
        raise ValueError(f"Could not detect header row in inventory sheet: {sheet_name}")
    df = pd.read_excel(path, sheet_name=sheet_name, header=header_idx)
    df = df.dropna(how="all")
    return df


def parse_res_standard(mart_common_path: str) -> List[str]:
    txt = Path(mart_common_path).read_text(encoding="utf-8")
    m = re.search(r"Res_Standard\s*=\s*c\(([^\)]*)\)", txt)
    if not m:
        raise ValueError("Could not parse Res_Standard from MART_Common.R")
    values = [v.strip() for v in m.group(1).split(",") if v.strip()]
    out = []
    for v in values:
        digits = re.sub(r"[^0-9]", "", v)
        if digits:
            out.append(digits.zfill(5))
    return sorted(set(out))


def scan_project_files(search_roots: Sequence[str]) -> pd.DataFrame:
    patterns = [
        "**/BHENET_3_MIandEC.R",
        "**/BHENET_4_Plotting.R",
        "**/BHENET_5_SocialData.R",
        "**/StockSocialData_Korea*.xlsx",
        "**/Results_summary_tables.xlsx",
        "**/results_analysis_data_inventory.xlsx",
        "**/MI_report/**/Training_feature_ranges_by_archetype.csv",
    ]
    rows = []
    for root in search_roots:
        root_path = Path(root)
        if not root_path.exists():
            continue
        for pattern in patterns:
            for path in root_path.glob(pattern):
                try:
                    st = path.stat()
                except OSError:
                    continue
                rows.append({
                    "path": str(path),
                    "size_mb": st.st_size / (1024 ** 2),
                    "modified": datetime.fromtimestamp(st.st_mtime).isoformat(timespec="seconds"),
                })
    df = pd.DataFrame(rows).drop_duplicates(subset=["path"]).sort_values("path") if rows else pd.DataFrame(columns=["path", "size_mb", "modified"])
    return df


def attach_official_baselines(stock_df: pd.DataFrame, mart_parquet: str, res_standard: Sequence[str]) -> pd.DataFrame:
    df = stock_df.copy()

    log(f"[load] MART parquet: {mart_parquet}")
    mart = pd.read_parquet(mart_parquet, columns=["시군구_코드", "주_용도_코드", "연면적(㎡)"])
    mart = mart.rename(columns={"시군구_코드": "SIG_CD_GRDP", "주_용도_코드": "MAIN_USE_CODE", "연면적(㎡)": "NET_AREA"})
    mart["SIG_CD_GRDP"] = pd.to_numeric(mart["SIG_CD_GRDP"], errors="coerce").astype("Int64")
    mart["MAIN_USE_CODE"] = mart["MAIN_USE_CODE"].astype(str).str.extract(r"(\d+)", expand=False).fillna("").str.zfill(5)
    mart["NET_AREA"] = pd.to_numeric(mart["NET_AREA"], errors="coerce")
    mart = mart[mart["SIG_CD_GRDP"].notna()].copy()

    target_codes = set(pd.to_numeric(df["SIG_CD_GRDP"], errors="coerce").dropna().astype(int).tolist())

    def remap_sig_code(sig: object) -> object:
        if pd.isna(sig):
            return pd.NA
        code = int(sig)
        if code in target_codes:
            return code
        code_str = f"{code:05d}"
        if len(code_str) == 5:
            combined_4 = int(code_str[:4] + "0")
            if combined_4 in target_codes:
                return combined_4
            combined_3 = int(code_str[:3] + "00")
            if combined_3 in target_codes:
                return combined_3
        return code

    mart["SIG_CD_GRDP_RAW"] = mart["SIG_CD_GRDP"]
    mart["SIG_CD_GRDP"] = mart["SIG_CD_GRDP"].apply(remap_sig_code).astype("Int64")
    remapped_n = int((mart["SIG_CD_GRDP_RAW"] != mart["SIG_CD_GRDP"]).fillna(False).sum())
    if remapped_n > 0:
        log(f"[harmonize] remapped {remapped_n:,} MART records to GRDP municipality codes")

    strict_mask = mart["MAIN_USE_CODE"].isin(set(res_standard))
    extra_mask = mart["MAIN_USE_CODE"].str.startswith(("01", "02"))

    strict_grp = mart.loc[strict_mask].groupby("SIG_CD_GRDP")["NET_AREA"].sum(min_count=1)
    official = pd.DataFrame({
        "SIG_CD_GRDP": strict_grp.index.astype(int),
        "MART_NetArea_Gov": strict_grp.to_numpy(),
    })
    incl_extra = mart.loc[extra_mask].groupby("SIG_CD_GRDP")["NET_AREA"].sum(min_count=1).reset_index()
    incl_extra.columns = ["SIG_CD_GRDP", "MART_NetArea_InclExtra"]
    official = official.merge(incl_extra, how="outer", on="SIG_CD_GRDP")

    df["SIG_CD_GRDP"] = pd.to_numeric(df["SIG_CD_GRDP"], errors="coerce").astype("Int64")
    df = df.merge(official, how="left", on="SIG_CD_GRDP", suffixes=("", "_recalc"))
    for col in ["MART_NetArea_Gov", "MART_NetArea_InclExtra"]:
        alt = f"{col}_recalc"
        if alt in df.columns:
            if col in df.columns:
                orig = pd.to_numeric(df[col], errors="coerce")
                recalc = pd.to_numeric(df[alt], errors="coerce")
                changed = int((orig.fillna(-1) != recalc.fillna(-1)).sum())
                if changed > 0:
                    log(f"[harmonize] refreshed {changed:,} rows for {col} from MART parquet")
                df[col] = recalc.combine_first(orig)
                df = df.drop(columns=[alt])
            else:
                df = df.rename(columns={alt: col})
    return df


def get_gpkg_layer_and_cols(gpkg_path: str) -> Tuple[str, List[str]]:
    conn = sqlite3.connect(gpkg_path)
    try:
        layer = pd.read_sql_query(
            "SELECT table_name FROM gpkg_contents WHERE data_type='features' ORDER BY table_name LIMIT 1",
            conn,
        ).iloc[0, 0]
        cols = pd.read_sql_query(f'PRAGMA table_info("{layer}")', conn)["name"].tolist()
        return str(layer), cols
    finally:
        conn.close()


def read_gpkg_attributes(gpkg_path: str, requested_cols: Sequence[str]) -> pd.DataFrame:
    layer, cols = get_gpkg_layer_and_cols(gpkg_path)
    keep = [c for c in requested_cols if c in cols]
    if not keep:
        raise ValueError(f"None of requested columns found in {gpkg_path}")
    quoted = ", ".join([f'"{c}"' for c in keep])
    conn = sqlite3.connect(gpkg_path)
    try:
        df = pd.read_sql_query(f'SELECT {quoted} FROM "{layer}"', conn)
    finally:
        conn.close()
    return df


def standardize_gapfill_building_df(df: pd.DataFrame) -> pd.DataFrame:
    out = df.copy()

    def get_series(col: str, fill_value: float = np.nan) -> pd.Series:
        return out.get(col, pd.Series(fill_value, index=out.index))

    numeric_cols = [
        "시군구_코드", "NetArea_gf", "연면적...", "ResidentialRatio", "ResidentialRatio_over", "ResidentialRatio_over_fixed",
        "Ground.Floor", "Construction.Year", "HEIGHT_TOP", "HEIGHT_GAPFILLED", "Height_BHE",
        "Stock_GF_Resid_pred", "Stock_Base_Resid_pred", "EC_GF_Resid_pred", "EC_Base_Resid_pred",
    ]
    for col in numeric_cols:
        if col in out.columns:
            out[col] = pd.to_numeric(out[col], errors="coerce")

    out["SIG_CD_GRDP"] = pd.to_numeric(get_series("시군구_코드"), errors="coerce").astype("Int64")
    out["NetArea_gf"] = pd.to_numeric(get_series("NetArea_gf", 0.0), errors="coerce").fillna(0.0)
    out["TotalNetArea_MART"] = pd.to_numeric(get_series("연면적...", 0.0), errors="coerce").fillna(0.0)
    out["ResidentialRatio"] = pd.to_numeric(get_series("ResidentialRatio", 0.0), errors="coerce").fillna(0.0)
    out["ResidentialRatio_over"] = pd.to_numeric(get_series("ResidentialRatio_over", 0.0), errors="coerce").fillna(0.0)
    stored_fixed = pd.to_numeric(get_series("ResidentialRatio_over_fixed", np.nan), errors="coerce")
    if stored_fixed.notna().any():
        out["ResidentialRatio_over_fixed"] = stored_fixed.fillna(out["ResidentialRatio_over"])
    else:
        over_corr = out["ResidentialRatio_over"].copy()
        mask_zero_over = (over_corr == 0) & (out["ResidentialRatio"] > 0)
        over_corr.loc[mask_zero_over] = out.loc[mask_zero_over, "ResidentialRatio"]
        out["ResidentialRatio_over_fixed"] = over_corr
    out["Resid_Title_YN"] = coerce_bool(out.get("Resid_Title_YN", pd.Series(False, index=out.index)))

    has_registry_area = out["TotalNetArea_MART"] > 0
    out["base_res_over_area"] = out["TotalNetArea_MART"] * out["ResidentialRatio_over_fixed"]
    out["gf_res_over_area"] = out["NetArea_gf"] * out["ResidentialRatio_over_fixed"]
    out["gross_mixed_use_add_abs"] = np.where(
        (~out["Resid_Title_YN"]) & has_registry_area & (out["ResidentialRatio_over_fixed"] > 0),
        out["base_res_over_area"],
        0.0,
    )
    out["strict_undercoverage_abs"] = np.where(
        has_registry_area,
        out["gf_res_over_area"] - out["base_res_over_area"],
        0.0,
    )
    out["undercoverage_positive_add_area"] = np.where(
        has_registry_area,
        np.maximum(out["gf_res_over_area"] - out["base_res_over_area"], 0.0),
        0.0,
    )
    out["strict_omission_abs"] = np.where(
        (~has_registry_area) & (out["ResidentialRatio_over_fixed"] > 0),
        out["gf_res_over_area"],
        0.0,
    )
    out["gapfill_add_area"] = out["undercoverage_positive_add_area"] + out["strict_omission_abs"]

    out["Stock_GF_Resid_pred"] = pd.to_numeric(get_series("Stock_GF_Resid_pred", 0.0), errors="coerce").fillna(0.0)
    out["Stock_Base_Resid_pred"] = pd.to_numeric(get_series("Stock_Base_Resid_pred", 0.0), errors="coerce").fillna(0.0)
    out["EC_GF_Resid_pred"] = pd.to_numeric(get_series("EC_GF_Resid_pred", 0.0), errors="coerce").fillna(0.0)
    out["EC_Base_Resid_pred"] = pd.to_numeric(get_series("EC_Base_Resid_pred", 0.0), errors="coerce").fillna(0.0)
    out["gapfill_add_stock_kg"] = np.maximum(out["Stock_GF_Resid_pred"] - out["Stock_Base_Resid_pred"], 0.0)
    out["gapfill_add_ec_kgCO2"] = np.maximum(out["EC_GF_Resid_pred"] - out["EC_Base_Resid_pred"], 0.0)

    floor_bin = pd.cut(
        pd.to_numeric(get_series("Ground.Floor"), errors="coerce"),
        bins=[0, 2, 4, 9, np.inf],
        labels=FLOOR_BIN_ORDER[:-1],
        include_lowest=True,
    )
    out["floor_bin"] = floor_bin.astype("object").fillna("Unknown")
    year_bin = pd.cut(
        pd.to_numeric(get_series("Construction.Year"), errors="coerce"),
        bins=[0, 1989, 1999, 2009, 2019, np.inf],
        labels=YEAR_BIN_ORDER[:-1],
        include_lowest=True,
    )
    out["year_bin"] = year_bin.astype("object").fillna("Unknown")

    archetype = out.get("ArcheType", pd.Series("Unknown", index=out.index))
    archetype = archetype.fillna("Unknown").astype(str).str.strip()
    archetype = archetype.replace({"": "Unknown", "nan": "Unknown", "None": "Unknown"})
    out["ArcheType_clean"] = archetype
    return out


def coerce_bool(series: pd.Series) -> pd.Series:
    if pd.api.types.is_bool_dtype(series):
        return series.fillna(False)
    s = series.astype(str).str.strip().str.lower()
    return s.isin({"true", "t", "1", "yes"})


def build_building_level_cache(
    building_gpkg_dir: str,
    cache_dir: str,
    rebuild: bool = False,
) -> Tuple[pd.DataFrame, pd.DataFrame]:
    ensure_dir(cache_dir)
    muni_cache = os.path.join(cache_dir, "building_level_municipality_enrichment_v4_5_3_gapdiag_v2.csv")
    arch_cache = os.path.join(cache_dir, "building_level_archetype_enrichment_v4_5_3_gapdiag_v2.csv")
    if (not rebuild) and os.path.exists(muni_cache) and os.path.exists(arch_cache):
        log(f"[cache] building enrichment: {muni_cache}")
        return pd.read_csv(muni_cache), pd.read_csv(arch_cache)

    files = sorted(Path(building_gpkg_dir).glob("*_buildingSHP_MARTinfo_v4_5_3.gpkg"))
    if not files:
        raise FileNotFoundError(f"No regional gpkg files found in {building_gpkg_dir}")

    req_cols = [
        "시군구_코드", "ArcheType", "NetArea_gf", "연면적...", "ResidentialRatio", "ResidentialRatio_over", "ResidentialRatio_over_fixed",
        "Resid_Title_YN", "GRO_FLO_CO", "HEIGHT_TOP", "HEIGHT_GAPFILLED", "Height_BHE",
    ]

    muni_rows: List[pd.DataFrame] = []
    arch_rows: List[pd.DataFrame] = []

    for gpkg in files:
        log(f"[gpkg] {gpkg.name}")
        b = read_gpkg_attributes(str(gpkg), req_cols)
        b["SIG_CD_GRDP"] = pd.to_numeric(b.get("시군구_코드"), errors="coerce").astype("Int64")
        b = b[b["SIG_CD_GRDP"].notna()].copy()
        b["ArcheType"] = b.get("ArcheType", pd.Series(index=b.index, dtype=object)).fillna("Unknown")
        b["NetArea_gf"] = pd.to_numeric(b.get("NetArea_gf"), errors="coerce").fillna(0.0)
        b["TotalNetArea_MART"] = pd.to_numeric(b.get("연면적..."), errors="coerce").fillna(0.0)
        b["ResidentialRatio"] = pd.to_numeric(b.get("ResidentialRatio"), errors="coerce").fillna(0.0)
        b["ResidentialRatio_over"] = pd.to_numeric(b.get("ResidentialRatio_over"), errors="coerce").fillna(0.0)
        stored_fixed = pd.to_numeric(b.get("ResidentialRatio_over_fixed"), errors="coerce")
        if stored_fixed.notna().any():
            b["ResidentialRatio_over_fixed"] = stored_fixed.fillna(b["ResidentialRatio_over"])
        else:
            over_corr = b["ResidentialRatio_over"].copy()
            mask_zero_over = (over_corr == 0) & (b["ResidentialRatio"] > 0)
            over_corr.loc[mask_zero_over] = b.loc[mask_zero_over, "ResidentialRatio"]
            b["ResidentialRatio_over_fixed"] = over_corr
        b["Resid_Title_YN"] = coerce_bool(b.get("Resid_Title_YN", pd.Series(False, index=b.index)))
        b["GRO_FLO_CO"] = pd.to_numeric(b.get("GRO_FLO_CO"), errors="coerce")
        b["HEIGHT_TOP"] = pd.to_numeric(b.get("HEIGHT_TOP"), errors="coerce")
        b["HEIGHT_GAPFILLED"] = pd.to_numeric(b.get("HEIGHT_GAPFILLED"), errors="coerce")
        b["Height_BHE"] = pd.to_numeric(b.get("Height_BHE"), errors="coerce")

        b["base_res_area"] = b["TotalNetArea_MART"] * b["ResidentialRatio"]
        b["base_res_over_area"] = b["TotalNetArea_MART"] * b["ResidentialRatio_over_fixed"]
        b["gf_res_area"] = b["NetArea_gf"] * b["ResidentialRatio"]
        b["gf_res_over_area"] = b["NetArea_gf"] * b["ResidentialRatio_over_fixed"]

        has_registry_area = b["TotalNetArea_MART"] > 0
        b["proxy_mixed_use_gross_add_abs"] = np.where((~b["Resid_Title_YN"]) & has_registry_area & (b["ResidentialRatio_over_fixed"] > 0), b["base_res_over_area"], 0.0)
        b["strict_undercoverage_abs"] = np.where(has_registry_area, b["gf_res_over_area"] - b["base_res_over_area"], 0.0)
        b["strict_omission_abs"] = np.where((~has_registry_area) & (b["ResidentialRatio_over_fixed"] > 0), b["gf_res_over_area"], 0.0)
        b["strict_undercoverage_positive_abs"] = np.where(has_registry_area, np.maximum(b["gf_res_over_area"] - b["base_res_over_area"], 0.0), 0.0)
        b["strict_undercoverage_negative_abs"] = np.where(has_registry_area, np.minimum(b["gf_res_over_area"] - b["base_res_over_area"], 0.0), 0.0)
        b["missing_netarea_registry"] = (~has_registry_area).astype(int)
        b["missing_floorcount_registry"] = (b["GRO_FLO_CO"].isna() | (b["GRO_FLO_CO"] <= 0)).astype(int)
        b["missing_height_registry"] = (b["HEIGHT_TOP"].isna() | (b["HEIGHT_TOP"] <= 0)).astype(int)
        b["used_bhe_height_fallback"] = (b["HEIGHT_GAPFILLED"].isna() & b["Height_BHE"].notna()).astype(int)

        muni = b.groupby("SIG_CD_GRDP", as_index=False).agg(
            base_res_area=("base_res_area", "sum"),
            base_res_over_area=("base_res_over_area", "sum"),
            gf_res_area=("gf_res_area", "sum"),
            gf_res_over_area=("gf_res_over_area", "sum"),
            proxy_mixed_use_gross_add_abs=("proxy_mixed_use_gross_add_abs", "sum"),
            strict_undercoverage_abs=("strict_undercoverage_abs", "sum"),
            strict_omission_abs=("strict_omission_abs", "sum"),
            strict_undercoverage_positive_abs=("strict_undercoverage_positive_abs", "sum"),
            strict_undercoverage_negative_abs=("strict_undercoverage_negative_abs", "sum"),
            n_buildings=("SIG_CD_GRDP", "size"),
            missing_netarea_registry_rate=("missing_netarea_registry", "mean"),
            missing_floorcount_registry_rate=("missing_floorcount_registry", "mean"),
            missing_height_registry_rate=("missing_height_registry", "mean"),
            bhe_height_fallback_rate=("used_bhe_height_fallback", "mean"),
        )
        muni["basement_effect_base_abs"] = muni["base_res_area"] - muni["base_res_over_area"]
        muni["basement_effect_final_abs"] = muni["gf_res_area"] - muni["gf_res_over_area"]
        muni["SIG_CD_GRDP"] = muni["SIG_CD_GRDP"].astype(int)
        muni_rows.append(muni)

        arch = b[b["ArcheType"].isin(ARCHETYPES)].groupby(["SIG_CD_GRDP", "ArcheType"], as_index=False).agg(
            area_base_res_over=("base_res_over_area", "sum"),
            area_gf_res_over=("gf_res_over_area", "sum"),
        )
        arch["gap_area_res_over"] = arch["area_gf_res_over"] - arch["area_base_res_over"]
        arch_rows.append(arch)

    muni_df = pd.concat(muni_rows, ignore_index=True).groupby("SIG_CD_GRDP", as_index=False).sum(numeric_only=True)
    arch_df = pd.concat(arch_rows, ignore_index=True).groupby(["SIG_CD_GRDP", "ArcheType"], as_index=False).sum(numeric_only=True)

    pivot = arch_df.pivot(index="SIG_CD_GRDP", columns="ArcheType", values="area_gf_res_over").add_prefix("gf_resadj_area_")
    pivot_base = arch_df.pivot(index="SIG_CD_GRDP", columns="ArcheType", values="area_base_res_over").add_prefix("base_resadj_area_")
    pivot_gap = arch_df.pivot(index="SIG_CD_GRDP", columns="ArcheType", values="gap_area_res_over").add_prefix("gap_resadj_area_")
    arch_wide = pd.concat([pivot, pivot_base, pivot_gap], axis=1).reset_index()
    arch_wide.columns = [str(c) for c in arch_wide.columns]
    muni_df = muni_df.merge(arch_wide, how="left", on="SIG_CD_GRDP")

    mf_cols = [f"gf_resadj_area_{a}" for a in ["MF-PC-low", "MF-WL-high", "MF-WL-low"] if f"gf_resadj_area_{a}" in muni_df.columns]
    sf_col = "gf_resadj_area_SF-WL-low"
    if mf_cols and sf_col in muni_df.columns:
        muni_df["Apartment_share_resadj_gf"] = safe_div(muni_df[mf_cols].sum(axis=1), muni_df[mf_cols].sum(axis=1) + muni_df[sf_col])
    else:
        muni_df["Apartment_share_resadj_gf"] = np.nan

    mf_cols_base = [f"base_resadj_area_{a}" for a in ["MF-PC-low", "MF-WL-high", "MF-WL-low"] if f"base_resadj_area_{a}" in muni_df.columns]
    sf_col_base = "base_resadj_area_SF-WL.low"  # legacy typo guard
    sf_col_base2 = "base_resadj_area_SF-WL-low"
    sf_pick = sf_col_base2 if sf_col_base2 in muni_df.columns else sf_col_base
    if mf_cols_base and sf_pick in muni_df.columns:
        muni_df["Apartment_share_resadj_base"] = safe_div(muni_df[mf_cols_base].sum(axis=1), muni_df[mf_cols_base].sum(axis=1) + muni_df[sf_pick])
    else:
        muni_df["Apartment_share_resadj_base"] = np.nan

    muni_df.to_csv(muni_cache, index=False)
    arch_df.to_csv(arch_cache, index=False)
    return muni_df, arch_df


def compute_national_gap_diagnostics(building_gpkg_dir: str) -> Tuple[pd.DataFrame, pd.DataFrame]:
    files = sorted(Path(building_gpkg_dir).glob("*_buildingSHP_MARTinfo_v4_5_3.gpkg"))
    if not files:
        raise FileNotFoundError(f"No regional gpkg files found in {building_gpkg_dir}")

    req_cols = [
        "시군구_코드", "NetArea_gf", "연면적...", "ResidentialRatio", "ResidentialRatio_over", "ResidentialRatio_over_fixed", "Resid_Title_YN",
    ]
    totals = {
        "gross_mixed_use_add_m2": 0.0,
        "strict_undercoverage_m2": 0.0,
        "strict_omission_m2": 0.0,
        "strict_omission_with_sig_m2": 0.0,
        "strict_omission_missing_sig_m2": 0.0,
    }

    for gpkg in files:
        b = standardize_gapfill_building_df(read_gpkg_attributes(str(gpkg), req_cols))
        has_sig = b["SIG_CD_GRDP"].notna()
        strict_omit_with_sig = np.where((b["strict_omission_abs"] > 0) & has_sig, b["strict_omission_abs"], 0.0)
        strict_omit_missing_sig = np.where((b["strict_omission_abs"] > 0) & (~has_sig), b["strict_omission_abs"], 0.0)

        totals["gross_mixed_use_add_m2"] += float(b["gross_mixed_use_add_abs"].sum())
        totals["strict_undercoverage_m2"] += float(b["strict_undercoverage_abs"].sum())
        totals["strict_omission_m2"] += float(b["strict_omission_abs"].sum())
        totals["strict_omission_with_sig_m2"] += float(np.sum(strict_omit_with_sig))
        totals["strict_omission_missing_sig_m2"] += float(np.sum(strict_omit_missing_sig))

    strict_gapfill = pd.DataFrame([{
        "Level": "National",
        "Strict_undercoverage_abs_m2": totals["strict_undercoverage_m2"],
        "Strict_omission_abs_m2": totals["strict_omission_m2"],
        "Strict_omission_with_sig_m2": totals["strict_omission_with_sig_m2"],
        "Strict_omission_missing_sig_m2": totals["strict_omission_missing_sig_m2"],
        "Gapfill_total_abs_m2": totals["strict_undercoverage_m2"] + totals["strict_omission_m2"],
    }])
    mixeduse_recon = pd.DataFrame([{
        "Level": "National",
        "Gross_mixed_use_add_m2": totals["gross_mixed_use_add_m2"],
    }])
    return strict_gapfill, mixeduse_recon


def compute_gapfill_building_profiles(building_gpkg_dir: str) -> Tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame]:
    files = sorted(Path(building_gpkg_dir).glob("*_buildingSHP_MARTinfo_v4_5_3.gpkg"))
    if not files:
        raise FileNotFoundError(f"No regional gpkg files found in {building_gpkg_dir}")

    req_cols = [
        "NetArea_gf", "연면적...", "ResidentialRatio", "ResidentialRatio_over", "ResidentialRatio_over_fixed", "Resid_Title_YN",
        "Ground.Floor", "Construction.Year", "ArcheType",
    ]
    overall_acc: Dict[str, Dict[str, float]] = {
        s: {"building_count": 0.0, "add_area_m2": 0.0} for s in GAPFILL_SCENARIO_LABELS
    }
    profile_acc: Dict[Tuple[str, str, str], Dict[str, float]] = defaultdict(lambda: {"building_count": 0.0, "add_area_m2": 0.0})

    for gpkg in files:
        b = standardize_gapfill_building_df(read_gpkg_attributes(str(gpkg), req_cols))
        scenario_defs = {
            "Gapfill_total": ("gapfill_add_area", b["gapfill_add_area"] > 0),
            "Omission": ("strict_omission_abs", b["strict_omission_abs"] > 0),
            "Undercoverage_positive": ("undercoverage_positive_add_area", b["undercoverage_positive_add_area"] > 0),
        }
        for scenario, (area_col, mask) in scenario_defs.items():
            area = pd.to_numeric(b[area_col], errors="coerce").fillna(0.0)
            overall_acc[scenario]["building_count"] += float(mask.sum())
            overall_acc[scenario]["add_area_m2"] += float(area[mask].sum())

            for dimension, col, order in [
                ("floor_bin", "floor_bin", FLOOR_BIN_ORDER),
                ("year_bin", "year_bin", YEAR_BIN_ORDER),
            ]:
                count_series = b.loc[mask, col].value_counts(dropna=False)
                area_series = b.loc[mask].groupby(col, dropna=False)[area_col].sum(min_count=1)
                for val in order:
                    key = (scenario, dimension, str(val))
                    profile_acc[key]["building_count"] += float(count_series.get(val, 0.0))
                    profile_acc[key]["add_area_m2"] += float(area_series.get(val, 0.0))

            arch_count = b.loc[mask, "ArcheType_clean"].value_counts(dropna=False)
            arch_area = b.loc[mask].groupby("ArcheType_clean", dropna=False)[area_col].sum(min_count=1)
            all_arch = set(arch_count.index.astype(str)) | set(arch_area.index.astype(str))
            for val in all_arch:
                key = (scenario, "archetype", str(val))
                profile_acc[key]["building_count"] += float(arch_count.get(val, 0.0))
                profile_acc[key]["add_area_m2"] += float(arch_area.get(val, 0.0))

    overall_rows = []
    for scenario, acc in overall_acc.items():
        overall_rows.append({
            "scenario": scenario,
            "scenario_label": GAPFILL_SCENARIO_LABELS[scenario],
            "building_count": int(acc["building_count"]),
            "add_area_m2": acc["add_area_m2"],
            "add_area_million_m2": acc["add_area_m2"] / 1e6,
        })
    overall_df = pd.DataFrame(overall_rows)

    profile_rows = []
    for (scenario, dimension, bin_value), acc in profile_acc.items():
        profile_rows.append({
            "scenario": scenario,
            "scenario_label": GAPFILL_SCENARIO_LABELS[scenario],
            "dimension": dimension,
            "bin_value": bin_value,
            "building_count": int(acc["building_count"]),
            "add_area_m2": acc["add_area_m2"],
        })
    profile_df = pd.DataFrame(profile_rows)
    if not profile_df.empty:
        count_totals = profile_df.groupby(["scenario", "dimension"], observed=False)["building_count"].transform("sum")
        area_totals = profile_df.groupby(["scenario", "dimension"], observed=False)["add_area_m2"].transform("sum")
        profile_df["count_share"] = safe_div(profile_df["building_count"], count_totals)
        profile_df["area_share"] = safe_div(profile_df["add_area_m2"], area_totals)

    def profile_share(scenario: str, dimension: str, bin_value: str, col: str) -> float:
        if profile_df.empty:
            return np.nan
        hit = profile_df[
            profile_df["scenario"].eq(scenario) &
            profile_df["dimension"].eq(dimension) &
            profile_df["bin_value"].eq(bin_value)
        ]
        if hit.empty:
            return 0.0
        return float(hit.iloc[0][col])

    summary_rows = []
    for scenario in GAPFILL_SCENARIO_LABELS:
        pre2010_area_share = sum(profile_share(scenario, "year_bin", b, "area_share") for b in ["<=1989", "1990s", "2000s"])
        y2010plus_area_share = sum(profile_share(scenario, "year_bin", b, "area_share") for b in ["2010s", "2020+"])
        summary_rows.append({
            "scenario": scenario,
            "scenario_label": GAPFILL_SCENARIO_LABELS[scenario],
            "building_count": int(overall_acc[scenario]["building_count"]),
            "add_area_m2": overall_acc[scenario]["add_area_m2"],
            "add_area_million_m2": overall_acc[scenario]["add_area_m2"] / 1e6,
            "count_share_1_2F": profile_share(scenario, "floor_bin", "1-2F", "count_share"),
            "area_share_1_2F": profile_share(scenario, "floor_bin", "1-2F", "area_share"),
            "area_share_10Fplus": profile_share(scenario, "floor_bin", "10F+", "area_share"),
            "area_share_pre2010": pre2010_area_share,
            "area_share_2010plus": y2010plus_area_share,
            "count_share_SF_WL_low": profile_share(scenario, "archetype", "SF-WL-low", "count_share"),
            "area_share_SF_WL_low": profile_share(scenario, "archetype", "SF-WL-low", "area_share"),
            "area_share_MF_WL_high": profile_share(scenario, "archetype", "MF-WL-high", "area_share"),
        })
    summary_df = pd.DataFrame(summary_rows)

    notes_df = pd.DataFrame([
        {
            "item": "Construction.Year interpretation",
            "note": "Construction.Year is the BHENET_3 proxy year: use-approval year first, then start date, permit year, permit date; missing values are imputed from structure and clipped to training ranges.",
        },
        {
            "item": "Ground.Floor interpretation",
            "note": "Ground.Floor is the BHENET_3 gap-filled floor-count field, combining registry floors, alternative floor fields, and height-based estimation.",
        },
        {
            "item": "Undercoverage_positive definition",
            "note": "Under-coverage in this table includes only positive additions: max(gap-filled residential area - baseline residential area, 0) when registry area exists.",
        },
    ])
    return summary_df, profile_df, notes_df


def compute_gapfill_mi_coverage_diagnostics(building_gpkg_dir: str) -> Tuple[pd.DataFrame, pd.DataFrame]:
    files = sorted(Path(building_gpkg_dir).glob("*_buildingSHP_MARTinfo_v4_5_3.gpkg"))
    if not files:
        raise FileNotFoundError(f"No regional gpkg files found in {building_gpkg_dir}")

    req_cols = [
        "Building_PK", "ArcheType", "Ground.Floor",
        "NetArea_gf", "연면적...", "ResidentialRatio", "ResidentialRatio_over", "ResidentialRatio_over_fixed", "Resid_Title_YN",
        "Stock_GF_Resid_pred", "Stock_Base_Resid_pred", "EC_GF_Resid_pred", "EC_Base_Resid_pred",
    ]
    overall_acc: Dict[str, Dict[str, float]] = {
        s: {
            "building_count": 0.0,
            "add_area_m2": 0.0,
            "stock_uplift_kg": 0.0,
            "zero_stock_building_count": 0.0,
            "zero_stock_area_m2": 0.0,
            "zero_ec_building_count": 0.0,
            "zero_ec_area_m2": 0.0,
            "missing_pk_building_count": 0.0,
            "missing_pk_area_m2": 0.0,
            "nonzero_stock_area_m2": 0.0,
            "nonzero_stock_uplift_kg": 0.0,
        }
        for s in GAPFILL_SCENARIO_LABELS
    }
    profile_acc: Dict[Tuple[str, str, str], Dict[str, float]] = defaultdict(
        lambda: {"add_area_m2": 0.0, "zero_stock_area_m2": 0.0, "missing_pk_area_m2": 0.0}
    )

    for gpkg in files:
        b = standardize_gapfill_building_df(read_gpkg_attributes(str(gpkg), req_cols))
        building_pk = b.get("Building_PK", pd.Series(np.nan, index=b.index))
        building_pk_missing = building_pk.isna() | building_pk.astype(str).str.strip().isin(["", "None", "nan"])
        stock_gf = pd.to_numeric(b.get("Stock_GF_Resid_pred", pd.Series(0.0, index=b.index)), errors="coerce").fillna(0.0)
        stock_base = pd.to_numeric(b.get("Stock_Base_Resid_pred", pd.Series(0.0, index=b.index)), errors="coerce").fillna(0.0)
        ec_gf = pd.to_numeric(b.get("EC_GF_Resid_pred", pd.Series(0.0, index=b.index)), errors="coerce").fillna(0.0)
        ec_base = pd.to_numeric(b.get("EC_Base_Resid_pred", pd.Series(0.0, index=b.index)), errors="coerce").fillna(0.0)
        stock_diff = stock_gf - stock_base
        zero_stock = stock_gf <= 0
        zero_ec = ec_gf <= 0

        scenario_defs = {
            "Gapfill_total": ("gapfill_add_area", b["gapfill_add_area"] > 0),
            "Omission": ("strict_omission_abs", b["strict_omission_abs"] > 0),
            "Undercoverage_positive": ("undercoverage_positive_add_area", b["undercoverage_positive_add_area"] > 0),
        }
        for scenario, (area_col, mask) in scenario_defs.items():
            area = pd.to_numeric(b[area_col], errors="coerce").fillna(0.0)
            overall_acc[scenario]["building_count"] += float(mask.sum())
            overall_acc[scenario]["add_area_m2"] += float(area[mask].sum())
            overall_acc[scenario]["stock_uplift_kg"] += float(stock_diff[mask].sum())
            overall_acc[scenario]["zero_stock_building_count"] += float((mask & zero_stock).sum())
            overall_acc[scenario]["zero_stock_area_m2"] += float(area[mask & zero_stock].sum())
            overall_acc[scenario]["zero_ec_building_count"] += float((mask & zero_ec).sum())
            overall_acc[scenario]["zero_ec_area_m2"] += float(area[mask & zero_ec].sum())
            overall_acc[scenario]["missing_pk_building_count"] += float((mask & building_pk_missing).sum())
            overall_acc[scenario]["missing_pk_area_m2"] += float(area[mask & building_pk_missing].sum())
            overall_acc[scenario]["nonzero_stock_area_m2"] += float(area[mask & (~zero_stock)].sum())
            overall_acc[scenario]["nonzero_stock_uplift_kg"] += float(stock_diff[mask & (~zero_stock)].sum())

            for dimension, col, order in [
                ("floor_bin", "floor_bin", FLOOR_BIN_ORDER),
                ("archetype", "ArcheType_clean", []),
            ]:
                if dimension == "floor_bin":
                    bins = order
                else:
                    bins = sorted(set(b.loc[mask, col].astype(str)))
                for val in bins:
                    submask = mask & b[col].astype(str).eq(str(val))
                    key = (scenario, dimension, str(val))
                    profile_acc[key]["add_area_m2"] += float(area[submask].sum())
                    profile_acc[key]["zero_stock_area_m2"] += float(area[submask & zero_stock].sum())
                    profile_acc[key]["missing_pk_area_m2"] += float(area[submask & building_pk_missing].sum())

    summary_rows = []
    for scenario, acc in overall_acc.items():
        add_area = acc["add_area_m2"]
        building_count = acc["building_count"]
        summary_rows.append({
            "scenario": scenario,
            "scenario_label": GAPFILL_SCENARIO_LABELS[scenario],
            "building_count": int(building_count),
            "add_area_m2": add_area,
            "add_area_million_m2": add_area / 1e6,
            "stock_uplift_kg": acc["stock_uplift_kg"],
            "stock_uplift_Mt": acc["stock_uplift_kg"] / 1e9,
            "stock_uplift_intensity_kg_m2": safe_div(acc["stock_uplift_kg"], add_area),
            "zero_stock_building_share": safe_div(acc["zero_stock_building_count"], building_count),
            "zero_stock_area_share": safe_div(acc["zero_stock_area_m2"], add_area),
            "zero_ec_area_share": safe_div(acc["zero_ec_area_m2"], add_area),
            "missing_building_pk_area_share": safe_div(acc["missing_pk_area_m2"], add_area),
            "nonzero_stock_area_share": safe_div(acc["nonzero_stock_area_m2"], add_area),
            "nonzero_stock_uplift_intensity_kg_m2": safe_div(acc["nonzero_stock_uplift_kg"], acc["nonzero_stock_area_m2"]),
        })
    summary_df = pd.DataFrame(summary_rows)

    profile_rows = []
    for (scenario, dimension, bin_value), acc in profile_acc.items():
        profile_rows.append({
            "scenario": scenario,
            "scenario_label": GAPFILL_SCENARIO_LABELS[scenario],
            "dimension": dimension,
            "bin_value": bin_value,
            "add_area_m2": acc["add_area_m2"],
            "zero_stock_area_m2": acc["zero_stock_area_m2"],
            "missing_pk_area_m2": acc["missing_pk_area_m2"],
        })
    profile_df = pd.DataFrame(profile_rows)
    if not profile_df.empty:
        area_total = profile_df.groupby(["scenario", "dimension"], observed=False)["add_area_m2"].transform("sum")
        profile_df["area_share"] = safe_div(profile_df["add_area_m2"], area_total)
        profile_df["zero_stock_area_share_within_bin"] = safe_div(profile_df["zero_stock_area_m2"], profile_df["add_area_m2"])
        profile_df["zero_stock_area_share_of_total"] = safe_div(profile_df["zero_stock_area_m2"], area_total)
        profile_df["missing_pk_area_share_within_bin"] = safe_div(profile_df["missing_pk_area_m2"], profile_df["add_area_m2"])
    return summary_df, profile_df


def compute_metrics(df: pd.DataFrame) -> pd.DataFrame:
    out = df.copy()
    out["Province_roman"] = out["Province"].map(PROVINCE_ROMAN).fillna(out["Province"])
    out["MetroClass"] = np.where(out["Province"].isin(METRO_PROVINCES), "Metropolitan", "Non-metropolitan")

    for c in [
        "MART_NetArea_Gov", "MART_NetArea_InclExtra",
        "ResidNetArea_base", "ResidNetArea_base_over", "ResidNetArea_gf", "ResidNetArea_gf_over", "ResidNetArea_gf_MARTYN",
        "Concrete_gf", "Steel_gf", "EC_Concrete_gf", "EC_Steel_gf",
        "Concrete_base", "Steel_base", "EC_Concrete_base", "EC_Steel_base",
        "Population_2021", "N_Building",
    ]:
        if c in out.columns:
            out[c] = pd.to_numeric(out[c], errors="coerce")

    out["A_official"] = out["MART_NetArea_Gov"]
    out["A_official_expanded"] = out["MART_NetArea_InclExtra"]
    out["A_mixed"] = out["ResidNetArea_base_over"]
    out["A_final"] = out["ResidNetArea_gf_over"]

    out["Existing_gap_ratio"] = safe_div(out["A_final"], out["A_mixed"])
    out["New_total_gap_ratio"] = safe_div(out["A_final"], out["A_official"])
    out["Expanded_total_gap_ratio"] = safe_div(out["A_final"], out["A_official_expanded"])

    out["Gap_total_abs"] = out["A_final"] - out["A_official"]
    out["Gap_mixed_abs"] = out["A_mixed"] - out["A_official"]
    out["Gap_omission_abs"] = out["A_final"] - out["A_mixed"]
    out["Gap_mixed_share_of_total_gap"] = safe_div(out["Gap_mixed_abs"], out["Gap_total_abs"])
    out["Gap_omission_share_of_total_gap"] = safe_div(out["Gap_omission_abs"], out["Gap_total_abs"])

    out["Gap_mixed_strict_abs"] = out["ResidNetArea_base"] - out["A_official"]
    out["Gap_aboveground_abs"] = out["ResidNetArea_base_over"] - out["ResidNetArea_base"]
    out["Gap_aboveground_final_abs"] = out["ResidNetArea_gf_over"] - out["ResidNetArea_gf"]

    out["MS_total_kg"] = out["Concrete_gf"] + out["Steel_gf"]
    out["MS_total_base_kg"] = out.get("Concrete_base", np.nan) + out.get("Steel_base", np.nan)
    out["EC_total_kgCO2"] = out["EC_Concrete_gf"] + out["EC_Steel_gf"]
    out["EC_total_base_kgCO2"] = out.get("EC_Concrete_base", np.nan) + out.get("EC_Steel_base", np.nan)

    out["MS_per_capita_t"] = safe_div(out["MS_total_kg"], out["Population_2021"]) / 1e3
    out["EC_per_capita_tCO2"] = safe_div(out["EC_total_kgCO2"], out["Population_2021"]) / 1e3
    out["MS_intensity_kg_m2"] = safe_div(out["MS_total_kg"], out["A_final"])
    out["EC_intensity_kgCO2_m2"] = safe_div(out["EC_total_kgCO2"], out["A_final"])
    out["Steel_Concrete_ratio"] = safe_div(out["Steel_gf"], out["Concrete_gf"])
    out["EC_per_ton_material_tCO2_tmat"] = safe_div(out["EC_total_kgCO2"], out["MS_total_kg"])

    out["MS_per_capita_base_t"] = safe_div(out["MS_total_base_kg"], out["Population_2021"]) / 1e3
    out["EC_per_capita_base_tCO2"] = safe_div(out["EC_total_base_kgCO2"], out["Population_2021"]) / 1e3
    out["MS_intensity_base_kg_m2"] = safe_div(out["MS_total_base_kg"], out["A_mixed"])
    out["EC_intensity_base_kgCO2_m2"] = safe_div(out["EC_total_base_kgCO2"], out["A_mixed"])

    return out


def drop_mean_columns(df: pd.DataFrame) -> pd.DataFrame:
    mean_cols = [c for c in df.columns if "_mean" in str(c)]
    if not mean_cols:
        return df
    return df.drop(columns=mean_cols)


def summarize_level(df: pd.DataFrame, group_cols: Sequence[str], label: str) -> pd.DataFrame:
    if group_cols:
        grp = df.groupby(list(group_cols), dropna=False)
    else:
        grp = [((), df)]

    rows = []
    for key, g in grp:
        row: Dict[str, object] = {}
        if group_cols:
            if not isinstance(key, tuple):
                key = (key,)
            for c, v in zip(group_cols, key):
                row[c] = v
        else:
            row["Level"] = label

        pop = g["Population_2021"].sum()
        a_off = g["A_official"].sum(min_count=1)
        a_off_ex = g["A_official_expanded"].sum(min_count=1)
        a_mix = g["A_mixed"].sum(min_count=1)
        a_final = g["A_final"].sum(min_count=1)
        ms = g["MS_total_kg"].sum(min_count=1)
        ec = g["EC_total_kgCO2"].sum(min_count=1)
        conc = g["Concrete_gf"].sum(min_count=1)
        steel = g["Steel_gf"].sum(min_count=1)
        row.update({
            "Population_total": pop,
            "N_buildings": g["N_Building"].sum(min_count=1) if "N_Building" in g.columns else np.nan,
            "A_official_m2": a_off,
            "A_official_expanded_m2": a_off_ex,
            "A_mixed_m2": a_mix,
            "A_final_m2": a_final,
            "Existing_gap_ratio_weighted": safe_div(a_final, a_mix),
            "New_total_gap_ratio_weighted": safe_div(a_final, a_off),
            "Expanded_total_gap_ratio_weighted": safe_div(a_final, a_off_ex),
            "Gap_total_abs_m2": a_final - a_off,
            "Gap_mixed_abs_m2": a_mix - a_off,
            "Gap_omission_abs_m2": a_final - a_mix,
            "Gap_mixed_share_of_total_gap": safe_div(a_mix - a_off, a_final - a_off),
            "Gap_omission_share_of_total_gap": safe_div(a_final - a_mix, a_final - a_off),
            "Total_stock_Mt": ms / 1e9,
            "Concrete_stock_Mt": conc / 1e9,
            "Steel_stock_Mt": steel / 1e9,
            "Total_EC_MtCO2": ec / 1e9,
            "Stock_per_capita_t": safe_div(ms, pop) / 1e3,
            "EC_per_capita_tCO2": safe_div(ec, pop) / 1e3,
            "Stock_intensity_kg_m2": safe_div(ms, a_final),
            "EC_intensity_kgCO2_m2": safe_div(ec, a_final),
            "Steel_Concrete_ratio": safe_div(steel, conc),
            "Municipality_count": len(g),
        })
        for src_col, prefix in [
            ("New_total_gap_ratio", "New_total_gap_ratio"),
            ("Existing_gap_ratio", "Existing_gap_ratio"),
            ("Gap_mixed_share_of_total_gap", "Gap_mixed_share"),
            ("Gap_omission_share_of_total_gap", "Gap_omission_share"),
        ]:
            q = qstats(g[src_col])
            for stat, val in q.items():
                row[f"{prefix}_{stat}"] = val
        rows.append(row)
    return pd.DataFrame(rows)


def summarize_proxy_gap(df: pd.DataFrame, group_cols: Sequence[str], label: str) -> pd.DataFrame:
    if group_cols:
        grp = df.groupby(list(group_cols), dropna=False)
    else:
        grp = [((), df)]

    rows = []
    for key, g in grp:
        row: Dict[str, object] = {}
        if group_cols:
            if not isinstance(key, tuple):
                key = (key,)
            for c, v in zip(group_cols, key):
                row[c] = v
        else:
            row["Level"] = label
        total_gap = g["Gap_total_abs"].sum(min_count=1)
        proxy_mixed = g["proxy_mixed_use_gross_add_abs"].sum(min_count=1)
        net_mixed = g["Gap_mixed_abs"].sum(min_count=1)
        implied_offset = proxy_mixed - net_mixed
        row.update({
            "Gap_total_abs_m2": total_gap,
            "Proxy_mixed_use_gross_add_m2": proxy_mixed,
            "Net_mixed_use_gap_m2": net_mixed,
            "Implied_mixed_use_offset_m2": implied_offset,
            "Proxy_mixed_use_gross_add_share_of_total_gap": safe_div(proxy_mixed, total_gap),
            "Net_mixed_use_gap_share_of_total_gap": safe_div(net_mixed, total_gap),
            "Implied_mixed_use_offset_share_of_total_gap": safe_div(implied_offset, total_gap),
        })
        rows.append(row)
    return pd.DataFrame(rows)


def summarize_strict_gapfill(df: pd.DataFrame, group_cols: Sequence[str], label: str) -> pd.DataFrame:
    if group_cols:
        grp = df.groupby(list(group_cols), dropna=False)
    else:
        grp = [((), df)]

    rows = []
    for key, g in grp:
        row: Dict[str, object] = {}
        if group_cols:
            if not isinstance(key, tuple):
                key = (key,)
            for c, v in zip(group_cols, key):
                row[c] = v
        else:
            row["Level"] = label

        total_gap = g["Gap_total_abs"].sum(min_count=1)
        gapfill_total = g["Gap_omission_abs"].sum(min_count=1)
        strict_under = g["strict_undercoverage_abs"].sum(min_count=1)
        strict_omit = g["strict_omission_abs"].sum(min_count=1)
        strict_under_pos = g["strict_undercoverage_positive_abs"].sum(min_count=1)
        strict_under_neg = g["strict_undercoverage_negative_abs"].sum(min_count=1)
        row.update({
            "Gap_total_abs_m2": total_gap,
            "Gapfill_total_abs_m2": gapfill_total,
            "Strict_undercoverage_abs_m2": strict_under,
            "Strict_undercoverage_positive_m2": strict_under_pos,
            "Strict_undercoverage_negative_m2": strict_under_neg,
            "Strict_omission_abs_m2": strict_omit,
            "Strict_undercoverage_share_of_gapfill": safe_div(strict_under, gapfill_total),
            "Strict_omission_share_of_gapfill": safe_div(strict_omit, gapfill_total),
            "Strict_undercoverage_share_of_total_gap": safe_div(strict_under, total_gap),
            "Strict_omission_share_of_total_gap": safe_div(strict_omit, total_gap),
            "Strict_gapfill_closure_error_m2": (strict_under + strict_omit) - gapfill_total,
        })
        rows.append(row)
    return pd.DataFrame(rows)


def top_bottom_municipalities(
    df: pd.DataFrame,
    metric: str,
    n: int = 10,
    min_denom_col: Optional[str] = None,
    min_denom_value: Optional[float] = None,
) -> pd.DataFrame:
    cols = ["SIG_CD_GRDP", "Province", "Sigungu", metric]
    if min_denom_col is not None and min_denom_col not in cols:
        cols.append(min_denom_col)
    keep = df[cols].copy()
    keep = keep[np.isfinite(pd.to_numeric(keep[metric], errors="coerce"))].copy()
    if min_denom_col is not None and min_denom_value is not None:
        keep = keep[pd.to_numeric(keep[min_denom_col], errors="coerce") >= min_denom_value].copy()
    top = keep.nlargest(n, metric).assign(RankType="Top")
    bottom = keep.nsmallest(n, metric).assign(RankType="Bottom")
    if min_denom_col is not None and min_denom_value is not None:
        top["screening_basis"] = f"{min_denom_col}>={min_denom_value:g}"
        bottom["screening_basis"] = f"{min_denom_col}>={min_denom_value:g}"
    return pd.concat([top, bottom], ignore_index=True)


def compute_apartment_and_gap_stats(df: pd.DataFrame) -> Tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame]:
    work = df.copy()
    if "Apartment_share_resadj_gf" not in work.columns or work["Apartment_share_resadj_gf"].notna().sum() == 0:
        # fallback to municipal export area columns (not fully residential-adjusted)
        mf_cols = [c for c in ["Area_gf_MF.PC.low", "Area_gf_MF.WL.high", "Area_gf_MF.WL.low"] if c in work.columns]
        sf_col = "Area_gf_SF.WL.low"
        if mf_cols and sf_col in work.columns:
            work["Apartment_share_resadj_gf"] = safe_div(work[mf_cols].sum(axis=1), work[mf_cols].sum(axis=1) + work[sf_col])
            work["Apartment_share_definition"] = "municipal_export_non_res_adjusted_fallback"
        else:
            work["Apartment_share_resadj_gf"] = np.nan
            work["Apartment_share_definition"] = "missing"
    else:
        work["Apartment_share_definition"] = "building_level_residential_adjusted"

    stats_rows = []
    for y in [
        "Existing_gap_ratio",
        "New_total_gap_ratio",
        "Gap_mixed_share_of_total_gap",
        "Gap_omission_share_of_total_gap",
    ]:
        rho, p = stats.spearmanr(work["Apartment_share_resadj_gf"], work[y], nan_policy="omit")
        stats_rows.append({"x": "Apartment_share_resadj_gf", "y": y, "spearman_rho": rho, "p_value": p})
    corr_df = pd.DataFrame(stats_rows)

    valid = work[["Apartment_share_resadj_gf", "Population_2021", "Existing_gap_ratio", "New_total_gap_ratio", "Gap_mixed_share_of_total_gap", "Gap_omission_share_of_total_gap"]].dropna()
    quint_ap = pd.DataFrame()
    quint_pop = pd.DataFrame()
    if len(valid) >= 10:
        valid = valid.copy()
        valid["Apartment_share_quintile"] = pd.qcut(valid["Apartment_share_resadj_gf"], 5, labels=["Q1", "Q2", "Q3", "Q4", "Q5"])
        valid["Population_quintile"] = pd.qcut(valid["Population_2021"], 5, labels=["Q1", "Q2", "Q3", "Q4", "Q5"])
        agg_cols = ["Existing_gap_ratio", "New_total_gap_ratio", "Gap_mixed_share_of_total_gap", "Gap_omission_share_of_total_gap"]
        quint_ap = valid.groupby("Apartment_share_quintile", observed=False)[agg_cols].median().reset_index()
        quint_pop = valid.groupby("Population_quintile", observed=False)[agg_cols].median().reset_index()
    return corr_df, quint_ap, quint_pop


def compute_archetype_gap_tables(df: pd.DataFrame) -> Tuple[pd.DataFrame, pd.DataFrame]:
    cols = [f"gap_resadj_area_{a}" for a in ARCHETYPES if f"gap_resadj_area_{a}" in df.columns]
    if not cols:
        return pd.DataFrame(), pd.DataFrame()
    national = pd.DataFrame([{
        "Archetype": c.replace("gap_resadj_area_", ""),
        "Gap_area_m2": df[c].sum(),
    } for c in cols]).sort_values("Gap_area_m2", ascending=False)

    metro_rows = []
    for metro, g in df.groupby("MetroClass"):
        for c in cols:
            metro_rows.append({
                "MetroClass": metro,
                "Archetype": c.replace("gap_resadj_area_", ""),
                "Gap_area_m2": g[c].sum(),
            })
    metro_df = pd.DataFrame(metro_rows)
    return national, metro_df


def compute_qc_scenarios(df: pd.DataFrame) -> pd.DataFrame:
    scenarios = []
    defs = [
        ("gf_pred", "Concrete_gf", "Steel_gf", "EC_Concrete_gf", "EC_Steel_gf", "A_final"),
        ("base_pred", "Concrete_base", "Steel_base", "EC_Concrete_base", "EC_Steel_base", "A_mixed"),
    ]
    pop = df["Population_2021"].sum()
    n_build = df["N_Building"].sum() if "N_Building" in df.columns else np.nan
    for label, ccol, scol, eccol, escol, acol in defs:
        if ccol not in df.columns or scol not in df.columns:
            continue
        stock = pd.to_numeric(df.get(ccol), errors="coerce") + pd.to_numeric(df.get(scol), errors="coerce")
        if stock.notna().sum() == 0:
            continue
        ec = pd.to_numeric(df.get(eccol), errors="coerce") + pd.to_numeric(df.get(escol), errors="coerce") if eccol in df.columns and escol in df.columns else pd.Series(np.nan, index=df.index)
        area = pd.to_numeric(df.get(acol), errors="coerce")
        conc = pd.to_numeric(df.get(ccol), errors="coerce")
        steel = pd.to_numeric(df.get(scol), errors="coerce")
        stock_sum = stock.sum(min_count=1)
        ec_sum = ec.sum(min_count=1)
        area_sum = area.sum(min_count=1)
        scenarios.append({
            "scenario": label,
            "stock_column_pair": f"{ccol}+{scol}",
            "ec_column_pair": f"{eccol}+{escol}",
            "area_basis": acol,
            "Buildings_million": n_build / 1e6 if pd.notna(n_build) else np.nan,
            "Residential_floor_area_million_m2": area_sum / 1e6,
            "Total_stock_Mt": stock_sum / 1e9,
            "Concrete_stock_Mt": conc.sum(min_count=1) / 1e9,
            "Steel_stock_Mt": steel.sum(min_count=1) / 1e9,
            "Total_EC_MtCO2": ec_sum / 1e9,
            "Stock_per_capita_t": safe_div(stock_sum, pop) / 1e3,
            "EC_per_capita_tCO2": safe_div(ec_sum, pop) / 1e3,
            "Stock_intensity_kg_m2": safe_div(stock_sum, area_sum),
            "EC_intensity_kgCO2_m2": safe_div(ec_sum, area_sum),
            "Steel_Concrete_ratio": safe_div(steel.sum(min_count=1), conc.sum(min_count=1)),
            "EC_per_ton_material_tCO2_tmat": safe_div(ec_sum, stock_sum),
        })
    qc = pd.DataFrame(scenarios)
    if not qc.empty:
        qc["flag_stock_intensity_implausible"] = (qc["Stock_intensity_kg_m2"] < 100) | (qc["Stock_intensity_kg_m2"] > 4000)
        qc["flag_ec_per_ton_implausible"] = (qc["EC_per_ton_material_tCO2_tmat"] < 0.01) | (qc["EC_per_ton_material_tCO2_tmat"] > 10)
        qc["flag_steel_concrete_implausible"] = (qc["Steel_Concrete_ratio"] < 0.005) | (qc["Steel_Concrete_ratio"] > 0.5)
    return qc


def compute_national_bhenet_uplift(qc_scenarios: pd.DataFrame) -> pd.DataFrame:
    if qc_scenarios.empty:
        return pd.DataFrame()

    qc = qc_scenarios.copy()
    qc["scenario"] = qc["scenario"].astype(str)
    qc = qc.set_index("scenario", drop=False)

    comparisons = [
        ("gf_pred", "base_pred", "Predicted q50 final vs baseline"),
    ]
    metric_defs = [
        ("Residential_floor_area_million_m2", "Residential floor area", "million m²"),
        ("Total_stock_Mt", "Total material stock", "Mt"),
        ("Stock_per_capita_t", "Stock per capita", "t/cap"),
        ("Total_EC_MtCO2", "Total embodied carbon", "MtCO2"),
        ("EC_per_capita_tCO2", "EC per capita", "tCO2/cap"),
        ("Stock_intensity_kg_m2", "Stock intensity", "kg/m²"),
        ("EC_intensity_kgCO2_m2", "EC intensity", "kgCO2/m²"),
    ]

    rows: List[Dict[str, object]] = []
    for final_s, base_s, label in comparisons:
        if final_s not in qc.index or base_s not in qc.index:
            continue
        for metric_col, metric_label, unit in metric_defs:
            base_val = pd.to_numeric(qc.at[base_s, metric_col], errors="coerce") if metric_col in qc.columns else np.nan
            final_val = pd.to_numeric(qc.at[final_s, metric_col], errors="coerce") if metric_col in qc.columns else np.nan
            abs_change = final_val - base_val if pd.notna(final_val) and pd.notna(base_val) else np.nan
            rel_change = safe_div(abs_change, base_val) if pd.notna(abs_change) else np.nan
            rows.append({
                "comparison": label,
                "base_scenario": base_s,
                "final_scenario": final_s,
                "metric_column": metric_col,
                "metric": metric_label,
                "unit": unit,
                "base_value": base_val,
                "final_value": final_val,
                "absolute_change": abs_change,
                "relative_change": rel_change,
                "relative_change_pct": rel_change * 100 if pd.notna(rel_change) else np.nan,
            })
    return pd.DataFrame(rows)


def build_manuscript_qc_table(domestic_inventory: pd.DataFrame, qc_scenarios: pd.DataFrame) -> pd.DataFrame:
    metric_map = {
        "Buildings covered": "Buildings_million",
        "Residential floor area": "Residential_floor_area_million_m2",
        "Total material stock": "Total_stock_Mt",
        "Concrete stock": "Concrete_stock_Mt",
        "Steel stock": "Steel_stock_Mt",
        "Total embodied carbon": "Total_EC_MtCO2",
        "Stock per capita": "Stock_per_capita_t",
        "Material intensity": "Stock_intensity_kg_m2",
        "Embodied carbon per capita": "EC_per_capita_tCO2",
    }
    inv = domestic_inventory.copy()
    inv.columns = [str(c).strip() for c in inv.columns]
    inv = inv[inv["Section"].astype(str).str.strip().eq("National")].copy()
    inv["Value"] = pd.to_numeric(inv["Value"], errors="coerce")
    rows = []
    for _, r in inv.iterrows():
        metric = str(r["Metric"]).strip()
        mapped = metric_map.get(metric)
        if mapped is None:
            continue
        row = {
            "metric": metric,
            "manuscript_v3": r["Value"],
            "unit": r.get("Unit", ""),
        }
        best_scenario = None
        best_rel = None
        for _, s in qc_scenarios.iterrows():
            val = s.get(mapped, np.nan)
            row[f"{s['scenario']}"] = val
            rel = np.nan
            if pd.notna(r["Value"]) and r["Value"] != 0 and pd.notna(val):
                rel = abs(val - r["Value"]) / abs(r["Value"])
            row[f"{s['scenario']}_rel_diff"] = rel
            if pd.notna(rel) and (best_rel is None or rel < best_rel):
                best_rel = rel
                best_scenario = s["scenario"]
        row["closest_current_scenario"] = best_scenario
        row["closest_rel_diff"] = best_rel
        row["match_yes_no"] = bool(best_rel is not None and best_rel < 0.05)
        row["comment_on_mismatch"] = (
            "No current scenario reproduces manuscript within 5%" if not row["match_yes_no"] else "Approximate match"
        )
        rows.append(row)
    return pd.DataFrame(rows)


def plot_waterfalls(df: pd.DataFrame, outdir: str, compiled_pdf: Optional[PdfPages]) -> None:
    national = summarize_level(df, [], "National").iloc[0]
    metro = summarize_level(df[df["MetroClass"] == "Metropolitan"], [], "Metropolitan").iloc[0]
    nonmetro = summarize_level(df[df["MetroClass"] == "Non-metropolitan"], [], "Non-metropolitan").iloc[0]

    fig, axes = plt.subplots(1, 2, figsize=(12, 4.5), constrained_layout=True)
    for ax, row, title in [
        (axes[0], national, "(a) National gap decomposition"),
        (axes[1], metro, "(b) Metro vs non-metro official → mixed → final"),
    ]:
        if ax is axes[0]:
            vals = [row["A_official_m2"], row["A_mixed_m2"], row["A_final_m2"]]
            labels = ["Official\n(MART_Gov)", "Mixed-use\ncorrected", "Final\n(gap-filled)"]
            ax.bar(range(3), np.array(vals) / 1e9, color=["0.65", "C1", "C0"])
            ax.set_xticks(range(3), labels)
            ax.set_ylabel("Residential floor area (billion m²)")
            ax.set_title(title)
            for i, v in enumerate(vals):
                ax.text(i, v / 1e9, f"{v/1e9:.1f}", ha="center", va="bottom", fontsize=9)
        else:
            x = np.arange(2)
            width = 0.24
            vals_off = np.array([metro["A_official_m2"], nonmetro["A_official_m2"]]) / 1e9
            vals_mix = np.array([metro["A_mixed_m2"], nonmetro["A_mixed_m2"]]) / 1e9
            vals_fin = np.array([metro["A_final_m2"], nonmetro["A_final_m2"]]) / 1e9
            ax.bar(x - width, vals_off, width, label="Official", color="0.65")
            ax.bar(x, vals_mix, width, label="Mixed-use corrected", color="C1")
            ax.bar(x + width, vals_fin, width, label="Final", color="C0")
            ax.set_xticks(x, ["Metropolitan", "Non-metropolitan"])
            ax.set_ylabel("Residential floor area (billion m²)")
            ax.set_title(title)
            ax.legend(fontsize=8, frameon=True)
    save_figure(fig, outdir, "Figure1_waterfalls", compiled_pdf)
    plt.close(fig)


def plot_gap_distribution(df: pd.DataFrame, province_summary: pd.DataFrame, outdir: str, compiled_pdf: Optional[PdfPages]) -> None:
    fig, axes = plt.subplots(1, 2, figsize=(12.5, 4.5), constrained_layout=True)
    prov = province_summary.sort_values("New_total_gap_ratio_median")
    axes[0].barh(prov["Province_roman"], prov["New_total_gap_ratio_weighted"], color="C0", label="Official → Final")
    axes[0].barh(prov["Province_roman"], prov["Existing_gap_ratio_weighted"], color="C1", alpha=0.6, label="Mixed → Final")
    axes[0].axvline(1.0, color="0.4", linestyle="--", linewidth=1)
    axes[0].set_xlabel("Weighted gap ratio")
    axes[0].set_title("(a) Province weighted gap ratios")
    axes[0].legend(fontsize=8, frameon=True)

    box_df = df[["MetroClass", "New_total_gap_ratio", "Existing_gap_ratio"]].melt(id_vars="MetroClass", var_name="ratio_type", value_name="value")
    box_df = box_df[np.isfinite(box_df["value"])]
    positions = [1, 2, 4, 5]
    data = [
        box_df[(box_df["MetroClass"] == "Metropolitan") & (box_df["ratio_type"] == "New_total_gap_ratio")]["value"],
        box_df[(box_df["MetroClass"] == "Non-metropolitan") & (box_df["ratio_type"] == "New_total_gap_ratio")]["value"],
        box_df[(box_df["MetroClass"] == "Metropolitan") & (box_df["ratio_type"] == "Existing_gap_ratio")]["value"],
        box_df[(box_df["MetroClass"] == "Non-metropolitan") & (box_df["ratio_type"] == "Existing_gap_ratio")]["value"],
    ]
    axes[1].boxplot(data, positions=positions, widths=0.6, patch_artist=True, boxprops=dict(facecolor="white"))
    axes[1].axhline(1.0, color="0.4", linestyle="--", linewidth=1)
    axes[1].set_xticks(positions, ["Metro\nnew", "Non-metro\nnew", "Metro\nexisting", "Non-metro\nexisting"])
    axes[1].set_ylabel("Municipal gap ratio")
    axes[1].set_title("(b) Municipal ratio distribution")
    save_figure(fig, outdir, "Figure2_gap_distribution", compiled_pdf)
    plt.close(fig)


def plot_apartment_relationships(df: pd.DataFrame, corr_df: pd.DataFrame, outdir: str, compiled_pdf: Optional[PdfPages]) -> None:
    fig, axes = plt.subplots(2, 2, figsize=(11.5, 8.0), constrained_layout=True)
    metrics = [
        ("Existing_gap_ratio", "Existing gap ratio (final / mixed)"),
        ("New_total_gap_ratio", "Official gap ratio (final / official)"),
        ("Gap_mixed_share_of_total_gap", "Mixed-use share of total gap"),
        ("Gap_omission_share_of_total_gap", "Omission share of total gap"),
    ]
    x = df["Apartment_share_resadj_gf"] * 100.0
    m = df["MetroClass"].eq("Metropolitan")
    for ax, (col, ylab) in zip(axes.ravel(), metrics):
        y = pd.to_numeric(df[col], errors="coerce")
        valid = np.isfinite(x) & np.isfinite(y)
        ax.scatter(x[valid & m], y[valid & m], s=18, alpha=0.8, label="Metropolitan")
        ax.scatter(x[valid & (~m)], y[valid & (~m)], s=18, alpha=0.8, marker="^", label="Non-metropolitan")
        row = corr_df[corr_df["y"] == col]
        txt = "n/a"
        if not row.empty:
            txt = f"ρ = {row.iloc[0]['spearman_rho']:.3f}\np = {row.iloc[0]['p_value']:.3g}"
        ax.text(0.98, 0.94, txt, transform=ax.transAxes, ha="right", va="top", fontsize=9,
                bbox=dict(boxstyle="round,pad=0.25", facecolor="white", edgecolor="0.6"))
        ax.set_xlabel("Apartment share (%)")
        ax.set_ylabel(ylab)
    axes[0, 0].legend(loc="lower right", fontsize=8, frameon=True)
    save_figure(fig, outdir, "Figure3_apartment_gap_relationships", compiled_pdf)
    plt.close(fig)


def plot_qc_and_context(qc_scenarios: pd.DataFrame, manuscript_qc: pd.DataFrame, intl_df: pd.DataFrame, outdir: str, compiled_pdf: Optional[PdfPages]) -> None:
    fig, axes = plt.subplots(1, 2, figsize=(13, 4.8), constrained_layout=True)
    if not manuscript_qc.empty:
        metrics = manuscript_qc["metric"].tolist()
        x = np.arange(len(metrics))
        scenarios = [s for s in ["manuscript_v3", "gf_pred", "base_pred"] if s in manuscript_qc.columns]
        width = 0.22 if len(scenarios) <= 3 else 0.16
        offsets = np.arange(len(scenarios)) - (len(scenarios) - 1) / 2
        for i, scen in enumerate(scenarios):
            vals = manuscript_qc[scen].to_numpy(dtype=float)
            axes[0].bar(x + offsets[i] * width, vals, width=width, label=scen)
        axes[0].set_xticks(x, metrics, rotation=35, ha="right")
        axes[0].set_title("(a) Manuscript v3 vs current output scenarios")
        axes[0].legend(fontsize=8, frameon=True)
    else:
        axes[0].text(0.5, 0.5, "No manuscript QC table available", ha="center", va="center")
        axes[0].set_axis_off()

    if not intl_df.empty:
        x_pos = np.arange(len(intl_df))
        axes[1].barh(intl_df["Geography / study"], pd.to_numeric(intl_df["Value"], errors="coerce"), color="C0")
        axes[1].set_title("(b) International/context benchmarks")
        axes[1].set_xlabel("Reported value (study-specific units)")
    else:
        axes[1].text(0.5, 0.5, "No international benchmark table available", ha="center", va="center")
        axes[1].set_axis_off()
    save_figure(fig, outdir, "Figure4_qc_and_context", compiled_pdf)
    plt.close(fig)


def plot_national_bhenet_uplift(national_uplift: pd.DataFrame, outdir: str, compiled_pdf: Optional[PdfPages]) -> None:
    if national_uplift.empty:
        return

    pred = national_uplift[national_uplift["base_scenario"].eq("base_pred") & national_uplift["final_scenario"].eq("gf_pred")].copy()
    if pred.empty:
        return

    metric_order = [
        "Residential floor area",
        "Total material stock",
        "Stock per capita",
        "Total embodied carbon",
        "EC per capita",
    ]
    pred["metric"] = pd.Categorical(pred["metric"], categories=metric_order, ordered=True)
    pred = pred.sort_values("metric").dropna(subset=["relative_change_pct"])
    if pred.empty:
        return

    fig, axes = plt.subplots(1, 2, figsize=(12.5, 4.8), constrained_layout=True)

    y_pos = np.arange(len(pred))
    axes[0].barh(y_pos, pred["relative_change_pct"], color="C0")
    axes[0].set_yticks(y_pos, pred["metric"])
    axes[0].axvline(0.0, color="0.4", linestyle="--", linewidth=1)
    axes[0].set_xlabel("Uplift vs baseline (%)")
    axes[0].set_title("(a) National BHENET uplift over baseline")
    for y, v in zip(y_pos, pred["relative_change_pct"]):
        axes[0].text(v, y, f" {v:.1f}%", va="center", ha="left" if v >= 0 else "right", fontsize=9)

    percap = pred[pred["metric"].isin(["Stock per capita", "EC per capita"])].copy()
    if percap.empty:
        axes[1].text(0.5, 0.5, "No per-capita uplift rows available", ha="center", va="center")
        axes[1].set_axis_off()
    else:
        x = np.arange(len(percap))
        width = 0.34
        axes[1].bar(x - width / 2, percap["base_value"], width, label="Baseline", color="0.7")
        axes[1].bar(x + width / 2, percap["final_value"], width, label="BHENET final", color="C0")
        axes[1].set_xticks(x, percap["metric"])
        axes[1].set_ylabel("Scenario value")
        axes[1].set_title("(b) Per-capita baseline vs BHENET final")
        axes[1].legend(fontsize=8, frameon=True)
        for i, (_, row) in enumerate(percap.iterrows()):
            ymax = np.nanmax([row["base_value"], row["final_value"]])
            axes[1].text(i, ymax, f"{row['relative_change_pct']:.1f}%", ha="center", va="bottom", fontsize=9)

    save_figure(fig, outdir, "Figure7_national_bhenet_uplift", compiled_pdf)
    plt.close(fig)


def plot_national_gap_storyboard(
    national: pd.Series,
    strict_gapfill_national: pd.Series,
    mixeduse_recon_national: pd.Series,
    national_uplift: pd.DataFrame,
    outdir: str,
    compiled_pdf: Optional[PdfPages],
) -> None:
    if national is None or strict_gapfill_national is None or mixeduse_recon_national is None:
        return

    fig = plt.figure(figsize=(13.2, 8.0), constrained_layout=True)
    gs = fig.add_gridspec(2, 3, height_ratios=[1.2, 1.0])
    ax_top = fig.add_subplot(gs[0, :])
    ax_gap = fig.add_subplot(gs[1, 0])
    ax_strict = fig.add_subplot(gs[1, 1])
    ax_uplift = fig.add_subplot(gs[1, 2])

    off = float(national["A_official_m2"]) / 1e9
    mix = float(national["A_mixed_m2"]) / 1e9
    fin = float(national["A_final_m2"]) / 1e9
    mixed_add = mix - off
    gapfill_add = fin - mix
    total_pct = (fin - off) / off * 100 if off else np.nan

    ax_top.bar([0], [off], color="0.7", width=0.7)
    ax_top.bar([1], [mixed_add], bottom=[off], color="#d98c3a", width=0.7)
    ax_top.bar([2], [gapfill_add], bottom=[mix], color="#2b83ba", width=0.7)
    ax_top.bar([3], [fin], color="#3a4a5a", width=0.7)
    ax_top.plot([0, 1], [off, off], color="0.55", linestyle="--", linewidth=1)
    ax_top.plot([1, 2], [mix, mix], color="0.55", linestyle="--", linewidth=1)
    ax_top.set_xticks(
        [0, 1, 2, 3],
        ["Official\nbaseline", "+ Mixed-use\nnet", "+ Gap-filling", "BHENET\nfinal"],
    )
    ax_top.set_ylabel("Residential floor area (billion m²)")
    ax_top.set_title("(a) National residential floor area uplift")
    for x, y, txt in [
        (0, off, f"{off:.2f}"),
        (1, mix, f"+{mixed_add*1e3:.1f} M m²"),
        (2, fin, f"+{gapfill_add*1e3:.1f} M m²"),
        (3, fin, f"{fin:.2f}"),
    ]:
        ax_top.text(x, y, txt, ha="center", va="bottom", fontsize=10)
    ax_top.text(
        0.98,
        0.92,
        f"Official -> final: +{total_pct:.1f}%",
        transform=ax_top.transAxes,
        ha="right",
        va="top",
        fontsize=11,
        bbox=dict(boxstyle="round,pad=0.3", facecolor="white", edgecolor="0.6"),
    )

    total_gap_share = [
        float(mixeduse_recon_national["Net_mixed_use_gap_share_of_total_gap"]) * 100,
        float(national["Gap_omission_share_of_total_gap"]) * 100,
    ]
    total_gap_labels = ["Mixed-use\nnet", "Gap-filling\n(total)"]
    total_gap_colors = ["#d98c3a", "#2b83ba"]
    left = 0.0
    for val, lbl, col in zip(total_gap_share, total_gap_labels, total_gap_colors):
        ax_gap.barh([0], [val], left=[left], color=col, height=0.55)
        ax_gap.text(left + val / 2, 0, f"{lbl}\n{val:.1f}%", ha="center", va="center", color="white", fontsize=10, fontweight="bold")
        left += val
    ax_gap.set_xlim(0, 100)
    ax_gap.set_yticks([])
    ax_gap.set_xlabel("Share of total gap (%)")
    ax_gap.set_title("(b) What explains the total gap?")

    strict_share = [
        float(strict_gapfill_national["Strict_undercoverage_share_of_gapfill"]) * 100,
        float(strict_gapfill_national["Strict_omission_share_of_gapfill"]) * 100,
    ]
    strict_labels = ["Under-\ncoverage", "Omission"]
    strict_colors = ["#3b9c7c", "#c44e52"]
    left = 0.0
    for val, lbl, col in zip(strict_share, strict_labels, strict_colors):
        ax_strict.barh([0], [val], left=[left], color=col, height=0.55)
        ax_strict.text(left + val / 2, 0, f"{lbl}\n{val:.1f}%", ha="center", va="center", color="white", fontsize=10, fontweight="bold")
        left += val
    missing_sig_share = float(strict_gapfill_national["Strict_omission_missing_sig_share_of_gapfill"]) * 100
    ax_strict.text(
        0.5,
        -0.32,
        f"Most omission area lacks municipal code: {missing_sig_share:.1f}% of gap-filling",
        transform=ax_strict.transAxes,
        ha="center",
        va="top",
        fontsize=9,
    )
    ax_strict.set_xlim(0, 100)
    ax_strict.set_yticks([])
    ax_strict.set_xlabel("Share of gap-filling component (%)")
    ax_strict.set_title("(c) Inside the gap-filling component")

    uplift = national_uplift[
        national_uplift["base_scenario"].eq("base_pred") & national_uplift["final_scenario"].eq("gf_pred")
    ].copy()
    if uplift.empty:
        ax_uplift.text(0.5, 0.5, "No q50 uplift table available", ha="center", va="center")
        ax_uplift.set_axis_off()
    else:
        uplift_order = [
            "Total material stock",
            "Stock per capita",
            "Total embodied carbon",
            "EC per capita",
        ]
        uplift_labels = {
            "Total material stock": "Total material\nstock",
            "Stock per capita": "Stock per\ncapita",
            "Total embodied carbon": "Total embodied\ncarbon",
            "EC per capita": "EC per\ncapita",
        }
        uplift = uplift[uplift["metric"].isin(uplift_order)].copy()
        uplift["metric"] = pd.Categorical(uplift["metric"], categories=uplift_order, ordered=True)
        uplift = uplift.sort_values("metric").dropna(subset=["relative_change_pct"])
        y_pos = np.arange(len(uplift))
        ax_uplift.barh(y_pos, uplift["relative_change_pct"].to_numpy(dtype=float), color="#4daf4a")
        ax_uplift.set_yticks(y_pos, [uplift_labels.get(m, str(m)) for m in uplift["metric"].astype(str)])
        ax_uplift.axvline(0.0, color="0.4", linestyle="--", linewidth=1)
        ax_uplift.set_xlabel("Uplift vs baseline (%)")
        ax_uplift.set_title("(d) What this changes in stock / EC")
        for y, v in zip(y_pos, uplift["relative_change_pct"].to_numpy(dtype=float)):
            ax_uplift.text(v, y, f" {v:.1f}%", va="center", ha="left" if v >= 0 else "right", fontsize=9)

    fig.suptitle("National BHENET Gap Storyboard (q50 output)", fontsize=15, fontweight="bold")
    save_figure(fig, outdir, "Figure8_national_gap_storyboard", compiled_pdf)
    plt.close(fig)


def plot_gapfill_building_characteristics(
    gapfill_summary: pd.DataFrame,
    gapfill_profile: pd.DataFrame,
    outdir: str,
    compiled_pdf: Optional[PdfPages],
) -> None:
    if gapfill_summary.empty or gapfill_profile.empty:
        return

    scenario_order = ["Gapfill_total", "Omission", "Undercoverage_positive"]
    floor_order_plot = ["1-2F", "3-4F", "5-9F", "10F+"]
    year_order_plot = ["<=1989", "1990s", "2000s", "2010s", "2020+"]

    fig, axes = plt.subplots(2, 2, figsize=(13.2, 8.6), constrained_layout=True)
    width = 0.24
    offsets = np.arange(len(scenario_order)) - (len(scenario_order) - 1) / 2

    def profile_values(dimension: str, share_col: str, bins: Sequence[str], scenario: str) -> np.ndarray:
        rows = gapfill_profile[
            gapfill_profile["dimension"].eq(dimension) &
            gapfill_profile["scenario"].eq(scenario)
        ]
        lookup = rows.set_index("bin_value")[share_col].to_dict()
        return np.array([float(lookup.get(b, 0.0)) * 100 for b in bins], dtype=float)

    x_floor = np.arange(len(floor_order_plot))
    for i, scenario in enumerate(scenario_order):
        axes[0, 0].bar(
            x_floor + offsets[i] * width,
            profile_values("floor_bin", "count_share", floor_order_plot, scenario),
            width=width,
            color=GAPFILL_SCENARIO_COLORS[scenario],
            label=GAPFILL_SCENARIO_LABELS[scenario],
        )
        axes[0, 1].bar(
            x_floor + offsets[i] * width,
            profile_values("floor_bin", "area_share", floor_order_plot, scenario),
            width=width,
            color=GAPFILL_SCENARIO_COLORS[scenario],
            label=GAPFILL_SCENARIO_LABELS[scenario],
        )
    axes[0, 0].set_xticks(x_floor, floor_order_plot)
    axes[0, 0].set_ylabel("Building share by count (%)")
    axes[0, 0].set_title("(a) Gap-filled buildings are mostly low-rise by count")
    axes[0, 0].legend(fontsize=8, frameon=True)

    axes[0, 1].set_xticks(x_floor, floor_order_plot)
    axes[0, 1].set_ylabel("Added residential area share (%)")
    axes[0, 1].set_title("(b) Added area is not exclusively low-rise")

    x_year = np.arange(len(year_order_plot))
    for i, scenario in enumerate(scenario_order):
        axes[1, 0].bar(
            x_year + offsets[i] * width,
            profile_values("year_bin", "area_share", year_order_plot, scenario),
            width=width,
            color=GAPFILL_SCENARIO_COLORS[scenario],
        )
    axes[1, 0].set_xticks(x_year, year_order_plot)
    axes[1, 0].set_ylabel("Added residential area share (%)")
    axes[1, 0].set_title("(c) Construction-year proxy: omission is older than under-coverage")
    axes[1, 0].text(
        0.02,
        -0.28,
        "Construction.Year is a BHENET_3 proxy (approval/start/permit-derived, then imputed and clipped).",
        transform=axes[1, 0].transAxes,
        ha="left",
        va="top",
        fontsize=8.5,
        color="0.35",
    )

    arch = gapfill_profile[
        gapfill_profile["scenario"].eq("Gapfill_total") &
        gapfill_profile["dimension"].eq("archetype")
    ].copy()
    if arch.empty:
        axes[1, 1].text(0.5, 0.5, "No archetype profile available", ha="center", va="center")
        axes[1, 1].set_axis_off()
    else:
        preferred_order = ["SF-WL-low", "MF-WL-high", "MF-WL-low", "NonResidential", "MF-PC-low"]
        arch = arch.set_index("bin_value")
        chosen = [a for a in preferred_order if a in arch.index]
        if not chosen:
            chosen = arch.sort_values("add_area_m2", ascending=False).head(5).index.tolist()
        y_pos = np.arange(len(chosen))
        axes[1, 1].barh(
            y_pos - 0.18,
            arch.loc[chosen, "count_share"].to_numpy(dtype=float) * 100,
            height=0.34,
            color="#b3b3b3",
            label="Count share",
        )
        axes[1, 1].barh(
            y_pos + 0.18,
            arch.loc[chosen, "area_share"].to_numpy(dtype=float) * 100,
            height=0.34,
            color="#d07a28",
            label="Added area share",
        )
        axes[1, 1].set_yticks(y_pos, chosen)
        axes[1, 1].set_xlabel("Share within gap-filled buildings (%)")
        axes[1, 1].set_title("(d) By archetype, counts are SF-WL-low; area also includes MF-WL-high")
        axes[1, 1].invert_yaxis()
        axes[1, 1].legend(fontsize=8, frameon=True)

    fig.suptitle("Gap-Filled Building Characteristics (q50 / building-level diagnostics)", fontsize=15, fontweight="bold")
    save_figure(fig, outdir, "Figure9_gapfill_building_characteristics", compiled_pdf)
    plt.close(fig)


def plot_gapfill_mi_coverage_diagnostic(
    mi_cov_summary: pd.DataFrame,
    mi_cov_profile: pd.DataFrame,
    outdir: str,
    compiled_pdf: Optional[PdfPages],
) -> None:
    if mi_cov_summary.empty or mi_cov_profile.empty:
        return

    scenario_order = ["Gapfill_total", "Omission", "Undercoverage_positive"]
    fig, axes = plt.subplots(2, 2, figsize=(13.2, 8.6), constrained_layout=True)

    summary = mi_cov_summary.set_index("scenario")
    x = np.arange(len(scenario_order))
    axes[0, 0].bar(
        x - 0.18,
        [float(summary.loc[s, "zero_stock_area_share"]) * 100 for s in scenario_order],
        width=0.34,
        color="#c44e52",
        label="Zero stock area share",
    )
    axes[0, 0].bar(
        x + 0.18,
        [float(summary.loc[s, "missing_building_pk_area_share"]) * 100 for s in scenario_order],
        width=0.34,
        color="#7f8c8d",
        label="Missing Building_PK area share",
    )
    axes[0, 0].set_xticks(x, [GAPFILL_SCENARIO_LABELS[s] for s in scenario_order])
    axes[0, 0].set_ylabel("Share of added area (%)")
    axes[0, 0].set_title("(a) Low intensity is dominated by zero-stock omission area")
    axes[0, 0].legend(fontsize=8, frameon=True)

    axes[0, 1].bar(
        x - 0.18,
        [float(summary.loc[s, "stock_uplift_intensity_kg_m2"]) for s in scenario_order],
        width=0.34,
        color="#2b83ba",
        label="Observed uplift intensity",
    )
    axes[0, 1].bar(
        x + 0.18,
        [float(summary.loc[s, "nonzero_stock_uplift_intensity_kg_m2"]) for s in scenario_order],
        width=0.34,
        color="#f0ad4e",
        label="If zero-stock rows excluded",
    )
    axes[0, 1].set_xticks(x, [GAPFILL_SCENARIO_LABELS[s] for s in scenario_order])
    axes[0, 1].set_ylabel("Stock uplift intensity (kg/m²)")
    axes[0, 1].set_title("(b) Omission intensity collapses because most rows have zero stock")
    axes[0, 1].legend(fontsize=8, frameon=True)

    omission_floor = mi_cov_profile[
        mi_cov_profile["scenario"].eq("Omission") &
        mi_cov_profile["dimension"].eq("floor_bin") &
        mi_cov_profile["bin_value"].isin(["1-2F", "3-4F", "5-9F", "10F+"])
    ].copy()
    omission_floor["bin_value"] = pd.Categorical(
        omission_floor["bin_value"],
        categories=["1-2F", "3-4F", "5-9F", "10F+"],
        ordered=True,
    )
    omission_floor = omission_floor.sort_values("bin_value")
    floor_x = np.arange(len(omission_floor))
    axes[1, 0].bar(floor_x - 0.18, omission_floor["area_share"].to_numpy(dtype=float) * 100, width=0.34, color="#2b83ba", label="Added area share")
    axes[1, 0].bar(floor_x + 0.18, omission_floor["zero_stock_area_share_of_total"].to_numpy(dtype=float) * 100, width=0.34, color="#c44e52", label="Zero-stock area share")
    axes[1, 0].set_xticks(floor_x, omission_floor["bin_value"].astype(str).tolist())
    axes[1, 0].set_ylabel("Share of omission area (%)")
    axes[1, 0].set_title("(c) Omission high-rise area is mostly zero-stock")
    axes[1, 0].legend(fontsize=8, frameon=True)

    omission_arch = mi_cov_profile[
        mi_cov_profile["scenario"].eq("Omission") &
        mi_cov_profile["dimension"].eq("archetype")
    ].copy()
    if omission_arch.empty:
        axes[1, 1].text(0.5, 0.5, "No omission archetype coverage profile", ha="center", va="center")
        axes[1, 1].set_axis_off()
    else:
        preferred = ["MF-WL-high", "SF-WL-low", "MF-WL-low", "NonResidential"]
        omission_arch = omission_arch.set_index("bin_value")
        chosen = [a for a in preferred if a in omission_arch.index]
        y = np.arange(len(chosen))
        axes[1, 1].barh(y - 0.18, omission_arch.loc[chosen, "area_share"].to_numpy(dtype=float) * 100, height=0.34, color="#2b83ba", label="Added area share")
        axes[1, 1].barh(y + 0.18, omission_arch.loc[chosen, "zero_stock_area_share_of_total"].to_numpy(dtype=float) * 100, height=0.34, color="#c44e52", label="Zero-stock area share")
        axes[1, 1].set_yticks(y, chosen)
        axes[1, 1].invert_yaxis()
        axes[1, 1].set_xlabel("Share of omission area (%)")
        axes[1, 1].set_title("(d) The dominant omission archetypes are mostly zero-stock")
        axes[1, 1].legend(fontsize=8, frameon=True)

    fig.suptitle("Gap-Fill MI Coverage Diagnostic (q50 / why added area looks low-intensity)", fontsize=15, fontweight="bold")
    save_figure(fig, outdir, "Figure10_gapfill_mi_coverage_diagnostic", compiled_pdf)
    plt.close(fig)


def plot_archetype_gap(national_arch: pd.DataFrame, metro_arch: pd.DataFrame, outdir: str, compiled_pdf: Optional[PdfPages]) -> None:
    if national_arch.empty:
        return
    fig, axes = plt.subplots(1, 2, figsize=(12, 4.5), constrained_layout=True)
    axes[0].bar(national_arch["Archetype"], national_arch["Gap_area_m2"] / 1e6)
    axes[0].set_ylabel("Gap contribution (million m²)")
    axes[0].set_title("(a) National archetype contribution to final gap")
    axes[0].tick_params(axis="x", rotation=25)

    if not metro_arch.empty:
        pivot = metro_arch.pivot(index="MetroClass", columns="Archetype", values="Gap_area_m2").fillna(0) / 1e6
        left = np.zeros(len(pivot))
        for col in pivot.columns:
            axes[1].barh(pivot.index, pivot[col], left=left, label=col)
            left += pivot[col].to_numpy()
        axes[1].set_xlabel("Gap contribution (million m²)")
        axes[1].set_title("(b) Metro vs non-metro archetype contribution")
        axes[1].legend(fontsize=8, frameon=True)
    save_figure(fig, outdir, "Figure5_archetype_gap_contribution", compiled_pdf)
    plt.close(fig)


def plot_gap_maps(df: pd.DataFrame, grdp_gpkg: str, outdir: str, compiled_pdf: Optional[PdfPages]) -> Optional[str]:
    if not HAS_GPD:
        return None
    try:
        gdf = gpd.read_file(grdp_gpkg)
    except Exception:
        return None
    gdf["SIG_CD_GRDP"] = pd.to_numeric(gdf["SIG_CD_GRDP"], errors="coerce")
    plot_df = gdf.merge(df[["SIG_CD_GRDP", "New_total_gap_ratio", "Gap_omission_share_of_total_gap"]], how="left", on="SIG_CD_GRDP")
    fig, axes = plt.subplots(1, 2, figsize=(12.5, 5.5), constrained_layout=True)
    plot_df.plot(column="New_total_gap_ratio", cmap="YlOrRd", legend=True, ax=axes[0], linewidth=0.1, edgecolor="0.6", missing_kwds={"color": "white"})
    axes[0].set_title("(a) Official → final gap ratio")
    axes[0].set_axis_off()
    plot_df.plot(column="Gap_omission_share_of_total_gap", cmap="Blues", legend=True, ax=axes[1], linewidth=0.1, edgecolor="0.6", missing_kwds={"color": "white"})
    axes[1].set_title("(b) Omission share of total gap")
    axes[1].set_axis_off()
    save_figure(fig, outdir, "Figure6_gap_maps", compiled_pdf)
    plt.close(fig)
    return "Figure6_gap_maps"


def save_figure(fig: plt.Figure, outdir: str, stem: str, compiled_pdf: Optional[PdfPages]) -> None:
    pdf_path = os.path.join(outdir, f"{stem}.pdf")
    png_path = os.path.join(outdir, f"{stem}.png")
    fig.savefig(pdf_path, dpi=300, bbox_inches="tight")
    fig.savefig(png_path, dpi=300, bbox_inches="tight")
    if compiled_pdf is not None:
        compiled_pdf.savefig(fig, dpi=300)


def write_results_draft(
    outdir: str,
    national: pd.Series,
    strict_gapfill_national: pd.Series,
    gapfill_building_summary: pd.DataFrame,
    gapfill_mi_coverage_summary: pd.DataFrame,
    metro_summary: pd.DataFrame,
    province_summary: pd.DataFrame,
    corr_df: pd.DataFrame,
    manuscript_qc: pd.DataFrame,
    national_uplift: pd.DataFrame,
    blocked_items: List[str],
) -> str:
    metro_row = metro_summary[metro_summary["MetroClass"] == "Metropolitan"].iloc[0] if not metro_summary.empty else None
    nonmetro_row = metro_summary[metro_summary["MetroClass"] == "Non-metropolitan"].iloc[0] if not metro_summary.empty else None
    rho_new = corr_df.loc[corr_df["y"] == "New_total_gap_ratio", "spearman_rho"]
    rho_om = corr_df.loc[corr_df["y"] == "Gap_omission_share_of_total_gap", "spearman_rho"]
    mismatch_count = int((~manuscript_qc["match_yes_no"]).sum()) if not manuscript_qc.empty else 0
    top_prov = province_summary.sort_values("New_total_gap_ratio_weighted", ascending=False).head(5)
    uplift_pred = pd.DataFrame()
    if not national_uplift.empty:
        uplift_pred = national_uplift[
            national_uplift["base_scenario"].eq("base_pred") &
            national_uplift["final_scenario"].eq("gf_pred")
        ].copy()
    gapfill_row = gapfill_building_summary[gapfill_building_summary["scenario"].eq("Gapfill_total")]
    omission_row = gapfill_building_summary[gapfill_building_summary["scenario"].eq("Omission")]
    under_row = gapfill_building_summary[gapfill_building_summary["scenario"].eq("Undercoverage_positive")]
    mi_gapfill_row = gapfill_mi_coverage_summary[gapfill_mi_coverage_summary["scenario"].eq("Gapfill_total")]
    mi_omission_row = gapfill_mi_coverage_summary[gapfill_mi_coverage_summary["scenario"].eq("Omission")]
    mi_under_row = gapfill_mi_coverage_summary[gapfill_mi_coverage_summary["scenario"].eq("Undercoverage_positive")]

    md = []
    md.append("# Results Draft: Domestic Gap Decomposition and Context\n")
    md.append("## 1. Domestic gap decomposition\n")
    md.append(
        f"Using the official title-based residential baseline (MART_NetArea_Gov), the national above-ground residential floor area increased from {national['A_official_m2']/1e9:.1f} to {national['A_final_m2']/1e9:.1f} billion m² after mixed-use parsing and gap filling, corresponding to a weighted official-to-final gap ratio of {national['New_total_gap_ratio_weighted']:.3f}. "
        f"The mixed-use corrected intermediate area was {national['A_mixed_m2']/1e9:.1f} billion m², so the mixed-use component accounted for {national['Gap_mixed_abs_m2']/1e6:.1f} million m² ({national['Gap_mixed_share_of_total_gap']:.1%}) of the total gap, while the omission / under-coverage component accounted for {national['Gap_omission_abs_m2']/1e6:.1f} million m² ({national['Gap_omission_share_of_total_gap']:.1%})."
    )
    md.append("\n")
    md.append(
        f"Within the gap-filling component (`A_final - A_mixed`), the strict building-level split assigns {strict_gapfill_national['Strict_undercoverage_abs_m2']/1e6:.1f} million m² ({strict_gapfill_national['Strict_undercoverage_share_of_gapfill']:.1%}) to under-coverage of matched buildings and {strict_gapfill_national['Strict_omission_abs_m2']/1e6:.1f} million m² ({strict_gapfill_national['Strict_omission_share_of_gapfill']:.1%}) to omission / zero-registry-area buildings."
    )
    md.append("\n")
    if metro_row is not None and nonmetro_row is not None:
        md.append(
            f"The weighted official-to-final gap ratio was {metro_row['New_total_gap_ratio_weighted']:.3f} in metropolitan municipalities and {nonmetro_row['New_total_gap_ratio_weighted']:.3f} in non-metropolitan municipalities, while the previously used mixed-to-final ratio was {metro_row['Existing_gap_ratio_weighted']:.3f} and {nonmetro_row['Existing_gap_ratio_weighted']:.3f}, respectively."
        )
        md.append("\n")
    md.append("Province-level weighted official-to-final gap ratios were highest in: \n")
    for _, r in top_prov.iterrows():
        md.append(f"- {r['Province_roman']}: {r['New_total_gap_ratio_weighted']:.3f}\n")
    if not gapfill_row.empty and not omission_row.empty and not under_row.empty:
        g = gapfill_row.iloc[0]
        o = omission_row.iloc[0]
        u = under_row.iloc[0]
        md.append("\n## 2. Building-level profile of gap-filled additions\n")
        md.append(
            f"At building level, the BHENET-added stock is low-rise by count: {g['count_share_1_2F']*100:.1f}% of gap-filled buildings are in the 1-2 floor bin. "
            f"By added residential area, however, the split is more mixed, with 1-2 floors contributing {g['area_share_1_2F']*100:.1f}% of the added area and 10+ floors contributing {g['area_share_10Fplus']*100:.1f}%."
        )
        md.append("\n")
        md.append(
            f"Omission additions are not uniformly low-rise: omission area is split between 1-2 floors ({o['area_share_1_2F']*100:.1f}%) and 10+ floors ({o['area_share_10Fplus']*100:.1f}%), "
            f"whereas positive under-coverage additions are almost entirely 1-2 floors ({u['area_share_1_2F']*100:.1f}%)."
        )
        md.append("\n")
        md.append(
            f"Archetype composition reinforces this pattern. Gap-filled buildings are dominated by SF-WL-low by count ({g['count_share_SF_WL_low']*100:.1f}%), while added area is shared between SF-WL-low ({g['area_share_SF_WL_low']*100:.1f}%) and MF-WL-high ({g['area_share_MF_WL_high']*100:.1f}%). "
            f"Construction year should be treated as indicative only, because BHENET_3 builds `Construction.Year` from multiple date fields, imputes missing values by structure, and clips values to training ranges; under that proxy, omission additions still skew older than under-coverage (pre-2010 area share {o['area_share_pre2010']*100:.1f}% vs {u['area_share_pre2010']*100:.1f}%)."
        )
        md.append("\n")
    if not mi_gapfill_row.empty and not mi_omission_row.empty and not mi_under_row.empty:
        mg = mi_gapfill_row.iloc[0]
        mo = mi_omission_row.iloc[0]
        mu = mi_under_row.iloc[0]
        md.append(
            f"The apparent low-intensity signal is not explained by building form alone. In the current q50 export, {mo['zero_stock_area_share']*100:.1f}% of omission-added area has zero `Stock_GF_Resid_pred`, and {mo['missing_building_pk_area_share']*100:.1f}% of omission-added area also lacks `Building_PK`. "
            f"As a result, omission added area shows only {mo['stock_uplift_intensity_kg_m2']:.1f} kg/m² of observed stock uplift, but rises to {mo['nonzero_stock_uplift_intensity_kg_m2']:.1f} kg/m² when zero-stock rows are excluded."
        )
        md.append("\n")
        md.append(
            f"This means the low national uplift intensity is currently dominated by MI coverage loss in omission cases, not by a defensible physical inference that the added buildings are uniformly low-rise or old. "
            f"Under-coverage additions do not show the same behavior: only {mu['zero_stock_area_share']*100:.1f}% of under-coverage area has zero stock, and their uplift intensity is {mu['stock_uplift_intensity_kg_m2']:.1f} kg/m²."
        )
    md.append("\n## 3. Apartment share and gap structure\n")
    if not corr_df.empty:
        for metric, label in [
            ("Existing_gap_ratio", "existing gap ratio"),
            ("New_total_gap_ratio", "official-to-final gap ratio"),
            ("Gap_mixed_share_of_total_gap", "mixed-use share of total gap"),
            ("Gap_omission_share_of_total_gap", "omission share of total gap"),
        ]:
            row = corr_df[corr_df["y"] == metric].iloc[0]
            md.append(f"- Apartment share vs {label}: Spearman ρ = {row['spearman_rho']:.3f}, p = {row['p_value']:.3g}\n")
    md.append("\n## 4. Stock / EC and QC\n")
    md.append(
        f"Under the current q50 final output, the national residential material stock is {national['Total_stock_Mt']:.1f} Mt and the national embodied carbon is {national['Total_EC_MtCO2']:.1f} MtCO₂, corresponding to {national['Stock_per_capita_t']:.1f} t/cap and {national['EC_per_capita_tCO2']:.2f} tCO₂/cap. "
        f"The implied stock intensity is {national['Stock_intensity_kg_m2']:.1f} kg/m² and the steel-to-concrete mass ratio is {national['Steel_Concrete_ratio']:.3f}."
    )
    md.append("\n")
    if not uplift_pred.empty:
        def uplift_pct(metric: str) -> float:
            row = uplift_pred[uplift_pred["metric"] == metric]
            return float(row.iloc[0]["relative_change_pct"]) if not row.empty else float("nan")

        area_up = uplift_pct("Residential floor area")
        stock_up = uplift_pct("Total material stock")
        stock_pc_up = uplift_pct("Stock per capita")
        ec_up = uplift_pct("Total embodied carbon")
        ec_pc_up = uplift_pct("EC per capita")
        md.append(
            f"Relative to the mixed-use corrected baseline (`base_pred`), the BHENET final q50 scenario (`gf_pred`) increased national residential floor area by {area_up:.1f}%, total material stock by {stock_up:.1f}%, stock per capita by {stock_pc_up:.1f}%, total embodied carbon by {ec_up:.1f}%, and embodied carbon per capita by {ec_pc_up:.1f}%."
        )
        md.append("\n")
    md.append(
        f"A QC audit against the manuscript v3 headline table shows {mismatch_count} national metrics that are not reproduced within 5% by the currently available output scenarios. These mismatches are retained as QC findings rather than being force-matched."
    )
    if blocked_items:
        md.append("\n## 5. Remaining blocked items / caveats\n")
        for item in blocked_items:
            md.append(f"- {item}\n")
    out_path = os.path.join(outdir, "Results_draft_gap_stock_context.md")
    Path(out_path).write_text("".join(md), encoding="utf-8")
    return out_path


def write_national_gap_html_summary(
    outdir: str,
    national: pd.Series,
    strict_gapfill_national: pd.Series,
    mixeduse_recon_national: pd.Series,
    national_uplift: pd.DataFrame,
) -> str:
    def fmt_num(value: float, digits: int = 1) -> str:
        return f"{float(value):,.{digits}f}"

    def fmt_pct(value: float, digits: int = 1) -> str:
        return f"{float(value) * 100:.{digits}f}%"

    off_bn = float(national["A_official_m2"]) / 1e9
    mix_bn = float(national["A_mixed_m2"]) / 1e9
    fin_bn = float(national["A_final_m2"]) / 1e9
    total_gap_m = float(national["Gap_total_abs_m2"]) / 1e6
    mixed_gap_m = float(national["Gap_mixed_abs_m2"]) / 1e6
    gapfill_gap_m = float(national["Gap_omission_abs_m2"]) / 1e6
    mixed_gap_pct = float(national["Gap_mixed_share_of_total_gap"])
    gapfill_gap_pct = float(national["Gap_omission_share_of_total_gap"])

    strict_under_m = float(strict_gapfill_national["Strict_undercoverage_abs_m2"]) / 1e6
    strict_omit_m = float(strict_gapfill_national["Strict_omission_abs_m2"]) / 1e6
    strict_under_pct = float(strict_gapfill_national["Strict_undercoverage_share_of_gapfill"])
    strict_omit_pct = float(strict_gapfill_national["Strict_omission_share_of_gapfill"])
    missing_sig_pct = float(strict_gapfill_national["Strict_omission_missing_sig_share_of_gapfill"])

    gross_mixed_m = float(mixeduse_recon_national["Gross_mixed_use_add_m2"]) / 1e6
    net_mixed_m = float(mixeduse_recon_national["Net_mixed_use_gap_m2"]) / 1e6
    mixed_offset_m = float(mixeduse_recon_national["Implied_mixed_use_offset_m2"]) / 1e6

    uplift = national_uplift[
        national_uplift["base_scenario"].eq("base_pred") & national_uplift["final_scenario"].eq("gf_pred")
    ].copy()
    uplift_lookup = uplift.set_index("metric").to_dict("index") if not uplift.empty else {}

    area_uplift_pct = uplift_lookup.get("Residential floor area", {}).get("relative_change_pct", np.nan)
    official_area_uplift_pct = (float(national["New_total_gap_ratio_weighted"]) - 1.0) * 100.0
    stock_uplift_pct = uplift_lookup.get("Total material stock", {}).get("relative_change_pct", np.nan)
    stock_pc_base = uplift_lookup.get("Stock per capita", {}).get("base_value", np.nan)
    stock_pc_final = uplift_lookup.get("Stock per capita", {}).get("final_value", np.nan)
    stock_pc_pct = uplift_lookup.get("Stock per capita", {}).get("relative_change_pct", np.nan)
    ec_pc_base = uplift_lookup.get("EC per capita", {}).get("base_value", np.nan)
    ec_pc_final = uplift_lookup.get("EC per capita", {}).get("final_value", np.nan)
    ec_pc_pct = uplift_lookup.get("EC per capita", {}).get("relative_change_pct", np.nan)
    total_stock_final = uplift_lookup.get("Total material stock", {}).get("final_value", np.nan)
    total_ec_final = uplift_lookup.get("Total embodied carbon", {}).get("final_value", np.nan)
    total_ec_pct = uplift_lookup.get("Total embodied carbon", {}).get("relative_change_pct", np.nan)
    stock_int_base = uplift_lookup.get("Stock intensity", {}).get("base_value", np.nan)
    stock_int_final = uplift_lookup.get("Stock intensity", {}).get("final_value", np.nan)
    ec_int_final = uplift_lookup.get("EC intensity", {}).get("final_value", np.nan)
    gapfill_stock_int = np.nan
    if "Gapfill_total_abs_m2" in strict_gapfill_national.index and float(strict_gapfill_national["Gapfill_total_abs_m2"]) > 0:
        gapfill_stock_int = (float(uplift_lookup.get("Total material stock", {}).get("absolute_change", np.nan)) * 1e6) / float(strict_gapfill_national["Gapfill_total_abs_m2"])

    html_text = f"""<!DOCTYPE html>
<html lang="ko">
<head>
  <meta charset="utf-8" />
  <meta name="viewport" content="width=device-width, initial-scale=1" />
  <title>BHENET National Gap Summary</title>
  <style>
    :root {{
      --bg: #f4efe6;
      --paper: #fffdf8;
      --ink: #1f2933;
      --muted: #5a6772;
      --line: #d7cbb9;
      --accent: #1f6f8b;
      --accent2: #d07a28;
      --accent3: #3f9b7c;
      --accent4: #bf4d52;
      --shadow: 0 18px 40px rgba(50, 40, 20, 0.08);
    }}
    * {{ box-sizing: border-box; }}
    body {{
      margin: 0;
      font-family: "Segoe UI", "Helvetica Neue", Arial, sans-serif;
      color: var(--ink);
      background:
        radial-gradient(circle at top left, rgba(208,122,40,0.16), transparent 26%),
        radial-gradient(circle at top right, rgba(31,111,139,0.18), transparent 30%),
        linear-gradient(180deg, #efe5d5 0%, var(--bg) 42%, #f8f5ef 100%);
    }}
    .page {{
      max-width: 1240px;
      margin: 0 auto;
      padding: 32px 24px 56px;
    }}
    .hero {{
      background: linear-gradient(135deg, rgba(255,255,255,0.94), rgba(255,250,240,0.92));
      border: 1px solid rgba(215,203,185,0.9);
      border-radius: 24px;
      padding: 28px 30px;
      box-shadow: var(--shadow);
    }}
    .eyebrow {{
      font-size: 12px;
      letter-spacing: 0.18em;
      text-transform: uppercase;
      color: var(--accent);
      font-weight: 700;
      margin-bottom: 10px;
    }}
    h1 {{
      margin: 0 0 12px;
      font-size: 38px;
      line-height: 1.05;
    }}
    .lead {{
      margin: 0;
      font-size: 18px;
      line-height: 1.65;
      color: var(--muted);
      max-width: 980px;
    }}
    .grid {{
      display: grid;
      grid-template-columns: repeat(4, minmax(0, 1fr));
      gap: 16px;
      margin-top: 18px;
    }}
    .card {{
      background: var(--paper);
      border: 1px solid var(--line);
      border-radius: 20px;
      padding: 18px 18px 16px;
      box-shadow: var(--shadow);
    }}
    .card h2 {{
      margin: 0 0 10px;
      font-size: 15px;
      color: var(--muted);
      font-weight: 700;
    }}
    .metric {{
      font-size: 34px;
      line-height: 1;
      font-weight: 800;
      margin: 0 0 8px;
    }}
    .sub {{
      margin: 0;
      color: var(--muted);
      font-size: 14px;
      line-height: 1.5;
    }}
    .two-col {{
      display: grid;
      grid-template-columns: 1.15fr 0.85fr;
      gap: 18px;
      margin-top: 18px;
    }}
    .figure-panel {{
      background: var(--paper);
      border: 1px solid var(--line);
      border-radius: 24px;
      padding: 18px;
      box-shadow: var(--shadow);
    }}
    .figure-panel img {{
      width: 100%;
      display: block;
      border-radius: 18px;
      border: 1px solid #d9d9d9;
      background: white;
    }}
    .section-title {{
      margin: 0 0 14px;
      font-size: 22px;
      line-height: 1.2;
    }}
    .story {{
      display: grid;
      gap: 14px;
    }}
    .story-block {{
      background: var(--paper);
      border: 1px solid var(--line);
      border-radius: 20px;
      padding: 18px;
      box-shadow: var(--shadow);
    }}
    .story-block h3 {{
      margin: 0 0 8px;
      font-size: 17px;
    }}
    .story-block p {{
      margin: 0;
      color: var(--muted);
      line-height: 1.65;
      font-size: 15px;
    }}
    ul {{
      margin: 10px 0 0 18px;
      padding: 0;
      color: var(--muted);
      line-height: 1.6;
    }}
    .footer {{
      margin-top: 18px;
      color: var(--muted);
      font-size: 13px;
      text-align: right;
    }}
    @media (max-width: 980px) {{
      .grid {{ grid-template-columns: repeat(2, minmax(0, 1fr)); }}
      .two-col {{ grid-template-columns: 1fr; }}
    }}
    @media (max-width: 640px) {{
      .page {{ padding: 18px 14px 40px; }}
      h1 {{ font-size: 30px; }}
      .grid {{ grid-template-columns: 1fr; }}
    }}
  </style>
</head>
<body>
  <main class="page">
    <section class="hero">
      <div class="eyebrow">BHENET / q50 / National Summary</div>
      <h1>BHENET 보완으로 전국 주거 연면적은 공식값 대비 {official_area_uplift_pct:.1f}% 상향</h1>
      <p class="lead">
        전체 gap {fmt_num(total_gap_m)} million m² 중 mixed-use의 순기여는 {fmt_num(mixed_gap_m)} million m² ({fmt_pct(mixed_gap_pct)}), 
        나머지 {fmt_num(gapfill_gap_m)} million m² ({fmt_pct(gapfill_gap_pct)})는 gap-filling에서 발생했습니다.
        gap-filling 내부를 strict하게 나누면 under-coverage {fmt_num(strict_under_m)} million m² ({fmt_pct(strict_under_pct)}),
        omission {fmt_num(strict_omit_m)} million m² ({fmt_pct(strict_omit_pct)})입니다.
      </p>
      <div class="grid">
        <article class="card">
          <h2>주거 연면적</h2>
          <p class="metric">{fmt_num(off_bn, 2)} → {fmt_num(fin_bn, 2)}</p>
          <p class="sub">billion m², official baseline → BHENET final</p>
        </article>
        <article class="card">
          <h2>총 자재스톡</h2>
          <p class="metric">{fmt_num(total_stock_final, 1)} Mt</p>
          <p class="sub">baseline 대비 +{stock_uplift_pct:.1f}% 상향</p>
        </article>
        <article class="card">
          <h2>인당 자재스톡</h2>
          <p class="metric">{fmt_num(stock_pc_base, 1)} → {fmt_num(stock_pc_final, 1)}</p>
          <p class="sub">t/cap, baseline 대비 +{stock_pc_pct:.1f}% 상향</p>
        </article>
        <article class="card">
          <h2>인당 EC</h2>
          <p class="metric">{fmt_num(ec_pc_base, 2)} → {fmt_num(ec_pc_final, 2)}</p>
          <p class="sub">tCO₂/cap, baseline 대비 +{ec_pc_pct:.1f}% 상향</p>
        </article>
      </div>
    </section>

    <section class="two-col">
      <div class="figure-panel">
        <h2 class="section-title">한 장으로 보는 구조</h2>
        <img src="Figure8_national_gap_storyboard.png" alt="National BHENET gap storyboard" />
      </div>

      <div class="story">
        <section class="story-block">
          <h3>교수님께 드릴 핵심 답변</h3>
          <p>
            이번 BHENET 보완은 mixed-use 보정보다 omission 복원 효과가 훨씬 큽니다.
            총 gap 기준 mixed-use 순기여는 {fmt_pct(mixed_gap_pct)}에 그치고,
            gap-filling이 {fmt_pct(gapfill_gap_pct)}를 차지했습니다. 최종 인당 자재스톡은
            {fmt_num(stock_pc_final, 1)} t/cap, 인당 EC는 {fmt_num(ec_pc_final, 2)} tCO₂/cap입니다.
          </p>
        </section>

        <section class="story-block">
          <h3>gap-filling 내부 의미</h3>
          <p>
            under-coverage는 기존 대장에 건물/면적은 있었지만 면적이 작게 잡힌 경우이고,
            omission은 대장상 주거 연면적이 없거나 0으로 남아 있다가 BHENET에서 새로 복원된 경우입니다.
            이번 결과에서는 omission 비중이 {fmt_pct(strict_omit_pct)}로 훨씬 큽니다.
          </p>
        </section>

        <section class="story-block">
          <h3>건물 특성 해석</h3>
          <p>
            gap-filled 건물은 개수 기준으로는 저층성이 강하지만, 추가 면적 기준으로는 저층과 고층이 함께 큽니다.
            특히 omission 면적은 1–2층 43.4%, 10층 이상 44.4%로 나뉘어,
            “저층 건물만 누락되었다”로 단순화하기는 어렵습니다.
          </p>
        </section>

        <section class="story-block">
          <h3>stock / EC 변화</h3>
          <p>
            BHENET 보완 이후 총 자재스톡은 {fmt_num(total_stock_final, 1)} Mt,
            총 embodied carbon은 {fmt_num(total_ec_final, 1)} MtCO₂입니다.
            baseline 대비 총 자재스톡은 +{stock_uplift_pct:.1f}%, 총 EC는 +{total_ec_pct:.1f}% 상향되었습니다.
          </p>
        </section>

        <section class="story-block">
          <h3>강도 해석</h3>
          <p>
            추가된 면적의 평균 stock intensity는 약 {fmt_num(gapfill_stock_int, 0)} kg/m²로,
            baseline 평균 {fmt_num(stock_int_base, 0)} kg/m²보다 낮습니다.
            그 결과 최종 전국 평균 stock intensity는 {fmt_num(stock_int_final, 0)} kg/m²,
            EC intensity는 {fmt_num(ec_int_final, 1)} kgCO₂/m²입니다.
          </p>
        </section>
      </div>
    </section>

    <div class="footer">Generated from results_analysis_pipeline.py | Figure8_national_gap_storyboard.png 기준</div>
  </main>
</body>
</html>
"""
    out_path = os.path.join(outdir, "National_gap_summary.html")
    Path(out_path).write_text(html_text, encoding="utf-8")
    return out_path


def main() -> None:
    parser = argparse.ArgumentParser(description="Reproducible downstream analysis pipeline for gap decomposition, stock/EC QC, and context benchmarks.")
    parser.add_argument("--stock-excel", default=DEFAULT_STOCK_EXCEL)
    parser.add_argument("--mart-parquet", default=DEFAULT_MART_PARQUET)
    parser.add_argument("--grdp-gpkg", default=DEFAULT_GRDP_GPKG)
    parser.add_argument("--building-gpkg-dir", default=DEFAULT_BUILDING_GPKG_DIR)
    parser.add_argument("--mart-common-r", default=DEFAULT_MART_COMMON)
    parser.add_argument("--inventory-xlsx", default=DEFAULT_INVENTORY_XLSX)
    parser.add_argument("--outdir", default=DEFAULT_OUTDIR)
    parser.add_argument("--cache-dir", default=DEFAULT_CACHE_DIR)
    parser.add_argument("--rebuild-building-cache", action="store_true")
    parser.add_argument("--skip-maps", action="store_true")
    parser.add_argument("--include-outlier", action="store_true")
    args = parser.parse_args()

    run_outdir = create_run_outdir(args.outdir)
    log(f"[outdir] {run_outdir}")

    scan_df = scan_project_files([
        "/Users/parkseongjun/BDMI/BuildingMI",
        "/Users/parkseongjun/seo_data",
    ])
    scan_df.to_csv(os.path.join(run_outdir, "project_file_scan.csv"), index=False)

    res_standard = parse_res_standard(args.mart_common_r)
    Path(os.path.join(run_outdir, "source_of_truth.json")).write_text(
        json.dumps({
            "source_scripts": [
                str(Path(args.mart_common_r).resolve()),
                str(Path("/Users/parkseongjun/BDMI/BuildingMI/RScripts/BHENET_3_MIandEC.R").resolve()),
                str(Path("/Users/parkseongjun/BDMI/BuildingMI/RScripts/BHENET_4_Plotting.R").resolve()),
                str(Path("/Users/parkseongjun/BDMI/BuildingMI/RScripts/BHENET_5_SocialData.R").resolve()),
            ],
            "res_standard": res_standard,
        }, ensure_ascii=False, indent=2),
        encoding="utf-8",
    )

    log(f"[load] stock excel: {args.stock_excel}")
    stock = first_sheet_excel(args.stock_excel)
    stock = attach_official_baselines(stock, args.mart_parquet, res_standard)

    building_muni, building_arch = build_building_level_cache(
        building_gpkg_dir=args.building_gpkg_dir,
        cache_dir=args.cache_dir,
        rebuild=args.rebuild_building_cache,
    )
    shutil_muni = os.path.join(run_outdir, "building_level_municipality_enrichment.csv")
    shutil_arch = os.path.join(run_outdir, "building_level_archetype_enrichment.csv")
    building_muni.to_csv(shutil_muni, index=False)
    building_arch.to_csv(shutil_arch, index=False)

    stock["SIG_CD_GRDP"] = pd.to_numeric(stock["SIG_CD_GRDP"], errors="coerce").astype("Int64")
    stock = stock.merge(building_muni, how="left", on="SIG_CD_GRDP")
    stock = compute_metrics(stock)
    stock_all = stock.copy()
    if not args.include_outlier:
        analysis_df = stock[stock["Sigungu"] != OUTLIER_SIGUNGU].copy()
    else:
        analysis_df = stock.copy()

    domestic_inventory = read_inventory_sheet(args.inventory_xlsx, "Domestic_key_results")
    intl_df = read_inventory_sheet(args.inventory_xlsx, "Intl_benchmarks")

    national_summary = summarize_level(analysis_df, [], "National")
    metro_summary = summarize_level(analysis_df, ["MetroClass"], "MetroClass")
    province_summary = summarize_level(analysis_df, ["Province", "Province_roman"], "Province")
    municipality_summary = analysis_df.copy()
    national_summary_all = summarize_level(stock_all, [], "National_all")
    metro_summary_all = summarize_level(stock_all, ["MetroClass"], "MetroClass")
    province_summary_all = summarize_level(stock_all, ["Province", "Province_roman"], "Province")
    strict_gapfill_national, mixeduse_recon_national = compute_national_gap_diagnostics(args.building_gpkg_dir)
    gapfill_building_summary, gapfill_building_profile, gapfill_building_notes = compute_gapfill_building_profiles(args.building_gpkg_dir)
    gapfill_mi_coverage_summary, gapfill_mi_coverage_profile = compute_gapfill_mi_coverage_diagnostics(args.building_gpkg_dir)
    total_gap_national = float(national_summary.iloc[0]["Gap_total_abs_m2"])
    gapfill_total_national = float(national_summary.iloc[0]["Gap_omission_abs_m2"])
    net_mixed_gap_national = float(national_summary.iloc[0]["Gap_mixed_abs_m2"])
    strict_gapfill_national["Gap_total_abs_m2"] = total_gap_national
    strict_gapfill_national["Strict_undercoverage_share_of_gapfill"] = strict_gapfill_national["Strict_undercoverage_abs_m2"] / gapfill_total_national
    strict_gapfill_national["Strict_omission_share_of_gapfill"] = strict_gapfill_national["Strict_omission_abs_m2"] / gapfill_total_national
    strict_gapfill_national["Strict_omission_with_sig_share_of_gapfill"] = strict_gapfill_national["Strict_omission_with_sig_m2"] / gapfill_total_national
    strict_gapfill_national["Strict_omission_missing_sig_share_of_gapfill"] = strict_gapfill_national["Strict_omission_missing_sig_m2"] / gapfill_total_national
    strict_gapfill_national["Strict_undercoverage_share_of_total_gap"] = strict_gapfill_national["Strict_undercoverage_abs_m2"] / total_gap_national
    strict_gapfill_national["Strict_omission_share_of_total_gap"] = strict_gapfill_national["Strict_omission_abs_m2"] / total_gap_national
    strict_gapfill_national["Strict_gapfill_closure_error_m2"] = strict_gapfill_national["Gapfill_total_abs_m2"] - gapfill_total_national
    mixeduse_recon_national["Gap_total_abs_m2"] = total_gap_national
    mixeduse_recon_national["Net_mixed_use_gap_m2"] = net_mixed_gap_national
    mixeduse_recon_national["Implied_mixed_use_offset_m2"] = mixeduse_recon_national["Gross_mixed_use_add_m2"] - net_mixed_gap_national
    mixeduse_recon_national["Gross_mixed_use_add_share_of_total_gap"] = mixeduse_recon_national["Gross_mixed_use_add_m2"] / total_gap_national
    mixeduse_recon_national["Net_mixed_use_gap_share_of_total_gap"] = mixeduse_recon_national["Net_mixed_use_gap_m2"] / total_gap_national
    mixeduse_recon_national["Implied_mixed_use_offset_share_of_total_gap"] = mixeduse_recon_national["Implied_mixed_use_offset_m2"] / total_gap_national

    corr_df, ap_quintiles, pop_quintiles = compute_apartment_and_gap_stats(analysis_df)
    national_arch, metro_arch = compute_archetype_gap_tables(analysis_df)
    qc_scenarios = compute_qc_scenarios(stock)
    national_uplift = compute_national_bhenet_uplift(qc_scenarios)
    manuscript_qc = build_manuscript_qc_table(domestic_inventory, qc_scenarios)

    top_bottom_new = top_bottom_municipalities(
        analysis_df,
        "New_total_gap_ratio",
        min_denom_col="A_official",
        min_denom_value=1e6,
    )
    top_bottom_existing = top_bottom_municipalities(
        analysis_df,
        "Existing_gap_ratio",
        min_denom_col="A_mixed",
        min_denom_value=1e6,
    )

    blocked_items: List[str] = []
    if np.allclose(
        pd.to_numeric(stock["ResidNetArea_base_over"], errors="coerce").fillna(0.0),
        pd.to_numeric(stock["ResidNetArea_base"], errors="coerce").fillna(0.0),
    ):
        blocked_items.append("Municipality export shows ResidNetArea_base_over == ResidNetArea_base; basement exclusion effect appears negligible in the current export and should be cross-checked at building level.")
    if np.allclose(
        pd.to_numeric(stock["ResidNetArea_gf_over"], errors="coerce").fillna(0.0),
        pd.to_numeric(stock["ResidNetArea_gf"], errors="coerce").fillna(0.0),
    ):
        blocked_items.append("Municipality export shows ResidNetArea_gf_over == ResidNetArea_gf; above-ground correction is not separated in the current output table.")
    if not args.include_outlier:
        blocked_items.append(f"Default analysis tables exclude {OUTLIER_SIGUNGU}; full 229-municipality table is still exported separately.")
    blocked_items.append("Stage-wise registry matching QA rates are not yet exported by the current pipeline. The strict gapfill split is area-based, using matched-building corrections versus no-registry-area additions.")
    if national_uplift.empty:
        blocked_items.append("National BHENET uplift summary could not be computed because paired base_* and gf_* stock/EC scenarios are unavailable. Re-run BHENET_3_MIandEC.R with --vs-base if needed.")
    if not strict_gapfill_national.empty:
        closure_err = float(strict_gapfill_national.iloc[0]["Strict_gapfill_closure_error_m2"])
        if abs(closure_err) > 5e6:
            blocked_items.append(f"Strict gapfill split does not fully close against A_final - A_mixed in the current export (closure error {closure_err/1e6:.1f} million m²).")
    if not gapfill_mi_coverage_summary.empty:
        omission_cov = gapfill_mi_coverage_summary[gapfill_mi_coverage_summary["scenario"].eq("Omission")]
        if not omission_cov.empty and float(omission_cov.iloc[0]["zero_stock_area_share"]) > 0.5:
            blocked_items.append(
                f"Omission-added area has very poor MI output coverage in the current export: {float(omission_cov.iloc[0]['zero_stock_area_share'])*100:.1f}% of omission area has zero Stock_GF_Resid_pred and should not be over-interpreted as genuinely low-intensity stock."
            )
    blocked_items.append("Proxy mixed-use diagnostics are exported separately from the headline net gap shares; gross mixed-use additions should not be interpreted as the net mixed-use gap contribution.")

    stock_all_export = drop_mean_columns(stock_all)
    analysis_export = drop_mean_columns(analysis_df)

    enriched_path = os.path.join(run_outdir, "municipality_enriched_analysis.csv")
    analysis_export.to_csv(enriched_path, index=False)
    enriched_all_path = os.path.join(run_outdir, "municipality_enriched_all.csv")
    stock_all_export.to_csv(enriched_all_path, index=False)
    national_uplift_path = os.path.join(run_outdir, "national_bhenet_uplift.csv")
    national_uplift.to_csv(national_uplift_path, index=False)
    gapfill_summary_path = os.path.join(run_outdir, "gapfill_building_summary.csv")
    gapfill_profile_path = os.path.join(run_outdir, "gapfill_building_profile.csv")
    gapfill_notes_path = os.path.join(run_outdir, "gapfill_building_notes.csv")
    gapfill_mi_summary_path = os.path.join(run_outdir, "gapfill_mi_coverage_summary.csv")
    gapfill_mi_profile_path = os.path.join(run_outdir, "gapfill_mi_coverage_profile.csv")
    gapfill_building_summary.to_csv(gapfill_summary_path, index=False)
    gapfill_building_profile.to_csv(gapfill_profile_path, index=False)
    gapfill_building_notes.to_csv(gapfill_notes_path, index=False)
    gapfill_mi_coverage_summary.to_csv(gapfill_mi_summary_path, index=False)
    gapfill_mi_coverage_profile.to_csv(gapfill_mi_profile_path, index=False)

    workbook = os.path.join(run_outdir, "Analysis_summary_tables.xlsx")
    with pd.ExcelWriter(workbook, engine="openpyxl") as writer:
        stock_all_export.to_excel(writer, sheet_name="Municipality_enriched_all", index=False)
        analysis_export.to_excel(writer, sheet_name="Municipality_enriched", index=False)
        national_summary.to_excel(writer, sheet_name="National_summary", index=False)
        metro_summary.to_excel(writer, sheet_name="Metro_summary", index=False)
        province_summary.to_excel(writer, sheet_name="Province_summary", index=False)
        national_summary_all.to_excel(writer, sheet_name="National_summary_all", index=False)
        metro_summary_all.to_excel(writer, sheet_name="Metro_summary_all", index=False)
        province_summary_all.to_excel(writer, sheet_name="Province_summary_all", index=False)
        top_bottom_new.to_excel(writer, sheet_name="TopBottom_new_gap_ratio", index=False)
        top_bottom_existing.to_excel(writer, sheet_name="TopBottom_existing_gap", index=False)
        corr_df.to_excel(writer, sheet_name="Apartment_correlations", index=False)
        ap_quintiles.to_excel(writer, sheet_name="Apartment_quintiles", index=False)
        pop_quintiles.to_excel(writer, sheet_name="Population_quintiles", index=False)
        national_arch.to_excel(writer, sheet_name="Archetype_gap_national", index=False)
        metro_arch.to_excel(writer, sheet_name="Archetype_gap_metro", index=False)
        strict_gapfill_national.to_excel(writer, sheet_name="Strict_gapfill_national", index=False)
        mixeduse_recon_national.to_excel(writer, sheet_name="Mixeduse_recon_nat", index=False)
        gapfill_building_summary.to_excel(writer, sheet_name="Gapfill_bldg_summary", index=False)
        gapfill_building_profile.to_excel(writer, sheet_name="Gapfill_bldg_profile", index=False)
        gapfill_building_notes.to_excel(writer, sheet_name="Gapfill_bldg_notes", index=False)
        gapfill_mi_coverage_summary.to_excel(writer, sheet_name="Gapfill_MI_cov_sum", index=False)
        gapfill_mi_coverage_profile.to_excel(writer, sheet_name="Gapfill_MI_cov_prof", index=False)
        qc_scenarios.to_excel(writer, sheet_name="QC_scenarios", index=False)
        national_uplift.to_excel(writer, sheet_name="National_BHENET_uplift", index=False)
        manuscript_qc.to_excel(writer, sheet_name="QC_vs_manuscript_v3", index=False)
        intl_df.to_excel(writer, sheet_name="Intl_context", index=False)
        scan_df.to_excel(writer, sheet_name="Project_scan", index=False)
        pd.DataFrame({"blocked_item": blocked_items}).to_excel(writer, sheet_name="Blocked_items", index=False)

    compiled_pdf_path = os.path.join(run_outdir, "Analysis_figures_compiled.pdf")
    with PdfPages(compiled_pdf_path) as compiled_pdf:
        plot_waterfalls(analysis_df, run_outdir, compiled_pdf)
        plot_gap_distribution(analysis_df, province_summary, run_outdir, compiled_pdf)
        plot_apartment_relationships(analysis_df, corr_df, run_outdir, compiled_pdf)
        plot_qc_and_context(qc_scenarios, manuscript_qc, intl_df, run_outdir, compiled_pdf)
        plot_archetype_gap(national_arch, metro_arch, run_outdir, compiled_pdf)
        plot_national_bhenet_uplift(national_uplift, run_outdir, compiled_pdf)
        plot_national_gap_storyboard(
            national_summary.iloc[0],
            strict_gapfill_national.iloc[0],
            mixeduse_recon_national.iloc[0],
            national_uplift,
            run_outdir,
            compiled_pdf,
        )
        plot_gapfill_building_characteristics(
            gapfill_building_summary,
            gapfill_building_profile,
            run_outdir,
            compiled_pdf,
        )
        plot_gapfill_mi_coverage_diagnostic(
            gapfill_mi_coverage_summary,
            gapfill_mi_coverage_profile,
            run_outdir,
            compiled_pdf,
        )
        if not args.skip_maps:
            plot_gap_maps(analysis_df, args.grdp_gpkg, run_outdir, compiled_pdf)

    draft_path = write_results_draft(
        run_outdir,
        national_summary.iloc[0],
        strict_gapfill_national.iloc[0],
        gapfill_building_summary,
        gapfill_mi_coverage_summary,
        metro_summary,
        province_summary,
        corr_df,
        manuscript_qc,
        national_uplift,
        blocked_items,
    )
    html_summary_path = write_national_gap_html_summary(
        run_outdir,
        national_summary.iloc[0],
        strict_gapfill_national.iloc[0],
        mixeduse_recon_national.iloc[0],
        national_uplift,
    )

    log(f"[done] enriched table: {enriched_path}")
    log(f"[done] summary workbook: {workbook}")
    log(f"[done] BHENET uplift: {national_uplift_path}")
    log(f"[done] gapfill building summary: {gapfill_summary_path}")
    log(f"[done] gapfill MI coverage summary: {gapfill_mi_summary_path}")
    log(f"[done] figures pdf: {compiled_pdf_path}")
    log(f"[done] draft: {draft_path}")
    log(f"[done] html summary: {html_summary_path}")


if __name__ == "__main__":
    main()
