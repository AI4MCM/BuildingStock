#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
make_figures_residential_stock.py

Reproducible figure generator (RESIDENTIAL STOCK ONLY) for:
"Building-level estimation of residential material stock and embodied carbon in Korea
using satellite imagery and AI" (Seo et al.)

Input (recommended):
    - StockSocialData_Korea4_5_3.xlsx  (single sheet; 229 municipalities)

This script intentionally uses *residential* columns only:
    - Residential floor area:  ResidNetArea_gf(_over), ResidNetArea_base(_over)
    - Residential material stock: Concrete_gf, Steel_gf
    - Residential embodied carbon: EC_Concrete_gf, EC_Steel_gf
    - Apartment share proxy: Area_gf_{MF.*, SF.*} (MF+SF only; excludes Area_gf_NonResidential)

Non-residential summary columns (e.g., TotalNetArea_gf, Area_gf_NonResidential) are never
used in the stock/carbon calculations.

Outputs (PDF + PNG):
    - Figure1_scaling.(pdf/png)
    - Figure2_apartment_correlations.(pdf/png)
    - Figure3_lorenz.(pdf/png)
    - Figure4_quintiles.(pdf/png)
    - Figure5_gap_analysis.(pdf/png)
    - Results_summary_tables.xlsx
    - ResidentialStock_Figures_compiled.pdf  (all figures merged)

Usage:
    python make_figures_residential_stock.py --excel "/path/to/StockSocialData_Korea4_5_3.xlsx" --outdir ./figures
    python make_figures_residential_stock.py --excel "StockSocialData_Korea4_5_3.xlsx" --outdir ./figures --include-outlier
    python make_figures_residential_stock.py --use-former --outdir ./figures

Notes:
    - "군위군" (Gyeongbuk) has a known data issue (only 3 buildings; area=138 m²).
      To reproduce the manuscript regression/quintile/inequality results, this script excludes 군위군
      in regression, quintiles, and inequality calculations by default.
"""

from __future__ import annotations

import argparse
import os
from dataclasses import dataclass
from datetime import datetime
from typing import Dict, Tuple, Optional, Sequence

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.backends.backend_pdf import PdfPages
from scipy import stats


# -----------------------------
# Configuration
# -----------------------------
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

OUTLIER_SIGUNGU = "군위군"  # known issue
DEFAULT_EXCEL_PATH = "/Users/parkseongjun/Dropbox/Sustainable AI/Analysis/Output/StockSocialData_Korea4_5_3.xlsx"
BUILDING_STOCK_EXCEL_PATH = "/Users/parkseongjun/seo_data/Building Stock Data by Si-gun-gu.xlsx"
MEAN_COLUMN_CANDIDATES: Dict[str, Sequence[str]] = {
    "Concrete_gf": (
        "Concrete_gf_mean",
        "Stock_GF_Concrete_Resid_mean",
        "Concrete_gf.1",
    ),
    "Steel_gf": (
        "Steel_gf_mean",
        "Stock_GF_Steel_Resid_mean",
        "Steel_gf.1",
    ),
    "EC_Concrete_gf": (
        "EC_Concrete_gf_mean",
        "EC_GF_Concrete_Resid_mean",
        "EC_Concrete_gf.1",
    ),
    "EC_Steel_gf": (
        "EC_Steel_gf_mean",
        "EC_GF_Steel_Resid_mean",
        "EC_Steel_gf.1",
    ),
}


# -----------------------------
# Utilities
# -----------------------------
def p_to_stars(p: float) -> str:
    """Convert p-value to significance stars."""
    if p < 0.001:
        return "***"
    if p < 0.01:
        return "**"
    if p < 0.05:
        return "*"
    return ""


def ensure_outdir(path: str) -> str:
    os.makedirs(path, exist_ok=True)
    return path


def create_run_outdir(base_outdir: str) -> str:
    """Create a run-specific output directory under base_outdir."""
    base = ensure_outdir(base_outdir)
    stamp = datetime.now().strftime("run_%Y%m%d_%H%M%S")
    run_dir = os.path.join(base, stamp)
    n = 1
    while os.path.exists(run_dir):
        run_dir = os.path.join(base, f"{stamp}_{n:02d}")
        n += 1
    os.makedirs(run_dir, exist_ok=False)
    return run_dir


def pick_first_existing(df: pd.DataFrame, candidates: Sequence[str]) -> str:
    """Return the first column name that exists in df; raise if none exist."""
    for c in candidates:
        if c in df.columns:
            return c
    raise KeyError(f"None of these required columns were found: {list(candidates)}")


def pick_optional_existing(df: pd.DataFrame, candidates: Sequence[str]) -> Optional[str]:
    """Return the first matching column in df, or None if not found."""
    for c in candidates:
        if c in df.columns:
            return c
    return None


def save_figure(
    fig: plt.Figure,
    outdir: str,
    stem: str,
    compiled_pdf: Optional[PdfPages] = None,
    dpi: int = 300,
) -> None:
    """Save a figure as PDF+PNG and optionally append it to a compiled multi-page PDF."""
    pdf_path = os.path.join(outdir, f"{stem}.pdf")
    png_path = os.path.join(outdir, f"{stem}.png")

    fig.savefig(pdf_path, dpi=dpi, bbox_inches="tight")
    fig.savefig(png_path, dpi=dpi, bbox_inches="tight")

    if compiled_pdf is not None:
        compiled_pdf.savefig(fig, dpi=dpi)


# -----------------------------
# Metrics
# -----------------------------
def add_derived_metrics(df: pd.DataFrame) -> pd.DataFrame:
    """
    Add all derived variables needed for figures, using *residential* totals only.
    """
    out = df.copy()

    # Pick residential floor area columns (over-ground if available; otherwise fallback)
    fa_gf = pick_first_existing(out, ["ResidNetArea_gf_over", "ResidNetArea_gf"])
    fa_base = pick_first_existing(out, ["ResidNetArea_base_over", "ResidNetArea_base"])

    out["_FA_gf_m2"] = pd.to_numeric(out[fa_gf], errors="coerce")
    out["_FA_base_m2"] = pd.to_numeric(out[fa_base], errors="coerce")

    # Residential stock & carbon totals (already residential in this dataset)
    for col in ["Concrete_gf", "Steel_gf", "EC_Concrete_gf", "EC_Steel_gf", "Population_2021"]:
        if col not in out.columns:
            raise KeyError(f"Required column missing in input excel: {col}")

    out["Concrete_kg"] = pd.to_numeric(out["Concrete_gf"], errors="coerce")
    out["Steel_kg"] = pd.to_numeric(out["Steel_gf"], errors="coerce")
    out["MS_total_kg"] = out["Concrete_kg"] + out["Steel_kg"]

    out["EC_Concrete_kgCO2"] = pd.to_numeric(out["EC_Concrete_gf"], errors="coerce")
    out["EC_Steel_kgCO2"] = pd.to_numeric(out["EC_Steel_gf"], errors="coerce")
    out["EC_total_kgCO2"] = out["EC_Concrete_kgCO2"] + out["EC_Steel_kgCO2"]

    pop = pd.to_numeric(out["Population_2021"], errors="coerce")

    # Per capita (t/cap; tCO2/cap)
    out["MS_per_capita_t"] = out["MS_total_kg"] / pop / 1000.0
    out["EC_per_capita_tCO2"] = out["EC_total_kgCO2"] / pop / 1000.0

    # Per area (kg/m²) — residential floor area
    out["MS_intensity_kg_m2"] = out["MS_total_kg"] / out["_FA_gf_m2"]

    # Floor area per capita (m²/cap)
    out["FA_per_capita_m2"] = out["_FA_gf_m2"] / pop

    # Material split per cap
    out["Concrete_per_capita_t"] = out["Concrete_kg"] / pop / 1000.0
    out["Steel_per_capita_t"] = out["Steel_kg"] / pop / 1000.0

    # Steel/concrete mass ratio
    out["Steel_Concrete_ratio"] = out["Steel_kg"] / out["Concrete_kg"]

    # Apartment share among (MF + SF) building-type floor areas (exclude NonResidential)
    # This is consistent with the manuscript's "apartment share" definition.
    required_area_cols = [
        "Area_gf_MF.WL.high", "Area_gf_MF.WL.low", "Area_gf_MF.PC.low", "Area_gf_SF.WL.low",
    ]
    if all(c in out.columns for c in required_area_cols):
        num = (
            pd.to_numeric(out["Area_gf_MF.WL.high"], errors="coerce")
            + pd.to_numeric(out["Area_gf_MF.WL.low"], errors="coerce")
            + pd.to_numeric(out["Area_gf_MF.PC.low"], errors="coerce")
        )
        den = num + pd.to_numeric(out["Area_gf_SF.WL.low"], errors="coerce")
        out["Apartment_share"] = np.where(den > 0, num / den, np.nan)  # 0–1
    else:
        out["Apartment_share"] = np.nan

    # Gap ratio (residential): satellite(gf) / registry(base)
    out["Gap_ratio"] = out["_FA_gf_m2"] / out["_FA_base_m2"]

    # Metro flag
    out["Metro"] = out["Province"].isin(METRO_PROVINCES)

    # Romanized province name for plotting
    out["Province_roman"] = out["Province"].map(PROVINCE_ROMAN).fillna(out["Province"])

    return out


def loglog_regression(x: np.ndarray, y: np.ndarray) -> Tuple[float, float, float, float]:
    """
    OLS in log10-log10 space: log10(y) = a + b*log10(x)
    Returns: slope b, intercept a, r2, p_value
    """
    x = np.asarray(x, dtype=float)
    y = np.asarray(y, dtype=float)

    mask = np.isfinite(x) & np.isfinite(y) & (x > 0) & (y > 0)
    lx = np.log10(x[mask])
    ly = np.log10(y[mask])

    # Guard: regression needs at least two valid points.
    if lx.size < 2 or ly.size < 2:
        return np.nan, np.nan, np.nan, np.nan

    slope, intercept, r_value, p_value, _ = stats.linregress(lx, ly)
    r2 = r_value ** 2
    return slope, intercept, r2, p_value


def weighted_lorenz(values: np.ndarray, weights: np.ndarray) -> Tuple[np.ndarray, np.ndarray]:
    """
    Weighted Lorenz curve.
    Sort by values ascending, compute cumulative share of weights (x) and weighted values (y).
    Returns arrays (x, y), both starting at 0 and ending at 1.
    """
    v = np.asarray(values, dtype=float)
    w = np.asarray(weights, dtype=float)

    mask = np.isfinite(v) & np.isfinite(w) & (w > 0)
    v = v[mask]
    w = w[mask]

    if v.size == 0:
        return np.array([0.0, 1.0]), np.array([0.0, 1.0])

    order = np.argsort(v)
    v = v[order]
    w = w[order]

    cum_w = np.cumsum(w)
    cum_vw = np.cumsum(v * w)

    if cum_vw[-1] == 0:
        x = np.insert(cum_w / cum_w[-1], 0, 0.0)
        y = np.insert(np.zeros_like(cum_vw), 0, 0.0)
        y[-1] = 1.0
        return x, y

    x = np.insert(cum_w / cum_w[-1], 0, 0.0)
    y = np.insert(cum_vw / cum_vw[-1], 0, 0.0)
    return x, y


def gini_from_lorenz(x: np.ndarray, y: np.ndarray) -> float:
    """Gini coefficient from a Lorenz curve (x, y)."""
    integrate = getattr(np, "trapezoid", None)
    if integrate is None:
        integrate = np.trapz
    area = integrate(y, x)
    return max(0.0, min(1.0, 1.0 - 2.0 * area))


def compute_gini_metrics(df: pd.DataFrame, exclude_outlier: bool = True) -> Dict[str, float]:
    """
    Compute all gini coefficients used in Figure 3 and summary tables.
    """
    d = df.copy()
    if exclude_outlier:
        d = d[d["Sigungu"] != OUTLIER_SIGUNGU]

    # (a) population-weighted Lorenz for per-capita variables
    x_ms, y_ms = weighted_lorenz(d["MS_per_capita_t"], d["Population_2021"])
    g_ms = gini_from_lorenz(x_ms, y_ms)

    x_ec, y_ec = weighted_lorenz(d["EC_per_capita_tCO2"], d["Population_2021"])
    g_ec = gini_from_lorenz(x_ec, y_ec)

    x_fa, y_fa = weighted_lorenz(d["FA_per_capita_m2"], d["Population_2021"])
    g_fa = gini_from_lorenz(x_fa, y_fa)

    # (b) internal inequality by metro/non-metro
    d_m = d[d["Metro"]]
    d_n = d[~d["Metro"]]
    x_m, y_m = weighted_lorenz(d_m["MS_per_capita_t"], d_m["Population_2021"])
    g_m = gini_from_lorenz(x_m, y_m)
    x_n, y_n = weighted_lorenz(d_n["MS_per_capita_t"], d_n["Population_2021"])
    g_n = gini_from_lorenz(x_n, y_n)

    # (c) other denominators
    x_conc, y_conc = weighted_lorenz(d["Concrete_per_capita_t"], d["Population_2021"])
    g_conc = gini_from_lorenz(x_conc, y_conc)

    x_steel, y_steel = weighted_lorenz(d["Steel_per_capita_t"], d["Population_2021"])
    g_steel = gini_from_lorenz(x_steel, y_steel)

    # MS per area (kg/m²) weighted by floor area (each m² as a unit)
    x_int, y_int = weighted_lorenz(d["MS_intensity_kg_m2"], d["_FA_gf_m2"])
    g_int = gini_from_lorenz(x_int, y_int)

    return {
        "g_ms_cap": g_ms,
        "g_ec_cap": g_ec,
        "g_fa_cap": g_fa,
        "g_ms_cap_metro": g_m,
        "g_ms_cap_nonmetro": g_n,
        "g_concrete_cap": g_conc,
        "g_steel_cap": g_steel,
        "g_ms_intensity": g_int,
    }


# -----------------------------
# Plotting
# -----------------------------
def fig1_scaling(
    df: pd.DataFrame,
    outdir: str,
    exclude_outlier: bool = True,
    compiled_pdf: Optional[PdfPages] = None,
) -> Dict[str, float]:
    """
    Figure 1:
      (a) MS per capita vs Population (log-log)
      (b) EC per capita vs Population (log-log)
    """
    d = df.copy()
    if exclude_outlier:
        d = d[d["Sigungu"] != OUTLIER_SIGUNGU]

    x = d["Population_2021"].to_numpy(dtype=float) / 1000.0  # ×10^3

    beta_ms, a_ms, r2_ms, p_ms = loglog_regression(x, d["MS_per_capita_t"].to_numpy(dtype=float))
    beta_ec, a_ec, r2_ec, p_ec = loglog_regression(x, d["EC_per_capita_tCO2"].to_numpy(dtype=float))

    fig, axes = plt.subplots(1, 2, figsize=(11.5, 4.0), constrained_layout=True)

    for ax, ycol, title, beta, a, r2 in [
        (axes[0], "MS_per_capita_t", "(a) Material Stock per capita", beta_ms, a_ms, r2_ms),
        (axes[1], "EC_per_capita_tCO2", "(b) Embodied Carbon per capita", beta_ec, a_ec, r2_ec),
    ]:
        y = d[ycol].to_numpy(dtype=float)
        m = d["Metro"].to_numpy()
        valid = np.isfinite(x) & np.isfinite(y) & (x > 0) & (y > 0)
        ax.scatter(x[m & valid], y[m & valid], s=18, alpha=0.9, label="Metropolitan")
        ax.scatter(x[(~m) & valid], y[(~m) & valid], s=20, marker="^", alpha=0.9, label="Non-metropolitan")

        x_pos = x[np.isfinite(x) & (x > 0)]
        if x_pos.size > 0:
            ax.set_xscale("log")
            ax.set_xlim(x_pos.min() * 0.95, x_pos.max() * 1.05)

        if valid.any():
            ax.set_yscale("log")
            y_pos = y[valid]
            ax.set_ylim(y_pos.min() * 0.95, y_pos.max() * 1.05)

        fit_available = valid.sum() >= 2 and np.isfinite(beta) and np.isfinite(a)
        if fit_available:
            x_line = np.logspace(np.log10(x[valid].min()), np.log10(x[valid].max()), 200)
            y_line = 10 ** (a + beta * np.log10(x_line))
            ax.plot(x_line, y_line, linestyle="--", linewidth=1.0, color="black")
            fit_text = f"β = {beta:.2f}\n$r^2$ = {r2:.3f}"
        else:
            fit_text = "Insufficient positive data\nfor log-log fit"

        ax.set_xlabel("Population (×10³)")
        ax.set_ylabel("Material stock per capita (t/cap)" if ycol == "MS_per_capita_t" else "Embodied carbon per capita (t CO₂/cap)")
        ax.set_title(title)

        ax.text(
            0.96, 0.93,
            fit_text,
            transform=ax.transAxes,
            ha="right", va="top",
            bbox=dict(boxstyle="round,pad=0.25", facecolor="white", edgecolor="0.6"),
            fontsize=9,
        )
        ax.legend(loc="lower left", fontsize=8, frameon=True)

    save_figure(fig, outdir, "Figure1_scaling", compiled_pdf=compiled_pdf)
    plt.close(fig)

    return {"beta_ms": beta_ms, "r2_ms": r2_ms, "p_ms": p_ms, "beta_ec": beta_ec, "r2_ec": r2_ec, "p_ec": p_ec}


def fig2_apartment_correlations(
    df: pd.DataFrame,
    outdir: str,
    exclude_outlier: bool = True,
    compiled_pdf: Optional[PdfPages] = None,
) -> Dict[str, float]:
    """
    Figure 2:
      (a) Apartment share vs MS/cap (colored by log population)
      (b) Apartment share vs MS intensity (metro/non-metro)
      (c) Apartment share vs Steel/Concrete ratio (colored by EC/cap)
    """
    d = df.copy()
    if exclude_outlier:
        d = d[d["Sigungu"] != OUTLIER_SIGUNGU]

    x = (d["Apartment_share"].to_numpy(dtype=float) * 100.0)

    rho_ms, p_ms = stats.spearmanr(d["Apartment_share"], d["MS_per_capita_t"], nan_policy="omit")
    rho_int, p_int = stats.spearmanr(d["Apartment_share"], d["MS_intensity_kg_m2"], nan_policy="omit")
    rho_ratio, p_ratio = stats.spearmanr(d["Apartment_share"], d["Steel_Concrete_ratio"], nan_policy="omit")

    fig, axes = plt.subplots(1, 3, figsize=(13.0, 4.0), constrained_layout=True)

    # (a) colored by log population
    ax = axes[0]
    c = np.log10(d["Population_2021"].to_numpy(dtype=float))
    sc = ax.scatter(x, d["MS_per_capita_t"], c=c, s=22, alpha=0.9, cmap="viridis")
    cb = fig.colorbar(sc, ax=ax)
    cb.set_label("log Population")
    ax.set_title("(a) Apartment share vs MS/capita")
    ax.set_xlabel("Apartment share (%)")
    ax.set_ylabel("MS per capita (t/cap)")

    # quadratic trend (visual guide)
    mask = np.isfinite(x) & np.isfinite(d["MS_per_capita_t"].to_numpy(dtype=float))
    if mask.sum() >= 3:
        xx = np.linspace(0, 100, 200)
        coeff = np.polyfit(x[mask], d.loc[mask, "MS_per_capita_t"].to_numpy(dtype=float), deg=2)
        yy = np.polyval(coeff, xx)
        ax.plot(xx, yy, color="red", linewidth=1.2)

    ax.text(
        0.96, 0.93, f"ρ = {rho_ms:.3f}{p_to_stars(p_ms)}",
        transform=ax.transAxes, ha="right", va="top",
        bbox=dict(boxstyle="round,pad=0.25", facecolor="white", edgecolor="0.6"),
        fontsize=9
    )

    # (b) MS intensity, metro vs non-metro
    ax = axes[1]
    m = d["Metro"].to_numpy()
    ax.scatter(x[m], d.loc[m, "MS_intensity_kg_m2"], s=18, alpha=0.9, label="Metropolitan")
    ax.scatter(x[~m], d.loc[~m, "MS_intensity_kg_m2"], s=20, marker="^", alpha=0.9, label="Non-metropolitan")
    ax.set_title("(b) Apartment share vs MS intensity")
    ax.set_xlabel("Apartment share (%)")
    ax.set_ylabel("MS intensity (kg/m²)")
    ax.legend(loc="lower left", fontsize=8, frameon=True)
    ax.text(
        0.96, 0.93, f"ρ = {rho_int:.3f}{p_to_stars(p_int)}",
        transform=ax.transAxes, ha="right", va="top",
        bbox=dict(boxstyle="round,pad=0.25", facecolor="white", edgecolor="0.6"),
        fontsize=9
    )

    # (c) ratio, colored by EC per cap
    ax = axes[2]
    c = d["EC_per_capita_tCO2"].to_numpy(dtype=float)
    sc = ax.scatter(x, d["Steel_Concrete_ratio"] * 100.0, c=c, s=22, alpha=0.9, cmap="plasma")
    cb = fig.colorbar(sc, ax=ax)
    cb.set_label("Carbon per capita (ton)")
    ax.set_title("(c) Apartment share vs Steel/Concrete")
    ax.set_xlabel("Apartment share (%)")
    ax.set_ylabel("Steel / Concrete mass ratio (%)")
    ax.text(
        0.96, 0.93, f"ρ = {rho_ratio:.3f}{p_to_stars(p_ratio)}",
        transform=ax.transAxes, ha="right", va="top",
        bbox=dict(boxstyle="round,pad=0.25", facecolor="white", edgecolor="0.6"),
        fontsize=9
    )

    save_figure(fig, outdir, "Figure2_apartment_correlations", compiled_pdf=compiled_pdf)
    plt.close(fig)

    rho_ec, p_ec = stats.spearmanr(d["Apartment_share"], d["EC_per_capita_tCO2"], nan_policy="omit")
    return {
        "rho_ms": rho_ms, "p_ms": p_ms,
        "rho_ec": rho_ec, "p_ec": p_ec,
        "rho_intensity": rho_int, "p_intensity": p_int,
        "rho_ratio": rho_ratio, "p_ratio": p_ratio,
    }


def fig3_lorenz(
    df: pd.DataFrame,
    outdir: str,
    exclude_outlier: bool = True,
    compiled_pdf: Optional[PdfPages] = None,
) -> Dict[str, float]:
    """
    Figure 3:
      (a) Per capita distribution: MS/cap, EC/cap, Floor area/cap
      (b) Metro vs non-metro: MS/cap
      (c) By type/denominator: concrete/cap, steel/cap, MS per area
    """
    d = df.copy()
    if exclude_outlier:
        d = d[d["Sigungu"] != OUTLIER_SIGUNGU]

    g = compute_gini_metrics(df, exclude_outlier=exclude_outlier)

    # Build Lorenz curves for plotting
    x_ms, y_ms = weighted_lorenz(d["MS_per_capita_t"], d["Population_2021"])
    x_ec, y_ec = weighted_lorenz(d["EC_per_capita_tCO2"], d["Population_2021"])
    x_fa, y_fa = weighted_lorenz(d["FA_per_capita_m2"], d["Population_2021"])

    d_m = d[d["Metro"]]
    d_n = d[~d["Metro"]]
    x_m, y_m = weighted_lorenz(d_m["MS_per_capita_t"], d_m["Population_2021"])
    x_n, y_n = weighted_lorenz(d_n["MS_per_capita_t"], d_n["Population_2021"])

    x_conc, y_conc = weighted_lorenz(d["Concrete_per_capita_t"], d["Population_2021"])
    x_steel, y_steel = weighted_lorenz(d["Steel_per_capita_t"], d["Population_2021"])
    x_int, y_int = weighted_lorenz(d["MS_intensity_kg_m2"], d["_FA_gf_m2"])

    fig, axes = plt.subplots(1, 3, figsize=(13.0, 4.0), constrained_layout=True)

    # Panel (a)
    ax = axes[0]
    ax.plot([0, 1], [0, 1], linestyle="--", color="0.5", linewidth=1.0, label="Perfect equality")
    ax.plot(x_ms, y_ms, label=f"MS per capita (G = {g['g_ms_cap']:.3f})")
    ax.plot(x_ec, y_ec, label=f"EC per capita (G = {g['g_ec_cap']:.3f})")
    ax.plot(x_fa, y_fa, label=f"Floor area per capita (G = {g['g_fa_cap']:.3f})")
    ax.set_title("(a) Per capita distribution")
    ax.set_xlabel("Cumulative share of population")
    ax.set_ylabel("Cumulative share of stock")
    ax.legend(loc="upper left", fontsize=8, frameon=True)

    # Panel (b)
    ax = axes[1]
    ax.plot([0, 1], [0, 1], linestyle="--", color="0.5", linewidth=1.0)
    ax.plot(x_ms, y_ms, label=f"National (G = {g['g_ms_cap']:.3f})")
    ax.plot(x_m, y_m, label=f"MS/cap (Metropolitan) (G = {g['g_ms_cap_metro']:.3f})")
    ax.plot(x_n, y_n, label=f"MS/cap (Nonmetropolitan) (G = {g['g_ms_cap_nonmetro']:.3f})")
    ax.set_title("(b) Metropolitan vs Non-metropolitan")
    ax.set_xlabel("Cumulative share of population")
    ax.set_ylabel("Cumulative share of material stock")
    ax.legend(loc="upper left", fontsize=8, frameon=True)

    # Panel (c)
    ax = axes[2]
    ax.plot([0, 1], [0, 1], linestyle="--", color="0.5", linewidth=1.0, label="Perfect equality")
    ax.plot(x_conc, y_conc, label=f"Concrete per capita (G = {g['g_concrete_cap']:.3f})")
    ax.plot(x_steel, y_steel, label=f"Steel per capita (G = {g['g_steel_cap']:.3f})")
    ax.plot(x_int, y_int, label=f"MS per floor area (G = {g['g_ms_intensity']:.3f})")
    ax.set_title("(c) By material type and denominator")
    ax.set_xlabel("Cumulative share of denominator")
    ax.set_ylabel("Cumulative share of material stock")
    ax.legend(loc="upper left", fontsize=8, frameon=True)

    save_figure(fig, outdir, "Figure3_lorenz", compiled_pdf=compiled_pdf)
    plt.close(fig)

    return g


def fig4_quintiles(
    df: pd.DataFrame,
    outdir: str,
    exclude_outlier: bool = True,
    compiled_pdf: Optional[PdfPages] = None,
) -> None:
    """
    Figure 4: population quintiles
      (a) MS per capita
      (b) Apartment share
      (c) MS intensity
    Error bars show IQR (Q1–Q3) around the median.
    """
    d = df.copy()
    if exclude_outlier:
        d = d[d["Sigungu"] != OUTLIER_SIGUNGU]

    d = d.copy()
    d["Pop_quintile"] = pd.qcut(d["Population_2021"], 5, labels=["Q1", "Q2", "Q3", "Q4", "Q5"])

    def med_iqr(series: pd.Series) -> Tuple[np.ndarray, np.ndarray, np.ndarray]:
        g = series.groupby(d["Pop_quintile"], observed=False)
        med = g.median()
        q1 = g.quantile(0.25)
        q3 = g.quantile(0.75)
        return med.to_numpy(), q1.to_numpy(), q3.to_numpy()

    ms_med, ms_q1, ms_q3 = med_iqr(d["MS_per_capita_t"])
    ap_med, ap_q1, ap_q3 = med_iqr(d["Apartment_share"] * 100.0)
    mi_med, mi_q1, mi_q3 = med_iqr(d["MS_intensity_kg_m2"])

    labels = ["Q1\n(lowest)", "Q2", "Q3", "Q4", "Q5\n(highest)"]
    x = np.arange(5)

    fig, axes = plt.subplots(1, 3, figsize=(13.0, 4.0), constrained_layout=True)

    # (a)
    ax = axes[0]
    yerr = np.vstack([ms_med - ms_q1, ms_q3 - ms_med])
    ax.bar(x, ms_med, yerr=yerr, capsize=3)
    ax.set_xticks(x, labels)
    ax.set_ylabel("MS per capita (t/cap)")
    ax.set_xlabel("Population quintile")
    ax.set_title("(a) Material Stock per capita")

    # (b)
    ax = axes[1]
    yerr = np.vstack([ap_med - ap_q1, ap_q3 - ap_med])
    ax.bar(x, ap_med, yerr=yerr, capsize=3)
    ax.set_xticks(x, labels)
    ax.set_ylabel("Apartment share (%)")
    ax.set_xlabel("Population quintile")
    ax.set_title("(b) Apartment share")

    # (c)
    ax = axes[2]
    yerr = np.vstack([mi_med - mi_q1, mi_q3 - mi_med])
    ax.bar(x, mi_med, yerr=yerr, capsize=3)
    ax.set_xticks(x, labels)
    ax.set_ylabel("MS intensity (kg/m²)")
    ax.set_xlabel("Population quintile")
    ax.set_title("(c) MS intensity per floor area")

    save_figure(fig, outdir, "Figure4_quintiles", compiled_pdf=compiled_pdf)
    plt.close(fig)


def fig5_gap_analysis(
    df: pd.DataFrame,
    outdir: str,
    exclude_outlier: bool = True,
    compiled_pdf: Optional[PdfPages] = None,
) -> Dict[str, float]:
    """
    Figure 5:
      (a) Province-level median gap ratio (horizontal bars)
      (b) Gap ratio vs Apartment share scatter
    """
    d = df.copy()
    if exclude_outlier:
        d = d[d["Sigungu"] != OUTLIER_SIGUNGU]

    prov = (
        d.groupby(["Province", "Province_roman"], as_index=False)["Gap_ratio"]
        .median()
        .sort_values("Gap_ratio", ascending=False)
    )
    prov["Metro_province"] = prov["Province"].isin(METRO_PROVINCES)

    rho, p = stats.spearmanr(d["Apartment_share"], d["Gap_ratio"], nan_policy="omit")

    fig, axes = plt.subplots(1, 2, figsize=(12.0, 4.0), constrained_layout=True)

    # (a) barh
    ax = axes[0]
    colors = np.where(prov["Metro_province"], "C0", "C3")  # metro / non-metro
    ax.barh(prov["Province_roman"], prov["Gap_ratio"], color=colors)
    ax.axvline(1.0, linestyle="--", color="0.5", linewidth=1.0)
    ax.invert_yaxis()
    ax.set_title("(a) Gap ratio by Province")
    ax.set_xlabel("Satellite / Statistics area ratio (median)")
    ax.legend(handles=[
        plt.Line2D([0], [0], color="C0", lw=6, label="Metropolitan"),
        plt.Line2D([0], [0], color="C3", lw=6, label="Non-metropolitan"),
    ], loc="lower right", fontsize=8, frameon=True)

    # (b) scatter
    ax = axes[1]
    x = d["Apartment_share"] * 100.0
    m = d["Metro"].to_numpy()
    ax.scatter(x[m], d.loc[m, "Gap_ratio"], s=18, alpha=0.9, label="Metropolitan")
    ax.scatter(x[~m], d.loc[~m, "Gap_ratio"], s=20, marker="^", alpha=0.9, label="Non-metropolitan")
    ax.axhline(1.0, linestyle="--", color="0.5", linewidth=1.0)
    ax.set_title("(b) Gap ratio vs Apartment share")
    ax.set_xlabel("Apartment share (%)")
    ax.set_ylabel("Satellite / Statistics area ratio")
    ax.legend(loc="upper center", fontsize=8, frameon=True)

    ax.text(
        0.96, 0.93, f"ρ = {rho:.3f}{p_to_stars(p)}",
        transform=ax.transAxes, ha="right", va="top",
        bbox=dict(boxstyle="round,pad=0.25", facecolor="white", edgecolor="0.6"),
        fontsize=9
    )

    save_figure(fig, outdir, "Figure5_gap_analysis", compiled_pdf=compiled_pdf)
    plt.close(fig)

    return {"rho_gap": rho, "p_gap": p}


# -----------------------------
# Summary tables
# -----------------------------
def write_summary_tables(df: pd.DataFrame, outdir: str, exclude_outlier: bool = True) -> str:
    """Write an Excel with descriptive statistics used in the manuscript."""
    d_all = df.copy()
    d = d_all.copy()
    if exclude_outlier:
        d = d[d["Sigungu"] != OUTLIER_SIGUNGU]

    # National totals (include all rows; outlier negligible)
    nat = pd.DataFrame([{
        "Population_total": d_all["Population_2021"].sum(),
        "N_buildings_total": d_all["N_Building"].sum() if "N_Building" in d_all.columns else np.nan,
        "Residential_floor_area_m2": d_all["_FA_gf_m2"].sum(),
        "Concrete_kg": d_all["Concrete_kg"].sum(),
        "Steel_kg": d_all["Steel_kg"].sum(),
        "MS_total_kg": d_all["MS_total_kg"].sum(),
        "EC_total_kgCO2": d_all["EC_total_kgCO2"].sum(),
        "MS_per_capita_t": d_all["MS_total_kg"].sum() / d_all["Population_2021"].sum() / 1000.0,
        "EC_per_capita_tCO2": d_all["EC_total_kgCO2"].sum() / d_all["Population_2021"].sum() / 1000.0,
        "MS_intensity_kg_m2": d_all["MS_total_kg"].sum() / d_all["_FA_gf_m2"].sum(),
    }])

    # Quintiles (median + IQR)
    d_q = d.copy()
    d_q["Pop_quintile"] = pd.qcut(d_q["Population_2021"], 5, labels=["Q1", "Q2", "Q3", "Q4", "Q5"])

    def group_median_iqr(df_in: pd.DataFrame, col: str) -> pd.DataFrame:
        g = df_in.groupby("Pop_quintile", observed=False)[col]
        return pd.DataFrame({
            "median": g.median(),
            "q1": g.quantile(0.25),
            "q3": g.quantile(0.75),
        })

    quint = pd.concat({
        "MS_per_capita_t": group_median_iqr(d_q, "MS_per_capita_t"),
        "Apartment_share": group_median_iqr(d_q, "Apartment_share"),
        "MS_intensity_kg_m2": group_median_iqr(d_q, "MS_intensity_kg_m2"),
    }, axis=0)

    # Province-level gap (median)
    prov_gap = (
        d.groupby(["Province", "Province_roman"], as_index=False)["Gap_ratio"]
        .median()
        .sort_values("Gap_ratio", ascending=False)
        .rename(columns={"Gap_ratio": "Gap_ratio_median"})
    )

    # Key metrics
    x = d["Population_2021"].to_numpy(dtype=float) / 1000.0
    beta_ms, _, r2_ms, p_ms = loglog_regression(x, d["MS_per_capita_t"].to_numpy(dtype=float))
    beta_ec, _, r2_ec, p_ec = loglog_regression(x, d["EC_per_capita_tCO2"].to_numpy(dtype=float))

    rho_ms, p_rho_ms = stats.spearmanr(d["Apartment_share"], d["MS_per_capita_t"], nan_policy="omit")
    rho_ec, p_rho_ec = stats.spearmanr(d["Apartment_share"], d["EC_per_capita_tCO2"], nan_policy="omit")
    rho_int, p_rho_int = stats.spearmanr(d["Apartment_share"], d["MS_intensity_kg_m2"], nan_policy="omit")
    rho_ratio, p_rho_ratio = stats.spearmanr(d["Apartment_share"], d["Steel_Concrete_ratio"], nan_policy="omit")
    rho_gap, p_rho_gap = stats.spearmanr(d["Apartment_share"], d["Gap_ratio"], nan_policy="omit")

    g = compute_gini_metrics(df, exclude_outlier=exclude_outlier)

    key = pd.DataFrame([{
        "beta_MS_per_capita_vs_pop": beta_ms,
        "p_beta_MS_per_capita_vs_pop": p_ms,
        "r2_MS_per_capita_vs_pop": r2_ms,
        "beta_EC_per_capita_vs_pop": beta_ec,
        "p_beta_EC_per_capita_vs_pop": p_ec,
        "r2_EC_per_capita_vs_pop": r2_ec,
        "rho_apartment_vs_MS_per_capita": rho_ms,
        "p_rho_apartment_vs_MS_per_capita": p_rho_ms,
        "rho_apartment_vs_EC_per_capita": rho_ec,
        "p_rho_apartment_vs_EC_per_capita": p_rho_ec,
        "rho_apartment_vs_MS_intensity": rho_int,
        "p_rho_apartment_vs_MS_intensity": p_rho_int,
        "rho_apartment_vs_SteelConcrete_ratio": rho_ratio,
        "p_rho_apartment_vs_SteelConcrete_ratio": p_rho_ratio,
        "rho_apartment_vs_gap_ratio": rho_gap,
        "p_rho_apartment_vs_gap_ratio": p_rho_gap,
        **g,
    }])

    out_path = os.path.join(outdir, "Results_summary_tables.xlsx")
    with pd.ExcelWriter(out_path, engine="openpyxl") as writer:
        nat.to_excel(writer, sheet_name="National_totals", index=False)
        quint.to_excel(writer, sheet_name="Population_quintiles")
        prov_gap.to_excel(writer, sheet_name="Province_gap_median", index=False)
        key.to_excel(writer, sheet_name="Key_metrics", index=False)

    return out_path


def compiled_pdf_path(outdir: str) -> str:
    return os.path.join(outdir, "ResidentialStock_Figures_compiled.pdf")


def apply_ec_policy(df: pd.DataFrame, ignore_ec: bool) -> pd.DataFrame:
    """Apply EC validation or force-zero behavior and return a validated copy."""
    out = df.copy()
    if ignore_ec:
        out["EC_Concrete_gf"] = 0.0
        out["EC_Steel_gf"] = 0.0
        return out

    required_ec_cols = ("EC_Concrete_gf", "EC_Steel_gf")
    missing_ec = [c for c in required_ec_cols if c not in out.columns]
    if missing_ec:
        raise ValueError(
            f"Missing EC column(s): {missing_ec}. "
            "Use a stock file with EC outputs, or run with --ignore-ec for EC-free plotting."
        )

    ec_total = (
        pd.to_numeric(out["EC_Concrete_gf"], errors="coerce").fillna(0.0)
        + pd.to_numeric(out["EC_Steel_gf"], errors="coerce").fillna(0.0)
    )
    if int((ec_total > 0).sum()) == 0:
        raise ValueError(
            "EC columns contain no positive values (all zero/NA). "
            "This usually means EC was not computed in the MI/EC pipeline (e.g., CALC_EC=FALSE). "
            "Rebuild data with EC enabled, or run this script with --ignore-ec."
        )
    return out


def build_mean_mode_dataframe(df_raw: pd.DataFrame, ignore_ec: bool) -> Tuple[Optional[pd.DataFrame], Dict[str, str], Sequence[str]]:
    """
    Build a dataframe where base stock/EC columns are replaced by mean-based columns.
    Returns (df_or_none, selected_source_map, missing_targets).
    """
    out = df_raw.copy()
    selected: Dict[str, str] = {}
    missing: list[str] = []

    required_targets = ["Concrete_gf", "Steel_gf"]
    if not ignore_ec:
        required_targets.extend(["EC_Concrete_gf", "EC_Steel_gf"])

    for target in required_targets:
        src = pick_optional_existing(out, MEAN_COLUMN_CANDIDATES[target])
        if src is None:
            missing.append(target)
            continue
        selected[target] = src
        out[target] = pd.to_numeric(out[src], errors="coerce")

    if missing:
        return None, selected, missing

    # In --ignore-ec mode, map EC mean columns too if present (not required).
    if ignore_ec:
        for target in ("EC_Concrete_gf", "EC_Steel_gf"):
            src = pick_optional_existing(out, MEAN_COLUMN_CANDIDATES[target])
            if src is not None:
                selected[target] = src
                out[target] = pd.to_numeric(out[src], errors="coerce")

    return out, selected, []


def export_residential_only_table(df: pd.DataFrame, outdir: str) -> None:
    keep_cols = [
        "SIG_CD_GRDP", "Province", "Sigungu", "Population_2021",
        "ResidNetArea_base", "ResidNetArea_base_over", "ResidNetArea_gf", "ResidNetArea_gf_over",
        "Concrete_gf", "Steel_gf", "EC_Concrete_gf", "EC_Steel_gf",
        "Area_gf_MF.WL.high", "Area_gf_MF.WL.low", "Area_gf_MF.PC.low", "Area_gf_SF.WL.low",
        "MS_total_kg", "EC_total_kgCO2",
        "MS_per_capita_t", "EC_per_capita_tCO2",
        "MS_intensity_kg_m2", "FA_per_capita_m2",
        "Apartment_share", "Steel_Concrete_ratio", "Gap_ratio",
        "Metro", "Province_roman",
    ]
    keep_cols = [c for c in keep_cols if c in df.columns]
    df[keep_cols].copy().to_excel(os.path.join(outdir, "Residential_only_used_data.xlsx"), index=False)


def run_figure_pipeline(
    df_raw: pd.DataFrame,
    outdir: str,
    exclude_outlier: bool,
    ignore_ec: bool,
) -> None:
    ensure_outdir(outdir)
    df_valid = apply_ec_policy(df_raw, ignore_ec=ignore_ec)
    df = add_derived_metrics(df_valid)
    export_residential_only_table(df, outdir)

    compiled_path = compiled_pdf_path(outdir)
    with PdfPages(compiled_path) as compiled_pdf:
        fig1_scaling(df, outdir, exclude_outlier=exclude_outlier, compiled_pdf=compiled_pdf)
        fig2_apartment_correlations(df, outdir, exclude_outlier=exclude_outlier, compiled_pdf=compiled_pdf)
        fig3_lorenz(df, outdir, exclude_outlier=exclude_outlier, compiled_pdf=compiled_pdf)
        fig4_quintiles(df, outdir, exclude_outlier=exclude_outlier, compiled_pdf=compiled_pdf)
        fig5_gap_analysis(df, outdir, exclude_outlier=exclude_outlier, compiled_pdf=compiled_pdf)

    write_summary_tables(df, outdir, exclude_outlier=exclude_outlier)


# -----------------------------
# Main
# -----------------------------
def main() -> None:
    parser = argparse.ArgumentParser(description="Generate manuscript figures (residential stock only) from StockSocialData_Korea excel.")
    excel_group = parser.add_mutually_exclusive_group()
    excel_group.add_argument(
        "--excel",
        default=DEFAULT_EXCEL_PATH,
        help=f"Path to input Excel file (default: {DEFAULT_EXCEL_PATH})",
    )
    excel_group.add_argument(
        "--use-former",
        action="store_true",
        help=f"Use fixed path: {BUILDING_STOCK_EXCEL_PATH}",
    )
    parser.add_argument("--sheet", default=None, help="Excel sheet name (default: first sheet)")
    parser.add_argument("--outdir", default="figures", help="Base output directory (results saved in a run_YYYYMMDD_HHMMSS subfolder)")
    parser.add_argument("--include-outlier", action="store_true", help="Include 군위군 in all analyses (not recommended)")
    parser.add_argument(
        "--ignore-ec",
        action="store_true",
        help="Ignore EC for this run by forcing EC_Concrete_gf and EC_Steel_gf to 0.",
    )
    args = parser.parse_args()

    outdir = create_run_outdir(args.outdir)
    exclude_outlier = not args.include_outlier
    excel_path = BUILDING_STOCK_EXCEL_PATH if args.use_former else args.excel

    # Load excel
    if not os.path.exists(excel_path):
        raise FileNotFoundError(f"Excel file not found: {excel_path}")
    xls = pd.ExcelFile(excel_path)
    sheet = args.sheet if args.sheet else xls.sheet_names[0]
    df_raw = pd.read_excel(excel_path, sheet_name=sheet)

    # Global plotting style (simple, journal-friendly)
    plt.rcParams.update({
        "font.size": 9,
        "axes.titlesize": 10,
        "axes.labelsize": 9,
        "legend.fontsize": 8,
        "xtick.labelsize": 8,
        "ytick.labelsize": 8,
    })

    # 1) Existing (pred-based) outputs: unchanged path/layout
    run_figure_pipeline(
        df_raw=df_raw,
        outdir=outdir,
        exclude_outlier=exclude_outlier,
        ignore_ec=args.ignore_ec,
    )
    print(f"[done] Default output generated: {os.path.abspath(outdir)}")

    # 2) Mean-based outputs (if mean columns exist)
    mean_df_raw, mean_map, mean_missing = build_mean_mode_dataframe(
        df_raw=df_raw,
        ignore_ec=args.ignore_ec,
    )
    if mean_df_raw is None:
        print(
            "[skip] Mean-based output not generated. Missing mean columns for: "
            + ", ".join(mean_missing)
        )
    else:
        mean_outdir = ensure_outdir(os.path.join(outdir, "mean_based"))
        mean_map_txt = ", ".join([f"{k}<-{v}" for k, v in mean_map.items()])
        if args.ignore_ec:
            print("[info] --ignore-ec enabled: EC columns set to 0 for both default and mean-based runs.")
        print(f"[info] Mean-based source columns: {mean_map_txt}")
        run_figure_pipeline(
            df_raw=mean_df_raw,
            outdir=mean_outdir,
            exclude_outlier=exclude_outlier,
            ignore_ec=args.ignore_ec,
        )
        print(f"[done] Mean-based output generated: {os.path.abspath(mean_outdir)}")

    print(f"Done. Outputs saved under: {os.path.abspath(outdir)}")


if __name__ == "__main__":
    main()
