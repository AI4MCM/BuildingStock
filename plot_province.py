#!/usr/bin/env python3
"""Map residential material stock or embodied carbon by province.

python plot_province.py ../03_zenodo_v458 --out ../maps
python plot_province.py ../03_zenodo_v458 --region Sejong --variable carbon --out ../maps
"""

import argparse
from pathlib import Path
import matplotlib
matplotlib.use("Agg")
from matplotlib import pyplot as plt
from matplotlib.colors import LogNorm
from matplotlib.ticker import LogFormatterSciNotation
import numpy as np
import geopandas as gpd

FIELDS = {
    "stock": ("Stock_GF_Resid", "Residential material stock", "t", "viridis"),
    "carbon": ("EC_GF_Resid", "Residential embodied carbon (A1–A3)", "t CO₂e", "magma"),
}


def plot_province(path, out, variable):
    column, title, unit, cmap = FIELDS[variable]
    name = path.stem.split("_")[0]
    if "_buildingSHP_MARTinfo_" in path.stem:
        column += "_pred"
    buildings = gpd.read_file(path, engine="pyogrio", columns=[column], where=f'"{column}" > 0')
    if buildings.crs is None or buildings.crs.to_epsg() != 5179:
        raise ValueError(f"{path.name}: expected EPSG:5179")
    use = buildings.geometry.notna() & ~buildings.geometry.is_empty
    if not use.any():
        raise ValueError(f"No positive values with geometries in {path.name}")
    # Assign each footprint to a 300 m cell by the centre of its bounding box.
    bounds = buildings.geometry[use].bounds.to_numpy()
    x, y = np.floor((bounds[:, :2] + bounds[:, 2:]) / 600).T.astype(int)
    tonnes = buildings.loc[use, column].to_numpy() / 1000
    grid = np.zeros((y.max() - y.min() + 1, x.max() - x.min() + 1))
    np.add.at(grid, (y - y.min(), x - x.min()), tonnes)
    fig, ax = plt.subplots(figsize=(8, 8), layout="constrained")
    fig.get_layout_engine().set(w_pad=0.23, h_pad=0.23)
    im = ax.imshow(np.ma.masked_less_equal(grid, 0), origin="lower", cmap=cmap,
                   norm=LogNorm(), interpolation="nearest")
    ax.set_axis_off()
    ax.set_title(name, fontsize=20, weight="bold", pad=12)
    cb = fig.colorbar(im, ax=ax, orientation="horizontal", shrink=0.77,
                      pad=0.035, aspect=38, format=LogFormatterSciNotation())
    cb.set_label(f"{title}  ·  {unit} per 300 m cell", fontsize=11)
    target = out / f"{name}_{variable}.png"
    if target.exists():
        raise FileExistsError(target)
    fig.savefig(target, dpi=200, facecolor="white")
    plt.close(fig)
    print(target)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("input", type=Path, help="One GPKG or a directory of regional GPKGs")
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--region", help="Province name as used in the filename")
    parser.add_argument("--variable", choices=FIELDS, default="stock")
    args = parser.parse_args()
    files = [args.input] if args.input.is_file() else sorted(
        p for p in args.input.glob("*.gpkg")
        if "_residential_stock_EC_" in p.stem or "_buildingSHP_MARTinfo_v4_5_8" in p.stem)
    if args.region:
        files = [p for p in files if p.name.startswith(args.region + "_")]
    if not files:
        parser.error("No matching building GeoPackage")
    args.out.mkdir(parents=True, exist_ok=True)
    for file in files:
        plot_province(file, args.out, args.variable)
