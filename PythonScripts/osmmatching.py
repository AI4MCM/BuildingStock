import numpy as np
import pyvista as pv
import rasterio
import os

from matplotlib.colors import LinearSegmentedColormap

from rasterio.warp import (
    calculate_default_transform,
    reproject,
    Resampling,
)
from rasterio.transform import xy
import contextily as ctx
import matplotlib.pyplot as plt


from rasterio.warp import transform as rio_transform, transform_bounds as rio_transform_bounds

from tqdm import tqdm
from multiprocessing import Pool, cpu_count

SUMMARY_PROVINCES = ["Busan", "Chungbuk", "Chungnam", "Daegu", "Daejeon", "Gangwon", "Gwangju", "Gyeongbuk", "Gyeonggi", "Gyeongnam", "Incheon", "Jeju", "Jeonbuk", "Jeonnam", "Sejong", "Seoul", "Ulsan"]

natural_cmap = plt.get_cmap("turbo", 256)

def process_region(region_name, stock_type):
    """
    Reprojects a single province TIFF and returns bar mesh, bounds, and height values.
    No plotting is done — visualization is handled in the main process.
    """
    path_MART_GIS  = "/Users/parkseongjun/stock3d_plot/stock_2May2025_unet_pinn_v4/"
    raster_src     = f"{path_MART_GIS}{region_name}_{stock_type}_Stock_Resid_Concrete.tif"
    extrude_factor = 1
    dst_crs        = "EPSG:3857"

    # Reproject
    with rasterio.open(raster_src) as src:
        src_crs = src.crs
        transform_3857, w, h = calculate_default_transform(
            src_crs, dst_crs,
            src.width, src.height,
            *src.bounds
        )
        data_3857 = np.empty((h, w), dtype=src.meta["dtype"])
        reproject(
            source       = rasterio.band(src, 1),
            destination  = data_3857,
            src_transform= src.transform,
            src_crs      = src_crs,
            dst_transform= transform_3857,
            dst_crs      = dst_crs,
            resampling   = Resampling.bilinear,
        )

    # === Outlier clipping: always applied to specific provinces due to inconsistent filenames for GF ===
    if region_name in {"Busan", "Daejeon", "Gyeonggi","Seoul", 'Chungnam','Daegu','Jeju','Chungbuk'}:
        nonzero_vals = data_3857[data_3857 > 0]
        if nonzero_vals.size:
            clip_val = np.percentile(nonzero_vals, 99.5)  # top 0.5% cut
            original_max = nonzero_vals.max()
            data_3857[data_3857 > clip_val] = clip_val
            # print(f"[{region_name}] clipped max: {clip_val:.2f}")  # Suppressed as per instructions

    # Convert to voxel data
    data_3857 = np.clip(data_3857, 0, None) / 1e4
    # NOTE: if needed, voxel density can be downsampled:
    # rows, cols = rows[::2], cols[::2]
    rows, cols = np.where(data_3857 > 0)
    if rows.size == 0:
        return None, None, None   # Skip region if it has no data

    xs, ys  = xy(transform_3857, rows, cols, offset="center")
    heights = data_3857[rows, cols] * extrude_factor
    if region_name == "Busan":
        heights *= 0.15
    elif region_name == "Chungbuk":
        heights *= 0.3
    dx      = transform_3857.a
    dy      = -transform_3857.e

    # bar mesh
    # Build each bar as a Box, attach per‑cell height scalar, then merge
    bars = []
    for xk, yk, hk in zip(xs, ys, heights):
        box = pv.Box(bounds=(
            xk - dx/2, xk + dx/2,
            yk - dy/2, yk + dy/2,
            0, hk
        ))
        # 6 faces per box → same height value for all its cells
        clipped_h = np.clip(hk, 0, 10000)
        box.cell_data["height"] = np.full(box.n_cells, clipped_h, dtype=float)
        bars.append(box)

    # After merging, scalars remain properly aligned
    bars_mesh = pv.merge(bars, merge_points=False)

    # bounds (xmin, xmax, ymin, ymax)
    west, north = transform_3857 * (0,  0)
    east, south = transform_3857 * (w,  h)
    bounds = (west, east, south, north)  # xmin,xmax,ymin,ymax

    return bars_mesh, heights, bounds


def plot_single_province(region_name, mesh, heights, bounds, stock_type):
    vmin = 0
    vmax = 10000
    # print(f"[{region_name}] color max: {vmax:.2f}")  # Suppressed as per instructions
    # cell_data["height"] already populated inside process_region
    mesh.set_active_scalars("height")

    # basemap
    tile_provider = ctx.providers.CartoDB.Positron
    zoom = 12  # High zoom for detailed local map
    minx, maxx, miny, maxy = bounds
    img, ext = ctx.bounds2img(
        minx, miny, maxx, maxy,
        ll=False,
        zoom=zoom,
        source=tile_provider
    )
    texture = pv.numpy_to_texture(img)
    xmin, xmax, ymin, ymax = ext
    map_plane = pv.Plane(
        center       = ((xmin+xmax)/2, (ymin+ymax)/2, 0),
        direction    = (0, 0, 1),
        i_size       = (xmax - xmin),
        j_size       = (ymax - ymin),
        i_resolution = 1,
        j_resolution = 1
    )

    # plot
    plotter = pv.Plotter(off_screen=True)
    plotter.add_mesh(map_plane, texture=texture)
    plotter.add_mesh(
        mesh,
        scalars="height",
        cmap="turbo",  
        clim=[vmin, vmax],
        opacity=1.0,
        lighting=True,
        smooth_shading=False,
        preference='cell',
        show_scalar_bar=False
    )
    # Color bar settings
    plotter.add_scalar_bar(
        title="height",
        title_font_size=14,
        label_font_size=12,
        n_labels=3,
        shadow=False,
        interactive=False,
        vertical=False,               # Display horizontally
        position_x=0.3,               # More centered
        position_y=0.02,              # Y position ratio (bottom)
        width=0.4,                   # Shorter width
        height=0.05                  # Vertical height
    )
    plotter.render()  # Force rendering
    # Force-add color bar for HTML export
    plotter.add_scalar_bar(
        title="height",
        title_font_size=14,
        label_font_size=12,
        n_labels=3,
        shadow=False,
        interactive=False,
        vertical=False,
        position_x=0.3,
        position_y=0.02,
        width=0.4,
        height=0.05
    )
    # output
    output_dir = f"/Users/parkseongjun/stock3d_plot/output/region/{region_name}"
    os.makedirs(output_dir, exist_ok=True)
    plotter.export_html(f"{output_dir}/voxel_map_{region_name}_{stock_type}.html")
    plotter.screenshot(f"{output_dir}/voxel_map_{region_name}_{stock_type}.png", window_size=[3840, 2160])

    # Export rotating GIF with fixed camera position
    plotter.open_gif(f"{output_dir}/voxel_spin_{region_name}_{stock_type}.gif")
    n_frames = 60
    for _ in range(n_frames):
        plotter.camera.azimuth += 6  # Rotate 6 degrees per frame
        plotter.render()
        plotter.write_frame()
    plotter.close()

    # print(f"[{region_name}] {stock_type} saved")  # Suppressed as per instructions


def process_and_plot(args):
    region_name, stock_type = args
    mesh, h_arr, bnd = process_region(region_name, stock_type)
    if mesh is not None:
        plot_single_province(region_name, mesh, h_arr, bnd, stock_type)

def run_for_type(stock_type):
    print(f"\n========== START: {stock_type} ==========")
    args_list = [(prov, stock_type) for prov in SUMMARY_PROVINCES]
    with Pool(processes=os.cpu_count()) as pool:
        list(tqdm(pool.imap_unordered(process_and_plot, args_list),
                  total=len(SUMMARY_PROVINCES),
                  desc=f"Processing Provinces ({stock_type})",
                  position=0, leave=True))
    print(f"========== END:   {stock_type} ==========\n")

if __name__ == "__main__":
    run_for_type("DIFF")
    run_for_type("GF")
