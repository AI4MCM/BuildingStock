import numpy as np
import pyvista as pv
import rasterio

from matplotlib.colors import LinearSegmentedColormap

from rasterio.warp import (
    calculate_default_transform,
    reproject,
    Resampling,
)
from rasterio.transform import xy
import contextily as ctx
import matplotlib.pyplot as plt
from sklearn.preprocessing import MinMaxScaler

import jenkspy
from matplotlib.colors import ListedColormap


from rasterio.warp import transform as rio_transform, transform_bounds as rio_transform_bounds

# ─────────────── USER PARAMETERS ───────────────
region_name    = "Seoul"
path_MART_GIS  = "/Users/seo-b/Library/CloudStorage/Dropbox/Sustainable AI/Manuscripts/Building Stock paper/stock_13May2025_unet_pinn_v5/"
raster_src    = f"{path_MART_GIS}{region_name}_GF_Stock_Resid_Concrete.tif"
dst_crs        = "EPSG:3857"
tile_provider  = ctx.providers.OpenStreetMap.Mapnik # ctx.providers.CartoDB.Positron
zoom           = 12   # set the zoom level

# 1) Reproject your TIFF into Web Mercator in memory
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


from sklearn.preprocessing import PowerTransformer


from rasterio.warp import transform_bounds

with rasterio.open(raster_src) as src:
    bounds_3857 = transform_bounds(
        src.crs,         # source CRS
        dst_crs,         # destination CRS
        *src.bounds,     # (left, bottom, right, top)
        densify_pts=21   # optional, improves edge accuracy for curved projections
    )

west, south, east, north = bounds_3857




# 2) Mask, scale, and get cell-centres exactly
data_3857 = np.clip(data_3857, 0, None)
rows, cols = np.where(data_3857 > 0)
#rows, cols = np.where(~np.isnan(data_3857))
# rows, cols = np.where(~np.isinf(data_3857))

xs, ys     = xy(transform_3857, rows, cols , offset="center")
x          = np.array(xs)
y          = np.array(ys)


heights    = data_3857[rows, cols]

extrude_factor = 1 # vertical exaggeration of your voxel bars

heights_original = heights.copy()  # before sqrt

# heights_scaled =heights
# heights_scaled = np.log(heights)
heights_scaled = np.power(heights, 0.4)
# heights_scaled = np.sqrt(heights)

heights_scaled = heights_scaled * extrude_factor
# 3) Compute the exact Web Mercator bounds for your scene




# 4) Grab the basemap with an explicit zoom
img, ext = ctx.bounds2img(
    west, south, east, north,
    ll=False,
    zoom=zoom,
    source=tile_provider
)
# ext comes back as (xmin, xmax, ymin, ymax)
xmin, xmax, ymin, ymax = ext
texture = pv.numpy_to_texture(img)

# 5) Build the textured plane in EPSG:3857
map_plane = pv.Plane(
    center       = ((xmin+xmax)/2, (ymin+ymax)/2, 0),
    direction    = (0, 0, 1),
    i_size       = (xmax - xmin),
    j_size       = (ymax - ymin),
    i_resolution = 1,
    j_resolution = 1
)

# 6) Build your voxel bars in the same CRS
dx = transform_3857.a    # pixel width
dy = abs(transform_3857.e) # pixel height (positive), correct for bar geometry


# Create a white→red colormap
# white_red = LinearSegmentedColormap.from_list("white_red", ["white", "red"])

# 1) Define a ColorBrewer-inspired sequence:
# colors = [
#     "white",       # zero
#     "#ffffb2",     # light yellow
#     "#fecc5c",     # pale orange
#     "#fd8d3c",     # orange
#     "#e31a1c",     # red-orange
#     "#b10026",     # dark red
# ]


# Find natural breaks
# breaks = jenkspy.jenks_breaks(heights_original, 20)
# print("Natural breaks:", breaks)

# breaks = np.quantile(heights_original, np.linspace(0, 1, 20))
# bins = np.digitize(heights_original, bins=breaks, right=True) - 1

# heights_log = np.log1p(heights_original)  # log1p(x) = log(1 + x) for stability
# breaks_log = np.quantile(heights_log, np.linspace(0, 1, 20))
# breaks = np.exp(breaks_log) - 1
# bins = np.digitize(heights_original, bins=breaks, right=True) - 1


n_colors = 256 
emphasis_curve = np.linspace(0, 1, n_colors) ** 0.3  # √x skews toward low values

# Step 2: Apply to any colormap (e.g., 'cividis', 'viridis', 'turbo')
base_cmap = plt.get_cmap("turbo", n_colors)
colors = base_cmap(emphasis_curve)

# Modify alpha from 0 (transparent) to 1 (opaque) linearly
# alphas = np.linspace(0.8, 1.0, n_colors)
# colors[:, -1] = alphas

# Step 3: Make ListedColormap
natural_cmap = ListedColormap(colors)








# Build voxel bars using transformed heights
bars = [
    pv.Box(bounds=(
        xk - dx / 2, xk + dx / 2,  # X extent
        yk - dy / 2, yk + dy / 2,  # Y extent
        0.0,         hk           # Z extent (from ground up)
    ))
    for xk, yk, hk in zip(x, y, heights_scaled)]


# bars_mesh = pv.merge(bars) # DON"T DO THIS!

# Using pv.MultiBlock().combine() ensures the bar order is preserved during merging, which avoids scalar-to-cell mismatches
# Step 1: Build a MultiBlock with one cube per bar
blocks = pv.MultiBlock()
for bar in bars:
    blocks.append(bar)

# Step 2: Combine into a mesh
bars_mesh = blocks.combine()



# 2) Attach heights as a cell scalar

n_cells    = bars_mesh.n_cells
n_bars     = heights.size
cells_per_bar = n_cells // heights_scaled.size   # should be 6


assert bars_mesh.n_cells % heights.size == 0, "Cells per bar must divide evenly"



# build a cell‐length array of heights
heights_cells = np.repeat(heights_scaled, cells_per_bar)
heights_cells_original = np.repeat(heights_original, cells_per_bar)

bars_mesh.cell_data["heights_scaled"] = heights_cells
bars_mesh.cell_data["Stock"] = heights_cells_original

assert heights_cells.shape[0] == bars_mesh.n_cells, "Height cells array length must equal number of cells"

# print(bars_mesh.n_cells)
# print(heights_cells.shape[0])

# print(bars_mesh.cell_data["heights_scaled"].size)
# print(heights_cells.size)

# print(max(heights_scaled))
# print(max(heights_original))
# print(np.sqrt(max(heights_original)))
#
# assert bars_mesh.n_cells == heights_cells.shape[0], "Mismatch between cells and scalar data!"
# assert n_cells % n_bars == 0, "Unexpected cell count per bar"
#
#
# # Find index of tallest bar
# idx_tallest = np.argmax(heights_scaled)
# print("heights_scaled tallest idx", idx_tallest)
#
# start_idx = idx_tallest * cells_per_bar
# end_idx = start_idx + cells_per_bar - 1
#
# print(start_idx, end_idx)
#
# print("Heights assigned to tallest bar cells:", heights_cells[start_idx:end_idx])
# print("Max scalar value:", heights_cells.max())
# print("Min scalar value:", heights_cells.min())

# assert bars_mesh.cell_data["heights_scaled"][idx_tallest * cells_per_bar] == heights_scaled[idx_tallest]



# print("heights_cells.size")
# print(heights_cells.size)
# idx_tallest = np.argmax(heights_cells)
# print("heights_cells tallest idx", idx_tallest)
#
# start_idx = idx_tallest * cells_per_bar
# end_idx = start_idx + cells_per_bar -1
#
# idx_tallest = np.argmax(heights_original)
# print("heights_original tallest idx", idx_tallest)
#
# start_idx = idx_tallest * cells_per_bar
# end_idx = start_idx + cells_per_bar -1
# print(start_idx, end_idx)
# print("Heights assigned to tallest bar cells:", heights_original[idx_tallest])


# print("Color limits:", 0, np.nanmax(heights_original))
# print("Colormap min → max color:", natural_cmap(0.0), natural_cmap(1.0))
#
# print("Any NaNs in heights_original?", np.isnan(heights_original).any())
# print("Min of heights_original:", np.min(heights_original))
#
#
# normed_val = heights_original[idx_tallest] / np.nanmax(heights_original)
# print("Color for tallest value:", natural_cmap(normed_val))


# 3) Set up the plotter
# plotter = pv.Plotter()
plotter = pv.Plotter(off_screen=True)

# add basemap
plotter.add_mesh(map_plane, texture=texture)



# add bars, flat-colored per cell, no lighting
plotter.add_mesh(
    bars_mesh,
    scalars="Stock",       # use the cell scalar
    cmap=natural_cmap,
    clim=[0, np.nanmax(heights_original)],
    opacity=True,
    lighting=True,
    smooth_shading=False,
    preference='cell'  # ✅ this is crucial!
)


plotter.add_axes()


# compute the map centre
centre = ((xmin + xmax)/2, (ymin + ymax)/2, 0)

# pick a camera height (e.g. 2× the tallest bar)
max_h = heights_scaled.max()
cam_height = max_h * 5 if max_h>0 else (ymax - ymin)/4

# set camera to SE corner
#se_corner = (xmax, ymin, cam_height)
s_corner = ((xmin + xmax)/2, ymin - 4E4, cam_height)

plotter.camera_position = [
    s_corner,    # camera location: (x, y, z)
    centre,       # focal point
    (0, 0, 1)     # “up” direction
]

# plotter.add_point_labels(
#     np.column_stack([rows, cols, np.zeros_like(rows)]),
#     [str(i) for i in range(len(rows))],
#     font_size=10,
#     point_color="white",
#     text_color="black"
# )
# plotter.export_html("../../Output/my_3d_voxel_map.html")
plotter.show()

plotter.screenshot("../../Output/voxel_map.png", window_size=[3840, 2160])

# #
# #
# # #
# # # # Start saving frames
# # plotter.open_gif("voxel_spin.gif")
# # # 3. (Optional) Save rotating GIF
# #
# # n_frames = 60
# # for _ in range(n_frames):
# #     plotter.camera.azimuth += 6  # Rotate 6 degrees
# #     plotter.render()             # Refresh the scene
# #     plotter.write_frame()        # Save current frame
# #
#
plotter.close()