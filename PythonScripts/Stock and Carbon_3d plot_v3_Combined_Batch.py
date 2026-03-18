import numpy as np
import pyvista as pv
import rasterio
from rasterio.warp import calculate_default_transform, reproject, Resampling, transform_bounds
from rasterio.transform import xy
import contextily as ctx
import matplotlib.pyplot as plt
from matplotlib.colors import ListedColormap
import os


HEIGHT_POW_FACTOR = 1

n_colors = 256
emphasis_coeff = 0.3

def visualize_province(region_name, layer_name, raster_dir, output_dir, tile_provider, layer_desc, legend_title=None, CAM_Y_LOC_FACTOR = 0.1, CAM_HEIGHT_FACTOR = 5,
dst_crs="EPSG:3857", zoom_level=12):


    raster_src = os.path.join(raster_dir, f"{region_name}_{layer_desc}_{layer_name}.tif")
    output_file = os.path.join(output_dir, f"{region_name}_{layer_desc}_{layer_name}_3D.png")
    output_html_file = os.path.join(output_dir, f"{region_name}_{layer_desc}_{layer_name}_3D.html")

    with rasterio.open(raster_src) as src:
        src_crs = src.crs
        transform_3857, w, h = calculate_default_transform(
            src_crs, dst_crs, src.width, src.height, *src.bounds
        )
        data_3857 = np.empty((h, w), dtype=src.meta["dtype"])
        reproject(
            source=rasterio.band(src, 1),
            destination=data_3857,
            src_transform=src.transform,
            src_crs=src_crs,
            dst_transform=transform_3857,
            dst_crs=dst_crs,
            resampling=Resampling.bilinear,
        )

        bounds_3857 = transform_bounds(src_crs, dst_crs, *src.bounds, densify_pts=21)

    west, south, east, north = bounds_3857

    data_3857 = np.clip(data_3857, 0, None)
    rows, cols = np.where(data_3857 > 0)
    xs, ys = xy(transform_3857, rows, cols, offset="center")
    x = np.array(xs)
    y = np.array(ys)
    
    img, ext = ctx.bounds2img(west, south, east, north, ll=False, zoom=zoom_level, source=tile_provider)
    texture = pv.numpy_to_texture(img)

    # Brighten the base map image
    img = np.clip(img * 1.4, 0, 255).astype(np.uint8)  # Scale brightness by 1.4x

    xmin, xmax, ymin, ymax = ext

    heights_original = data_3857[rows, cols]   #  ton/m2
 
    heights_pow = np.power(heights_original, HEIGHT_POW_FACTOR)

    # HEIGHT_EXTRUSION_FACTOR = 10
    HEIGHT_EXTRUSION_FACTOR = ((ymax - ymin) /4) / np.nanmax(heights_pow)
    # print("Extrusion:", HEIGHT_EXTRUSION_FACTOR)
    heights_scaled = heights_pow * HEIGHT_EXTRUSION_FACTOR


    map_plane = pv.Plane(
        center=((xmin + xmax) / 2, (ymin + ymax) / 2, 0),
        direction=(0, 0, 1),
        i_size=(xmax - xmin),
        j_size=(ymax - ymin),
        i_resolution=1,
        j_resolution=1
    )

    dx = transform_3857.a
    dy = abs(transform_3857.e)

    bars = [
        pv.Box(bounds=(
            xk - dx / 2, xk + dx / 2,
            yk - dy / 2, yk + dy / 2,
            0.0, hk
        ))
        for xk, yk, hk in zip(x, y, heights_scaled)
    ]

    blocks = pv.MultiBlock()
    for bar in bars:
        blocks.append(bar)
    bars_mesh = blocks.combine()

    cells_per_bar = bars_mesh.n_cells // heights_scaled.size
    heights_cells = np.repeat(heights_scaled, cells_per_bar)
    heights_cells_original = np.repeat(heights_original, cells_per_bar)

    bars_mesh.cell_data["heights_scaled"] = heights_cells
    bars_mesh.cell_data[layer_name] = heights_cells_original


    emphasis_curve = np.linspace(0, 1, n_colors) ** emphasis_coeff
    base_cmap = plt.get_cmap("turbo", n_colors)
    colors = base_cmap(emphasis_curve)

    # Modify alpha from 0 (transparent) to 1 (opaque) linearly
    alphas = np.linspace(0.8, 1.0, n_colors) ** emphasis_coeff
    colors[:, -1] = alphas

    natural_cmap = ListedColormap(colors)

    plotter = pv.Plotter(off_screen=True)
    plotter.add_mesh(map_plane, texture=texture)
    plotter.add_mesh(
        bars_mesh,
        scalars=layer_name,
        cmap=natural_cmap,
        clim=[0, np.nanmax(heights_original)],
        opacity=True,
        lighting=True,
        smooth_shading=True,
        preference='cell',
        scalar_bar_args={
            "title": f"{legend_title} (ton/m²)" # PyVista, scalar bar titles do not support LaTeX or HTML-style markup (like m^2)
        },
        # ambient=0.8,          # Increase ambient light contribution
        # # diffuse=0.6,          # Spread light across the surface
        # # specular=0.3,         # Adds "shine"
        # specular_power=10,    # Focused highlights

        ambient=0.4,          # Lower ambient light to enhance contrast
        diffuse=0.7,          # Spread light over surface
        specular=0.3,         # Add shine
        specular_power=20     # Sharper highlights
    )

    centre = ((xmin + xmax) / 2, (ymin + ymax) / 2, 0)
    max_h = heights_scaled.max()     # Elevation of camera — scales with tallest bar OR with map size as fallback

    # cam_height = max_h * CAM_HEIGHT_FACTOR if max_h > 0 else (ymax - ymin) / 4
    cam_height =  (ymax - ymin) / 4



    # Horizontal distance — pull camera back based on map extent
    x_range = xmax - xmin
    y_offset = max(x_range, ymax - ymin) * 1.2  # back off based on larger extent

    camera_pos = (centre[0], ymin - y_offset, cam_height)

    plotter.camera_position = [
        camera_pos,  # camera location
        centre,  # look at center
        (0, 0, 1)  # “up” vector
    ]


    plotter.screenshot(output_file, window_size=[3840, 2160])

    plotter.export_html(output_html_file)

    plotter.close()




# ───── Run for all provinces ─────
PROVINCE_NAME = [
    "Seoul", "Busan", "Daegu", "Incheon", "Gwangju", "Daejeon", "Ulsan",
    "Sejong", "Gyeonggi", "Gangwon", "Chungbuk", "Chungnam", "Jeonbuk",
    "Jeonnam", "Gyeongbuk", "Gyeongnam", "Jeju"
]

# ─────────────── USER PARAMETERS ───────────────
path_Stock  = "/Users/seo-b/Library/CloudStorage/Dropbox/Sustainable AI/Manuscripts/Building Stock paper/stock_13May2025_unet_pinn_v5/"
dst_crs        = "EPSG:3857"
# tile_provider  = ctx.providers.OpenStreetMap.Mapnik # ctx.providers.CartoDB.Positron
tile_provider  = ctx.providers.CartoDB.Positron

zoom           = 12   # set the zoom level




raster_dir  = path_Stock
output_dir = "../../Output"

#
# | Slice         | What it does                                        |
# | ------------- | --------------------------------------------------- |
# | `list[16]`    | Gets one **element** (not iterable)                 |
# | `list[16:17]` | Gets a **list** with one element                    |
# | `list[16:16]` | Returns an **empty list**                           |
# | `list[16:18]` | Returns `["Jeju"]` + (out of bounds safely ignored) |
# Python never includes the stop index — so to get just index 16, the only valid slice is [16:17].

os.makedirs(output_dir, exist_ok=True)

# for province in PROVINCE_NAME: #
#     try:
#         #visualize_province(province,  "Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 3)
#         #visualize_province(province,  "Steel", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 3)
#         visualize_province(province,"GF", raster_dir, output_dir, tile_provider, layer_desc="EC", CAM_Y_LOC_FACTOR=0.001, CAM_HEIGHT_FACTOR = 5)
#
#         print(f"✅ Done: {province}")
#     except Exception as e:
#         print(f"❌ Failed: {province} – {e}")

# visualize_province("Gangwon","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.1, CAM_HEIGHT_FACTOR = 9)
# visualize_province("Incheon","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.003, CAM_HEIGHT_FACTOR = 2.3)
# visualize_province("Incheon","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.003, CAM_HEIGHT_FACTOR = 2.3)
# visualize_province("SDG","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.001, CAM_HEIGHT_FACTOR = 5)
# visualize_province("Seoul","GF", raster_dir, output_dir, tile_provider, layer_desc="EC", CAM_Y_LOC_FACTOR=0.001, CAM_HEIGHT_FACTOR = 5)

# done
# visualize_province("Ulsan",  "Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 9)
# visualize_province("Jeju",  "Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 9)
# visualize_province("Busan","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.005, CAM_HEIGHT_FACTOR = 2.5)
# visualize_province("Daegu","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.03, CAM_HEIGHT_FACTOR = 10)
# visualize_province("Seoul","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 5)
# visualize_province("Daejeon","Concrete", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.003, CAM_HEIGHT_FACTOR = 2.3)
#
# visualize_province("Ulsan",  "Steel", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 9)
# visualize_province("Jeju",  "Steel", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 9)
# visualize_province("Busan","Steel", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.005, CAM_HEIGHT_FACTOR = 2.5)
# visualize_province("Daegu","Steel", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.03, CAM_HEIGHT_FACTOR = 10)
# visualize_province("Seoul","Steel", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.01, CAM_HEIGHT_FACTOR = 5)
# visualize_province("Daejeon","Steel", raster_dir, output_dir, tile_provider, layer_desc="GF_Stock_Resid", CAM_Y_LOC_FACTOR=0.003, CAM_HEIGHT_FACTOR = 2.3)
