"""Predict building height from overlapping tiles and export georeferenced rasters."""
from pathlib import Path

import numpy as np
import rasterio
import torch
from pytorch_toolbelt.inference.tiles import ImageSlicer, TileMerger
from pytorch_toolbelt.utils.torch_utils import image_to_tensor, to_numpy


def write_raster(path, data, reference):
    with rasterio.open(reference) as src:
        profile = dict(driver="GTiff", height=src.height, width=src.width,
                       crs=src.crs, transform=src.transform, count=1,
                       dtype="float32", nodata=0)
    with rasterio.open(path, "w", **profile) as dst:
        dst.write(data, 1)


def merge_tiles(merger, slicer):
    image = np.moveaxis(to_numpy(merger.merge()), 0, -1)
    return slicer.crop_to_orignal_size(image)[..., 0]


@torch.no_grad()
def inference(model, save_dir, dataset, tile_size, batch_size):
    device = next(model.parameters()).device
    save_dir = Path(save_dir).expanduser()
    (save_dir / "bh").mkdir(exist_ok=True, parents=True)
    for b2, b3, b4, b8, vv, vh, name, radar in dataset:
        if (save_dir / "bh" / name).exists():
            raise FileExistsError(f"Output already exists for {name}")
        step = tile_size // 2
        slicer = ImageSlicer(b2.shape, tile_size=(tile_size, tile_size),
                             tile_step=(step, step), weight="pyramid")
        bh_merger = TileMerger(slicer.target_shape, 1, slicer.weight)
        parts = [slicer.split(band) for band in (vv, vh, b2, b3, b4, b8)]
        for start in range(0, len(slicer.crops), batch_size):
            chunk = slice(start, start + batch_size)
            xy = slicer.crops[chunk]
            tensors = [torch.stack([image_to_tensor(tile) for tile in tiles[chunk]])
                       for tiles in parts]
            s1 = torch.cat(tensors[:2], dim=1).float().to(device)
            s2 = torch.cat(tensors[2:], dim=1).float().to(device)
            heights, _ = model(s1, s2, True)
            bh_merger.integrate_batch(heights, xy)
        bh = merge_tiles(bh_merger, slicer)
        if not np.isfinite(bh).any():
            raise ValueError(f"No finite height predictions in {name}. Check coverage, image variation and tile size.")
        write_raster(save_dir / "bh" / name, bh, radar)
