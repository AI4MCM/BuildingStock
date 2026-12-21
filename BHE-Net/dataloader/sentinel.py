"""Load paired Sentinel mosaics and normalize bands separately by scene."""
import csv
from pathlib import Path

import numpy as np
import rasterio
from torch.utils.data import Dataset


def read_bands(src, names):
    """Look up band indices by TIFF description, independent of storage order."""
    missing = set(names).difference(src.descriptions)
    if missing:
        raise ValueError(f"Missing GeoTIFF band descriptions: {sorted(missing)}")
    return [src.read(src.descriptions.index(name) + 1) for name in names]


def normalize(image, optical):
    # The original normalization uses statistics calculated before optical clipping.
    mean, std = np.nanmean(image), np.nanstd(image)
    if not np.isfinite(std) or std <= 0:
        raise ValueError("No usable variation in a Sentinel band")
    if optical:
        image[image < 0] = 0
    return (image - mean) / std


class SentinelMosaics(Dataset):
    def __init__(self, index_file, img_dir, optical_bands="archived"):
        self.img_dir = Path(img_dir).expanduser()
        self.optical_bands = optical_bands
        with Path(index_file).expanduser().open(encoding="utf-8-sig", newline="") as f:
            reader = csv.DictReader(f)
            required = {"city_name", "year", "s1_name", "s2_name"}
            if not required.issubset(reader.fieldnames or []):
                raise ValueError("Index requires city_name, year, s1_name and s2_name")
            self.rows = list(reader)
        if not self.rows:
            raise ValueError("The inference index is empty.")
        seen = set()
        for row in self.rows:
            if not all(row.get(k) for k in required):
                raise ValueError("Missing value in the inference index")
            key = (row["city_name"], row["year"])
            if key in seen or any(Path(v).name != v for v in key):
                raise ValueError("Expected a unique region and year per output file")
            seen.add(key)

    def __len__(self):
        return len(self.rows)

    def __getitem__(self, i):
        row = self.rows[i]
        radar = self.img_dir / row["s1_name"]
        optical = self.img_dir / row["s2_name"]
        with rasterio.open(radar) as s1, rasterio.open(optical) as s2:
            if (s1.shape, s1.crs, s1.transform) != (s2.shape, s2.crs, s2.transform):
                raise ValueError("Sentinel-1 and Sentinel-2 grids must coincide.")
            vv, vh = read_bands(s1, ("VV_p50", "VH_p50"))
            # The archived inference loader reads the green band in channels 3 and 4.
            names = ("B2_p50", "B3_p50", "B3_p50", "B3_p50")
            if self.optical_bands == "distinct":
                names = ("B2_p50", "B3_p50", "B4_p50", "B8_p50")
            b2, b3, b4, b8 = read_bands(s2, names)
        spectra = [normalize(a, True) for a in (b2, b3, b4, b8)]
        radar_bands = [normalize(a, False) for a in (vv, vh)]
        name = f"{row['city_name']}_{row['year']}.tif"
        return (*spectra, *radar_bands, name, radar)
