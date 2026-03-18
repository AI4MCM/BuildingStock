import logging
import os

import pandas as pd
import numpy as np
import torch
from torch.utils.data import Dataset
from multiprocessing import Manager


import rasterio



# Required for avoiding a python error
# MIN_FLOAT = -3.4028235 * 10 ^ 38
# MIN_FLOAT = np.finfo(np.float32).min

def read_data(index_file, img_dir, uis_name='footprint', data_name='default'):

    data_frame = pd.read_csv(index_file, encoding="utf-8")

    city_names = []
    years = []
    tile_names = []
    tiles_coords_X = []
    tiles_coords_Y = []

    for index, row in data_frame.iterrows():
        city_name, year, tile_name = row['city_name'],row['year'], row['tile_id']
        tile_coords_X,  tile_coords_Y  = row['X'], row['Y']

        tiles_coords_X.append(tile_coords_X)
        tiles_coords_Y.append(tile_coords_Y)
        city_names.append(city_name)
        tile_names.append(str(tile_name))
        years.append(str(year))

    return city_names, years, tile_names, tiles_coords_X, tiles_coords_Y


class RSDataset(Dataset):



    def __init__(self, args, index_file, img_dir, shared_dict):

        city_names, years, tile_names, tiles_coords_X, tiles_coords_Y = \
            read_data(index_file, img_dir, uis_name=args.uis_name, data_name=args.data_name)

        self.coords_X = tiles_coords_X
        self.coords_Y = tiles_coords_Y
        self.tile_names = tile_names
        self.city_names = city_names
        self.years = years

        self.args = args
        self.img_dir = img_dir
        # self.transform = {}
        # self.crs = {}
        self.phase = args.phase
        self.tif_names = {}

        self.shared_dict = shared_dict
        manager = Manager()  # ✅ This creates a Manager object
        self.shared_dict = manager.dict()  # ✅ Use the manager to create a shared dict

        if "coeff_arrays" not in self.shared_dict:
            self.shared_dict["coeff_arrays"] = manager.dict()

        if "tif_names" not in self.shared_dict:
            self.shared_dict["tif_names"] = manager.dict()

        if "cache" not in self.shared_dict:
            self.shared_dict["cache"] = manager.dict()


        # Open images once at the beginning to avoid loading multiple times
        # self.image_refs = {} # this doesn't work for serialization

        self.band_names = {
            'b2': 'B2_p50',
            'b3': 'B3_p50',
            'b4': 'B4_p50',
            'b8': 'B8_p50',
            'vv': 'VV_p50',
            'vh': 'VH_p50',
            'bh': 1,
            'uis': 1
        }


        # Info for whole image input data
        wholeimg_dir_tif = os.path.expanduser(args.wholeimg_dir_tif)
        wholeimg_dir_bh =  os.path.expanduser(args.wholeimg_dir_bh)

        print("Initialize RSDataset " + index_file)

        unique_city_names = list(dict.fromkeys(city_names))

        # Get unique years per city
        city_years_grouped = pd.DataFrame({"City": city_names, "Year": years}).groupby("City")["Year"].unique()

        # Iterate through each city and year
        for city_name in unique_city_names:

            # Get unique years per city
            city_years = city_years_grouped.get(city_name, [])

            for wholeimg_yr in city_years:

                wholeimg_yr = str(wholeimg_yr)  # Ensure year is a string

                # Construct file paths
                S1_path = os.path.join(wholeimg_dir_tif, f"{city_name}_{wholeimg_yr}_S1_EPSG5179.tif")
                S2_path = os.path.join(wholeimg_dir_tif, f"{city_name}_{wholeimg_yr}_S2_EPSG5179.tif")
                bh_path = os.path.join(wholeimg_dir_bh, f"{city_name}_height_gapfilled_{wholeimg_yr}.tif")
                uis_path = os.path.join(wholeimg_dir_bh, f"{city_name}_footprint_MART_{wholeimg_yr}.tif")


                # Read and store image data
                coeff_key = f"{city_name}_{wholeimg_yr}"

                if coeff_key not in self.shared_dict["coeff_arrays"]:

                    print(f"{coeff_key}")

                    self.shared_dict["coeff_arrays"][coeff_key] = manager.dict(
                        {band: manager.dict() for band in ['b2', 'b3', 'b4', 'b8', 'vv', 'vh']})

                    # Initialize coefficient storage
                    # self.shared_dict.coeff_arrays[coeff_key] = {band: {} for band in ['b2', 'b3', 'b4', 'b8', 'vv', 'vh']}
                    # self.shared_dict.tif_names[coeff_key] = {band: {} for band in ['b2', 'b3', 'b4', 'b8', 'vv', 'vh', 'bh', 'uis']}

                    self.shared_dict["tif_names"][coeff_key] = manager.dict(
                        {band: manager.dict() for band in ['b2', 'b3', 'b4', 'b8', 'vv', 'vh', 'bh', 'uis']})

                    # File path
                    for band in self.shared_dict["tif_names"] [coeff_key].keys():

                        if (band == "bh"):
                            tif_path = bh_path
                        elif (band == "uis"):
                            tif_path = uis_path
                        elif (band == "vv" or band == "vh"):
                            tif_path = S1_path
                        else:
                            tif_path = S2_path

                        self.shared_dict["tif_names"][coeff_key][band] = tif_path


                    # Compute statistics
                    for band in self.shared_dict["coeff_arrays"][coeff_key].keys():

                        tif_path = self.shared_dict["tif_names"][coeff_key][band]

                        with rasterio.open(tif_path) as src:
                            layer_name = self.band_names[band]
                            if isinstance(layer_name, str):
                                 # Get the index of the layer from the band name
                                band_index = next(i for i, description in enumerate(src.descriptions) if description == layer_name)
                                img_out = src.read(band_index + 1)  # Rasterio bands are 1-indexed
                            else:
                                # If the layer is an integer, use it directly
                                img_out = src.read(layer_name)  # Rasterio bands are 1-indexed, so layer 1 corresponds to band 1

                        self.shared_dict["coeff_arrays"][coeff_key][band]["mean"] = np.nanmean(img_out)
                        self.shared_dict["coeff_arrays"][coeff_key][band]["std"] = np.nanstd(img_out)
                        # self.coeff_arrays[coeff_key][band]["min"] = np.nanmin(img_out)
                        # self.coeff_arrays[coeff_key][band]["max"] = np.nanmax(img_out)

                        # When you're done with the image and no longer need it
                        img_out = None  # Dereference the image


                    print("Statistics processed")
                    # print(self.coeff_arrays[coeff_key])



        logging.info(f'Creating dataset with {len(self.tile_names)} data points')
        print(f'Creating dataset with {len(self.tile_names)} data points')


    def _read_tif_at_coords(self, city_name, year, band, coords):
        """
        Reads only a small portion of the image using coordinates and returns it as an array.

        Args:
            tif_path: Path to the TIFF image.
            layer: The band/layer of the image to read.
            coords: The coordinates (longitude, latitude) to center the window around.

        Returns:
            A numpy array containing the image data for the requested patch.
        """

        # Use key to ensure caching works with unique requests
        # cache_key = (city_name, year, layer, tuple(coords))
        cache_key = f"{city_name}_{year}_{band}_{tuple(coords)}"  # Create a flat string key



#        print(cache_key)

#        print("check cached tile")

        # Check if the cache contains the requested tile
        if cache_key in self.shared_dict["cache"]:
        # print("Returning cached tile")
            return self.shared_dict["cache"][cache_key] # Return the cached tile if it exists
        # else:
            # print(cache_key + "not in cache")
            #print(self.shared_dict.keys())


        coeff_key =  f"{city_name}_{year}"


        tif_path = self.shared_dict["tif_names"][coeff_key][band]
        # print("read from file: ", tif_path)

        # Calculate the window around the given coordinates
        half_window_size = 128 # window_size // 2

        with rasterio.open(tif_path) as src:
            # Convert world coordinates (X, Y) to row, col indices using the affine transform
            row, col = rasterio.transform.rowcol(src.transform, xs = coords[0], ys = coords[1])

            # Print row, col if they are negative
            if row < 0 or col < 0:
                print("negative row or column", row, col, coords)

            # Calculate the bounds of the window, ensuring it doesn't go out of bounds
            top_left_row = max(0, row - half_window_size)
            top_left_col = max(0, col - half_window_size)
            bottom_right_row = min(src.height, row + half_window_size)
            bottom_right_col = min(src.width, col + half_window_size)

            # Define the window to read
            window = rasterio.windows.Window(top_left_col, top_left_row,
                                             bottom_right_col - top_left_col,
                                             bottom_right_row - top_left_row)
            #print("start reading")

            # Read the specified layer (band) within the window

            # Check if the layer is a string (layer name)
            layer_name = self.band_names[band]
            if isinstance(layer_name, str):
                # Get the index of the layer from the band name
                band_index = next(i for i, description in enumerate(src.descriptions) if description == layer_name)
                img_out =  src.read(band_index + 1, window = window)  # Rasterio bands are 1-indexed
            else:
                # If the layer is an integer, use it directly
                img_out = src.read(layer_name, window = window)  # Rasterio bands are 1-indexed, so layer 1 corresponds to band 1

            # img_out.transform = src.transform
            # src.close()  # Explicitly close the file handle

        # print("padding")

        # If the window is smaller than 256x256 due to edge constraints, pad with zeros
        pad_top = half_window_size - (row - top_left_row)
        pad_left = half_window_size - (col - top_left_col)

        pad_bottom = bottom_right_row - row - half_window_size
        pad_right = bottom_right_col - col - half_window_size

        # Pad the window to ensure it's 256x256 (if smaller due to being near the edges)
        padded_window = np.pad(img_out, ((pad_top, pad_bottom), (pad_left, pad_right)), mode='constant',
                               constant_values=0)
        img_out = None  # Dereference the image to help with garbage collection

        # print('return padded_window')

        # store to cache
        self.shared_dict["cache"][cache_key] = padded_window
        #print("Saved to cache")
        #print(self.image_cache[cache_key])

        return padded_window




    def __len__(self):
        return len(self.tile_names)

    def __getitem__(self, i):

        tile_name = self.tile_names[i]
        img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, img_bh, img_uis = self.get_image(i)

        coeffs = self.shared_dict["coeff_arrays"][self.city_names[i] + '_' + self.years[i]]

        img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, img_bh, img_uis = \
            self.preprocess(img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, img_bh, img_uis, coeffs)

        if self.args.s1_band == 3:
            s1_img = np.stack([img_vv, img_vh, img_b8], axis=-1)
        elif self.args.s1_band == 2:
            s1_img = np.stack([img_vv, img_vh], axis=-1)
        else:
            raise Exception('args.s1_band is not defined!')

        if self.args.s2_band == 4:
            s2_img = np.stack([img_b2, img_b3, img_b4, img_b8], axis=-1)
        elif self.args.s2_band == 3:
            s2_img = np.stack([img_b2, img_b3, img_b4], axis=-1)
        else:
            raise Exception('args.s2_band is not defined!')

        # img_bh = torch.tensor(img_bh).unsqueeze(dim=0)
        img_bh = torch.unsqueeze(torch.tensor(img_bh), dim=0)

        img_uis = torch.tensor(img_uis)#.unsqueeze(dim=0)

        s1_tensor = torch.tensor(s1_img).permute(2,0,1)
        s2_tensor = torch.tensor(s2_img).permute(2,0,1)


        return s1_tensor, s2_tensor, img_bh, img_uis, tile_name




    def get_image(self, idx: int):
        """
        Fetches the image and associated target data for the given index by reading the required patches.

        Args:
            idx: Index of the data item to fetch.

        Returns:
            A tuple of numpy arrays representing the image data and target data.
        """
        city_name = self.city_names[idx]
        coords = (self.coords_X[idx], self.coords_Y[idx])
        yr = self.years[idx]

        # Use idx as part of the key to retrieve the correct image file paths
        # Adjust the key construction logic based on how your file naming works
        img_b2 = self._read_tif_at_coords(city_name, year = yr, band = 'b2', coords = coords)  # Band 2
        img_b3 = self._read_tif_at_coords(city_name, year = yr, band = 'b3', coords = coords)  # Band 3
        img_b4 = self._read_tif_at_coords(city_name, year = yr, band = 'b4', coords = coords)  # Band 4
        img_b8 = self._read_tif_at_coords(city_name, year = yr, band = 'b8', coords = coords)  # Band 8
        img_vv = self._read_tif_at_coords(city_name, year = yr, band = 'vv', coords = coords)  # Band VV
        img_vh = self._read_tif_at_coords(city_name, year = yr, band = 'vh', coords = coords)  # Band VH
        target_bh = self._read_tif_at_coords(city_name, year = yr, band = 'bh', coords = coords)  # BH
        target_uis = self._read_tif_at_coords(city_name, year = yr, band = 'uis', coords = coords)  # Footprint

        # print(img_b2)

        return np.array(img_b2).astype('float32'), \
            np.array(img_b3).astype('float32'), \
            np.array(img_b4).astype('float32'), \
            np.array(img_b8).astype('float32'), \
            np.array(img_vv).astype('float32'), \
            np.array(img_vh).astype('float32'), \
            np.array(target_bh).astype('float32'), \
            np.array(target_uis).astype('float32')




    def preprocess(self, img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, img_bh, img_uis, coeffs):

        # print(coeffs)

        # # Clip pixel values to be non-negative
        for img in [img_b2, img_b3, img_b4, img_b8]:
            img[img < 0] = 0


        # # img_vv[img_vv>100]=100
        # img_vv[img_vv < -50] = -50
        #
        # # img_vh[img_vh>100]=100
        # img_vh[img_vh < -50] = -50

        img_bh[img_bh<0] = 0
        img_bh[np.isnan(img_bh)] = 0
        img_bh[np.isinf(img_bh)] = 0


        img_uis[img_uis < 0] = 0
        img_uis[img_uis > 0] = 1
        # print(img_uis)

        img_b2 = (img_b2 - coeffs["b2"]["mean"]) / coeffs["b2"]["std"]
        img_b3 = (img_b3 - coeffs["b3"]["mean"]) / coeffs["b3"]["std"]
        img_b4 = (img_b4 - coeffs["b4"]["mean"]) / coeffs["b4"]["std"]
        img_b8 = (img_b8 - coeffs["b8"]["mean"]) / coeffs["b8"]["std"]
        img_vv = (img_vv - coeffs["vv"]["mean"]) / coeffs["vv"]["std"]
        img_vh = (img_vh - coeffs["vh"]["mean"]) / coeffs["vh"]["std"]


        return img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, img_bh, img_uis


def get_dataset(args, shared_dict):

    data_path = args.data_path
    train_index = args.train_index
    val_index = args.val_index

    train_dataset = RSDataset(args, train_index, data_path, shared_dict)
    val_dataset = RSDataset(args, val_index, data_path, shared_dict)

    return train_dataset, val_dataset


