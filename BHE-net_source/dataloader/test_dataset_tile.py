import os
import pandas as pd
import numpy as np
import cv2
import rasterio

from torch.utils.data import Dataset



def read_data(index_file, img_dir):

    data_frame = pd.read_csv(index_file, encoding="utf-8")

    city_names = []
    s1_names = []
    s2_names = []
    years = []

    for index, row in data_frame.iterrows():

        city_name, year, s1_name, s2_name = row['city_name'], row['year'],row['s1_name'], row['s2_name'] # beware of whitespaces in the names

        city_names.append(city_name)
        years.append(year)
        s1_names.append(s1_name)
        s2_names.append(s2_name)

    return city_names, years, s1_names, s2_names


class Testdataset(Dataset):
    def __init__(self, index_file, img_dir, resize=None, transform=None, augment=None):


        city_names, years, s1_names, s2_names = \
            read_data(index_file, img_dir)

        self.city_names = city_names
        self.years = years
        self.s1_names = s1_names
        self.s2_names = s2_names

        self.img_dir = os.path.expanduser(img_dir)
        self.resize = resize
        self.transform = transform
        self.augment = augment

        self.coeff_arrays = {}

        print("Initialize Testdataset " + index_file)




    def __len__(self):
        return len(self.city_names)

    def __getitem__(self, i):



        s1_name = self.s1_names[i]
        s2_name = self.s2_names[i]

        img_b2, img_b3, img_b4, img_b8, img_vv, img_vh = self.get_image(i)


        coeff_key = f"{self.city_names[i]}_{str(self.years[i])}"

        coeffs = self.coeff_arrays[coeff_key]


        img_b2, img_b3, img_b4, img_b8, img_vv, img_vh = \
            self.preprocess(img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, coeffs)

        S1_path = os.path.join(self.img_dir, s1_name)

        img_name = self.city_names[i] + '_' + str(self.years[i]) + '.tif'

        # Sentinel2光学数据、Sentinel1 SAR数据
        return img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, img_name, S1_path

    def get_image(self, idx:int):

        s1_name = self.s1_names[idx]
        s2_name = self.s2_names[idx]

        S1_path = os.path.join(self.img_dir, s1_name)
        S2_path = os.path.join(self.img_dir, s2_name)

        print("Read images")
        print(S1_path)

        with rasterio.open(S1_path) as src:
            print(src.descriptions)
            vv_index = next(i for i, description in enumerate(src.descriptions) if description == "VV_p50")
            img_vv = src.read(vv_index + 1)  # Read the selected band
            vh_index = next(i for i, description in enumerate(src.descriptions) if description == "VH_p50")
            img_vh = src.read(vh_index + 1 )  # Read the selected band

        print(S2_path)

        with rasterio.open(S2_path) as src:
            b2_index = next(i for i, description in enumerate(src.descriptions) if description == "B2_p50")
            img_b2 = src.read(b2_index + 1)  # Read the selected band
            b3_index = next(i for i, description in enumerate(src.descriptions) if description == "B3_p50")
            img_b3 = src.read(b3_index + 1)  # Read the selected band
            b4_index = next(i for i, description in enumerate(src.descriptions) if description == "B4_p50")
            img_b4 = src.read(b3_index + 1 )  # Read the selected band
            b8_index = next(i for i, description in enumerate(src.descriptions) if description == "B8_p50")
            img_b8 = src.read(b3_index + 1 )  # Read the selected band

        print("Read images done")

        # Read and store image data
        coeff_key = f"{self.city_names[idx]}_{str(self.years[idx])}"

        print(f"{coeff_key}")

        # Initialize coefficient storage
        self.coeff_arrays[coeff_key] = {band: {} for band in ['b2', 'b3', 'b4', 'b8', 'vv', 'vh']}

        # Image variables for each band
        img_dict = {
            'b2': img_b2,
            'b3': img_b3,
            'b4': img_b4,
            'b8': img_b8,
            'vv': img_vv,
            'vh': img_vh
        }

        # Compute statistics in a loop
        for band, img in img_dict.items():
            self.coeff_arrays[coeff_key][band]["mean"] = np.nanmean(img)
            self.coeff_arrays[coeff_key][band]["std"] = np.nanstd(img)

        print("Statistics processed")


        return img_b2, img_b3, img_b4, img_b8, img_vv, img_vh

    def preprocess(self, img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, coeffs):

        print("preprocess images")

        print(coeffs)
        # Make it consistent with that of the train_dataset

        # Clip pixel values to be non-negative
        for img in [img_b2, img_b3, img_b4, img_b8]:
            img[img < 0] = 0

        # normalize images
        img_b2 = (img_b2 - coeffs["b2"]["mean"]) / coeffs["b2"]["std"]
        img_b3 = (img_b3 - coeffs["b3"]["mean"]) / coeffs["b3"]["std"]
        img_b4 = (img_b4 - coeffs["b4"]["mean"]) / coeffs["b4"]["std"]
        img_b8 = (img_b8 - coeffs["b8"]["mean"]) / coeffs["b8"]["std"]
        img_vv = (img_vv - coeffs["vv"]["mean"]) / coeffs["vv"]["std"]
        img_vh = (img_vh - coeffs["vh"]["mean"]) / coeffs["vh"]["std"]


        return img_b2, img_b3, img_b4, img_b8, img_vv, img_vh


