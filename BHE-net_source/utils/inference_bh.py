import os
import shutil
import warnings
import numpy as np
from datetime import datetime
from tqdm import tqdm
from PIL import Image
import cv2
import torch
import torch.nn as nn
import torch.nn.functional as F

from pytorch_toolbelt.inference.tiles import ImageSlicer, TileMerger
from pytorch_toolbelt.utils.torch_utils import to_numpy, image_to_tensor

from utils.geo_tools import read_geotiff, write_geotiff
from utils.evaluator import getDevice

warnings.filterwarnings('ignore')

INFERENCE_BATCH_SIZE = 96


def inference(model, save_dir, test_dataset, tile_size_h, tile_size_w, tile_step):
    bh_dir = os.path.join(save_dir, 'bh')
    uis_dir = os.path.join(save_dir, 'uis')
    uis_binary_dir = os.path.join(save_dir, 'uis_binary')

    os.makedirs(bh_dir, exist_ok=True)
    os.makedirs(uis_dir, exist_ok=True)
    os.makedirs(uis_binary_dir, exist_ok=True)

    device = getDevice()

    with torch.no_grad():
        for tiles_b2, tiles_b3, tiles_b4, tiles_b8, tiles_vv, tiles_vh, img_name, b2_path in tqdm(test_dataset):

            # img_height, img_width = tiles_b2.shape[0], tiles_b2.shape[1]

            # if img_height % tile_size_h != 0 or img_width % tile_size_w != 0:
            #     # raise Exception('输入图像的尺寸与滑动窗口的尺寸不匹配') # The dimensions of the input image do not match the dimensions of the sliding window
            #     raise Exception('The dimensions of the input image do not match the dimensions of the sliding window.') #

            # tiler = ImageSlicer(tiles_b2.shape, tile_size=(tile_size_h, tile_size_w),
            #                     tile_step=(tile_step, tile_step), weight="pyramid")

            tiler = ImageSlicer(tiles_b2.shape, tile_size=(tile_size_h, tile_size_w),
                                tile_step=(tile_step, tile_step), weight="pyramid")

            bh_merger = TileMerger(tiler.target_shape, 1, tiler.weight)
            uis_merger = TileMerger(tiler.target_shape, 1, tiler.weight)

            b2_tensors = [image_to_tensor(tile) for tile in tiler.split(tiles_b2)]
            b3_tensors = [image_to_tensor(tile) for tile in tiler.split(tiles_b3)]
            b4_tensors = [image_to_tensor(tile) for tile in tiler.split(tiles_b4)]
            b8_tensors = [image_to_tensor(tile) for tile in tiler.split(tiles_b8)]
            vv_tensors = [image_to_tensor(tile) for tile in tiler.split(tiles_vv)]
            vh_tensors = [image_to_tensor(tile) for tile in tiler.split(tiles_vh)]

            nun = 0
            for coords_batch, b2, b3, b4, b8, vv, vh in torch.utils.data.DataLoader(
                    list(zip(tiler.crops, b2_tensors, b3_tensors, b4_tensors, b8_tensors, vv_tensors, vh_tensors)),
                    batch_size=INFERENCE_BATCH_SIZE, pin_memory=True):
                img_sen1 = torch.cat([vv, vh], dim=1).float().to(device)

                img_sen2 = torch.cat([b2, b3, b4, b8], dim=1).float().to(device)

                pred_bh, pred_uis = model(img_sen1, img_sen2, True)

                pred_uis = pred_uis.argmax(dim=1)

                bh_merger.integrate_batch(pred_bh, coords_batch)
                uis_merger.integrate_batch(pred_uis, coords_batch)

                nun += 1

                if nun % 10 == 0:
                    print(img_name, nun)

            # bh_merger_image = bh_merger.merge()
            # uis_merger_image = uis_merger.merge()
            # # Adjust reshaping to reflect original image dimensions
            # pred_bh_np = bh_merger_image.cpu().detach().squeeze().numpy()
            # pred_uis_np = uis_merger_image.cpu().detach().squeeze().numpy()

            # Normalize accumulated mask and convert back to numpy
            bh_merger_image = np.moveaxis(to_numpy(bh_merger.merge()), 0, -1)
            bh_merger_image = tiler.crop_to_orignal_size(bh_merger_image)

            uis_merger_image = np.moveaxis(to_numpy(uis_merger.merge()), 0, -1)
            uis_merger_image = tiler.crop_to_orignal_size(uis_merger_image)

            pred_bh_np = bh_merger_image.squeeze()
            pred_uis_np = uis_merger_image.squeeze()

            pred_uis_binary_np = pred_uis_np > 0

            tif_arr, tiff_ds = read_geotiff(b2_path)

            zero_convert_NAN = True

            bh_save_path = os.path.join(bh_dir, img_name)
            write_geotiff(bh_save_path, pred_bh_np, tiff_ds, zero_convert_NAN=zero_convert_NAN, recolor=False)

            uis_save_path = os.path.join(uis_dir, img_name)
            write_geotiff(uis_save_path, pred_uis_np, tiff_ds, zero_convert_NAN=True)

            uis_binary_save_path = os.path.join(uis_binary_dir, img_name)

            write_geotiff(uis_binary_save_path, pred_uis_binary_np, tiff_ds, zero_convert_NAN=True)


if __name__ == "__main__":

    model = nn.Sequential()
    static_dict = torch.load("result/save_sir/SKNET_2_4_2022-12-15_50_.pkl", map_location='cpu')

    for name in static_dict:
        parameter = static_dict[name]
        print(name, parameter.numpy().shape)

    model.load_state_dict(static_dict, strict=True)  # 加载模型参数
    model = model.to(device='cpu')
