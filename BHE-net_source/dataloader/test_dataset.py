import logging
import os
import csv
import random
import numpy as np
from PIL import Image
import cv2

import matplotlib.pyplot as plt
from tqdm import tqdm
import torch
from torch.utils.data import Dataset

import torchvision.transforms as T
import albumentations as A

class ToTensor(object):
    """Convert ndarrays in sample to Tensors."""

    def __call__(self, sample):
        # swap color axis because
        # numpy image: H x W x C
        # torch image: C X H X W
        b2 = sample['b2']
        b3 = sample['b3']
        b4 = sample['b4']
        b8 = sample['b8']
        vv = sample['vv']
        vh = sample['vh']

        b2 = np.array(b2).astype(np.float32)
        b3 = np.array(b3).astype(np.float32)
        b4 = np.array(b4).astype(np.float32)
        b8 = np.array(b8).astype(np.float32)
        vv = np.array(vv).astype(np.float32)
        vh = np.array(vh).astype(np.float32)

        b2 = torch.from_numpy(b2).float()
        b3 = torch.from_numpy(b3).float()
        b4 = torch.from_numpy(b4).float()
        b8 = torch.from_numpy(b8).float()
        vv = torch.from_numpy(vv).float()
        vh = torch.from_numpy(vh).float()

        image_dict = {'b2': b2, 'b3': b3, 'b4': b4, 'b8': b8, 'vv': vv, 'vh': vh}
        return image_dict

def get_val_augmentation():
    composed_transforms = T.Compose([
        ToTensor()
    ])
    return composed_transforms


def img_resize(size, *images):
    resized_images = []
    for img in images:
        # 缩放图像
        resized_img = img.resize((size, size))
        resized_images.append(resized_img)

    return resized_images

#
def bgr2rgb(img):
    # in case of rgb images convert to from bgr to rgb
    if len(img.shape) == 3:
        img_rgb = img[:, :, ::-1]
    else:
        img_rgb = img
    return img_rgb

def read_data(index_file, img_dir):
    images_b2 = []
    images_b3 = []
    images_b4 = []
    images_b8 = []
    images_vv = []
    images_vh = []

    images_name = []
    with open(index_file, 'r', encoding='UTF-8') as fh:
        reader = csv.reader(fh)
        for line in reader:
            city_name = line[0]
            tile_name = line[1]

            b2 = os.path.join(img_dir, city_name, city_name + '_b2_DL', 'b2_' + tile_name)
            b3 = os.path.join(img_dir, city_name, city_name + '_b3_DL', 'b3_' + tile_name)
            b4 = os.path.join(img_dir, city_name, city_name + '_b4_DL', 'b4_' + tile_name)
            b8 = os.path.join(img_dir, city_name, city_name + '_b8_DL', 'b8_' + tile_name)
            vv = os.path.join(img_dir, city_name, city_name + '_VV_DL', 'vv_' + tile_name)
            vh = os.path.join(img_dir, city_name, city_name + '_VH_DL', 'vh_' + tile_name)

            images_b2.append(b2)
            images_b3.append(b3)
            images_b4.append(b4)
            images_b8.append(b8)
            images_vv.append(vv)
            images_vh.append(vh)
            images_name.append(city_name + '_' + tile_name)

    return images_name, images_b2, images_b3, images_b4, images_b8, images_vv, images_vh


class Testdataset(Dataset):
    def __init__(self, index_file, img_dir, resize=None, transform=None, augment=None):

        images_name, images_b2, images_b3, images_b4, images_b8, images_vv, images_vh= \
            read_data(index_file, img_dir)

        self.images_b2 = images_b2
        self.images_b3 = images_b3
        self.images_b4 = images_b4
        self.images_b8 = images_b8
        self.images_vv = images_vv
        self.images_vh = images_vh
        self.images_name = images_name

        self.img_dir = img_dir
        self.resize = resize
        self.transform = transform
        self.augment = augment

    def __len__(self):
        return len(self.images_b3)

    def __getitem__(self, i):
        img_name = self.images_name[i]
        b2_path, img_b2, img_b3, img_b4, img_b8, img_vv, img_vh = self.get_image(i)

        img_b2, img_b3, img_b4, img_b8, img_vv, img_vh = \
            self.preprocess(img_b2, img_b3, img_b4, img_b8, img_vv, img_vh)

        # Sentinel2光学数据、Sentinel1 SAR数据
        return img_b2, img_b3, img_b4, img_b8, img_vv, img_vh, img_name, b2_path

    def get_image(self, idx:int):

        b2_path, b3_path, b4_path, b8_path, vv_path, vh_path = \
            self.images_b2[idx],self.images_b3[idx],self.images_b4[idx],\
                self.images_b8[idx],self.images_vv[idx],self.images_vh[idx]

        img_b2 = cv2.imread(b2_path, cv2.IMREAD_UNCHANGED)
        img_b3 = cv2.imread(b3_path, cv2.IMREAD_UNCHANGED)
        img_b4 = cv2.imread(b4_path, cv2.IMREAD_UNCHANGED)
        img_b8 = cv2.imread(b8_path, cv2.IMREAD_UNCHANGED)
        img_vv = cv2.imread(vv_path, cv2.IMREAD_UNCHANGED)
        img_vh = cv2.imread(vh_path, cv2.IMREAD_UNCHANGED)

        # im_shape = img_b2.shape
        height = img_b2.shape[0]
        width = img_b2.shape[1]
        min_size = min(height, width)

        print('min_size: ', min_size)

        img_b2 = cv2.resize(img_b2, (min_size, min_size), interpolation=cv2.INTER_LINEAR)
        img_b3 = cv2.resize(img_b3, (min_size, min_size), interpolation=cv2.INTER_LINEAR)
        img_b4 = cv2.resize(img_b4, (min_size, min_size), interpolation=cv2.INTER_LINEAR)
        img_b8 = cv2.resize(img_b8, (min_size, min_size), interpolation=cv2.INTER_LINEAR)
        img_vv = cv2.resize(img_vv, (min_size, min_size), interpolation=cv2.INTER_LINEAR)
        img_vh = cv2.resize(img_vh, (min_size, min_size), interpolation=cv2.INTER_LINEAR)


        return b2_path, img_b2, img_b3, img_b4, img_b8, img_vv, img_vh

    def preprocess(self, img_b2, img_b3, img_b4, img_b8, img_vv, img_vh):

        ####只标准化
        maxb8= 1.4469000101089478
        minb8= 0.016200000420212746
        b8std= 0.06967487323859937
        meanb8= 0.15573851139390163
        maxb2= 1.1100000143051147
        minb2= 0.041999999433755875
        b2std= 0.02504830033552796
        meanb2= 0.13887002717847197
        maxb3= 1.228600025177002
        minb3= 0.029200000688433647
        b3std= 0.02702816873024951
        meanb3= 0.12237092260452842
        maxb4= 1.458299994468689
        minb4= 0.017500000074505806
        b4std= 0.04012980389187709
        meanb4= 0.1115794893766814
        maxvv= 39.737640380859375
        minvv= -50.0
        vvstd= 9.414333835144712
        meanvv= -15.40915998142092
        maxvh= 29.298410415649414
        minvh= -50.0
        vhstd= 9.993993388446894
        meanvh= -23.915761885939805

        img_b2[np.isnan(img_b2)] = 0
        img_b3[np.isnan(img_b3)] = 0
        img_b4[np.isnan(img_b4)] = 0
        img_b8[np.isnan(img_b8)] = 0
        img_vv[np.isnan(img_vv)] = 0
        img_vh[np.isnan(img_vh)] = 0

        # # 为什么像素值会出现负数呢？
        img_b2[img_b2 < 0] = 0
        # img_b2[img_b2>1.5]=1.5

        img_b3[img_b3 < 0] = 0
        # img_b3[img_b3>1.5]=1.5

        img_b4[img_b4 < 0] = 0
        # img_b4[img_b4>1.5]=1.5

        img_b8[img_b8 < 0] = 0
        # img_b8[img_b8>1.5]=1.5

        # img_vv[img_vv>100]=100
        img_vv[img_vv < -50] = -50

        # img_vh[img_vh>100]=100
        img_vh[img_vh < -50] = -50

        img_b2=(img_b2-meanb2)/b2std
        img_b3=(img_b3-meanb3)/b3std
        img_b4=(img_b4-meanb4)/b4std
        img_b8=(img_b8-meanb8)/b8std
        img_vv=(img_vv-meanvv)/vvstd
        img_vh=(img_vh-meanvh)/vhstd

        return img_b2, img_b3, img_b4, img_b8, img_vv, img_vh


if __name__ == '__main__':

    img_dir = r'E:\Project\building_height\Test_data'
    train__index_file = '../data_path/filter_train.csv'
    test_index_file = '../data_path/test.csv'

    test_augment = get_val_augmentation()
    # train_dataset = RSDataset(train__index_file, img_dir, resize=255,
    #                           transform=None, augment=train_augment)
    # val_dataset = RSDataset(val_index_file, img_dir, resize=255,
    #                           transform=None, augment=train_augment)

    test_dataset = Testdatset(test_index_file, img_dir, resize=None,
                              transform=None, augment=test_augment)

    # print(' len train dataset', str(len(train_dataset)))
    print(' len val dataset', str(len(test_dataset)))

    for i in tqdm(test_dataset):
        sen2, sen1, img_name = i
        print(img_name)
        a = 2

    # for i in tqdm(train_dataset):
    #     s2_img, s1_img, mask_bh, mask_uis = i
