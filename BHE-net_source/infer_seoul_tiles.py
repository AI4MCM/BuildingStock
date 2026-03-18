import os
import warnings
import torch
import torch.multiprocessing
import torch.backends.cudnn as cudnn

from dataloader.test_dataset_korea import Testdataset
from model.Unet import Unet_basic_plus_bySEnet

from utils.inference_bh import inference

from utils.evaluator import getDevice


warnings.filterwarnings('ignore')

device = getDevice()
# pretrained model weight path
weight_path = 'run/big/checkpoints/best.pth'
# result save dir
save_dir = 'run/infer_seoul/'
# image path for inference
# infer_data_path = '/home/seo-b/DATA_BHE-net/data/seoul/2023'
infer_data_path = 'data/seoul/2023'
# image index file for inference
infer_index = 'data_path/infer_seoul_entire2023.csv'

def main():
    cudnn.benchmark = True
    torch.multiprocessing.set_sharing_strategy('file_system')

    # create model
    model = Unet_basic_plus_bySEnet(s1_band=2, s2_band=4, uis_class=2).to(device)
    checkpoint = torch.load(weight_path, map_location= device)
    model.load_state_dict(checkpoint['net'])
    model.eval()


    infer_dataset = Testdataset(infer_index, infer_data_path, resize=None)
    inference(model, save_dir, infer_dataset, tile_size_h=256, tile_size_w=256, tile_step=128)  # 128
    return


if __name__ == '__main__':
    main()
