import argparse
import os
import warnings
import torch
import torch.multiprocessing
import torch.backends.cudnn as cudnn

# from dataloader.test_dataset_korea import Testdataset
from dataloader.test_dataset_tile import Testdataset
from model.SegFormer_b3 import BoostedSegFormer

from model.Unet import Unet_basic_plus_bySEnet
from model.Swin2Unet import SwinV2Unet

from utils.inference_bh import inference

from utils.evaluator import getDevice
from utils.logger import CompleteLogger

warnings.filterwarnings('ignore')

device = getDevice()
# pretrained model weight path
# weight_path = 'run/korea_cities/checkpoints/korea_cities_best_15Mar2025_BHquality.pth' # bad
# weight_path = 'run/korea_bhqual_cities_mac/checkpoints/latest_RMSE8.0_BH0.7.pth' # bad
# weight_path = 'run/korea_cities/checkpoints/korea_cities_best_14Mar2025_morefootprint.pth'
# weight_path = 'run/korea_bhqual_all_linux/checkpoints/best_RMSE7_BH0.7.pth' # current best (24 Mar 2025)
# weight_path = 'run/korea_bhqual_50/checkpoints/best_bhqual50_RMSE4.3_final_2.pth'
# weight_path = 'run/korea_bhqual_30/checkpoints/latest.pth'
# weight_path = 'run/korea_bhqual_50_swin2_mac/checkpoints/latest.pth'

# weight_path = 'run/korea_bhqual_50_tf_b4/checkpoints/latest.pth'
# weight_path = 'run/korea_bh50_su_seoul/checkpoints/best.pth'

#weight_path = 'run/korea_bhqual_all_linux/checkpoints/latest.pth'

# result save dir
save_dir = 'run/korea_bhqual_all_linux/infer/'
# image path for inference
# infer_data_path = '/home/seo-b/DATA_BHE-net/data/seoul/2023'
# infer_data_path = 'data/seoul/2023'
infer_data_path = '~/DATA_RemoteSensing/Sentinel_2015-2023/EPSG5179/'

# image index file for inference
infer_index = 'data_path/infer_korea_entire2023.csv'
# infer_index = 'data_path/infer_seoul_entire2023.csv'

def main(args: argparse.Namespace):

    print(args)

    cudnn.benchmark = True
    torch.multiprocessing.set_sharing_strategy('file_system')



    # create model
    # model = Unet_basic_plus_bySEnet(s1_band=2, s2_band=4, uis_class=2).to(device)
    if (args.model_name == "unet"):
        model = Unet_basic_plus_bySEnet(s1_band=args.s1_band, s2_band=args.s2_band, uis_class=args.num_class).to(device)
    elif (args.model_name == "segb3"):
        model = BoostedSegFormer(s1_band=args.s1_band, s2_band=args.s2_band, uis_class=args.num_class).to(device)
    elif (args.model_name == "swin2"):
        model = SwinV2Unet(s1_band=args.s1_band, s2_band=args.s2_band, uis_class=args.num_class).to(device)


    checkpoint = torch.load(args.weight_path, map_location= device)
    model.load_state_dict(checkpoint['net'])

    model.eval()


    infer_dataset = Testdataset(infer_index, infer_data_path, resize=None)

    tile_size = args.tile_size
    inference(model, save_dir, infer_dataset, tile_size_h=tile_size, tile_size_w=tile_size, tile_step=int(tile_size/2))  # 128
    return



if __name__ == '__main__':
    parser = argparse.ArgumentParser(description='Code for Building Height Inference')

    # model parameters
    parser.add_argument('--model-name', type=str, default='unet', choices=['unet', 'segb3', 'swin2'],
                        help='model name ')
    parser.add_argument('--s1-band', default=2, type=int,
                        help='the band number of sentinel1 data')
    parser.add_argument('--s2-band', default=4, type=int,
                        help='the band number of sentinel2 data')
    parser.add_argument('--num-class', type=int, default=2,
                        help='numbers of class')
    parser.add_argument('--tile-size', type=int, default=256,
                        help='size of tile')
    parser.add_argument('--weight-path', type=str, default='run/korea_bh50_tf_b3_seoul/checkpoints/latest.pth',
                        help='trained weight path')

    args = parser.parse_args()
    main(args)