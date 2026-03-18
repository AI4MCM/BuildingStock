import os
import warnings
import torch
import torch.multiprocessing
import torch.backends.cudnn as cudnn

from dataloader.test_dataset import Testdataset
from model.Unet import Unet_basic_plus_bySEnet
from utils.evaluator import getDevice

from utils.inference_bh import inference

warnings.filterwarnings('ignore')

device = getDevice()

# pretrained model weight path
weight_path = '/Users/parkseongjun/semitest/run/student_exp/checkpoints/best.pth'
# result save dir
save_dir = 'run/infer/'
# image path for inference
infer_data_path = 'data/infer_test/'
# image index file for inference
infer_index = 'data_path/infer_beijing.csv'

def main():
    cudnn.benchmark = True
    torch.multiprocessing.set_sharing_strategy('file_system')

    # create model
    # (uis_class=2 → 건물/배경 2채널)
    model = Unet_basic_plus_bySEnet(s1_band=2, s2_band=4, uis_class=2).to(device)

    checkpoint = torch.load(weight_path, map_location=device) 
    model.load_state_dict(checkpoint['net'])
    model.eval()

    infer_dataset = Testdataset(infer_index, infer_data_path, resize=None)

    # 여기서 inference 함수 내부에서 "pred_uis -> softmax -> 채널1 -> threshold"를 적용하도록 수정
    inference(model, save_dir, infer_dataset, tile_size_h=256, tile_size_w=256, tile_step=128)

    return


if __name__ == '__main__':
    main()