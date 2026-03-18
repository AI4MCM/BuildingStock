import os
import sys
import warnings
import argparse
import shutil
import numpy as np
from tqdm import tqdm
import torch
import torch.nn as nn
import torch.nn.functional as F
import torch.multiprocessing
from torch.optim import AdamW
from torch.optim.lr_scheduler import StepLR
import torch.backends.cudnn as cudnn
from torch.utils.data import DataLoader

# -----------------------
# 사용자 정의 모듈들
# -----------------------
from dataloader.na_dataset import get_dataset
from model.Unet import Unet_basic_plus_bySEnet
from loss.loss_function import calc_loss, dice_loss
from utils.strategy import setup_seed
from utils.logger import CompleteLogger
from utils.lr_scheduler import get_lr
from utils.evaluator import REL, LOSS_OR, LOSS_OR_2, LOSS_OR_3

warnings.filterwarnings('ignore')
if torch.cuda.is_available():
    device = torch.device("cuda")
elif torch.backends.mps.is_available():
    device = torch.device("mps")
    print("Using MPS (Apple Silicon)")
else:
    raise RuntimeError("No GPU backend available (CUDA or MPS).")

def main(args: argparse.Namespace):
    # -------------------------------
    # Logger 생성
    # -------------------------------
    logger = CompleteLogger(args, args.phase)
    print(args)

    # 시드 고정
    if args.seed is not None:
        setup_seed(args.seed)

    cudnn.benchmark = True
    torch.multiprocessing.set_sharing_strategy('file_system')

    # -------------------------------
    # 모델 / 옵티마 / LR 스케줄러
    # -------------------------------
    model = Unet_basic_plus_bySEnet(s1_band=args.s1_band, s2_band=args.s2_band).to(device)
    optimizer = AdamW(model.parameters(), lr=args.lr, weight_decay=args.wd)
    lr_scheduler = StepLR(optimizer, step_size=10, gamma=0.95)

    # segmentation loss
    criterion = nn.CrossEntropyLoss().to(device)

    # -------------------------------
    # 데이터셋 로드
    # -------------------------------
    train_dataset, val_dataset = get_dataset(args)
    print('len(train_dataset) =', len(train_dataset))
    print('len(val_dataset)   =', len(val_dataset))

    train_loader = DataLoader(
        train_dataset,
        shuffle=True,
        num_workers=args.workers,
        batch_size=args.batch_size,
        drop_last=False,
        pin_memory=False
    )
    val_loader = DataLoader(
        val_dataset,
        shuffle=False,
        num_workers=args.workers,
        batch_size=args.val_batch_size,
        drop_last=False,
        pin_memory=False
    )

    # -------------------------------
    # 초기값 설정
    # -------------------------------
    args.best_pred = 1000
    no_improvement_count = 0

    # -------------------------------
    # Resume 옵션 처리
    # -------------------------------
    if args.resume:
        checkpoint_path = logger.get_checkpoint_path('latest')
        if not os.path.exists(checkpoint_path):
            print(f"[경고] Resume 옵션이 켜졌으나 체크포인트 {checkpoint_path}가 없습니다.")
        else:
            print(f"[Resume] 로드: {checkpoint_path}")
            checkpoint = torch.load(checkpoint_path, map_location=device)

            model.load_state_dict(checkpoint['net'])
            optimizer.load_state_dict(checkpoint['optimizer'])
            lr_scheduler.load_state_dict(checkpoint['lr_scheduler'])

            args.start_epoch = checkpoint['epoch'] + 1
            args.best_pred = checkpoint['best_accuracy']

            print('Resume training from epoch:', args.start_epoch,
                  'best_rmse=', args.best_pred)

    # -------------------------------
    # Training
    # -------------------------------
    if args.phase == 'train':
        for epoch in range(args.start_epoch, args.epochs + 1):
            # (1) train one epoch
            train(train_loader, model, criterion, optimizer, lr_scheduler, epoch, args)

            # (2) validation
            acc1 = validate(val_loader, model, criterion, args, device, epoch)

            # (3) checkpoint 저장
            checkpoint = {
                "net": model.state_dict(),
                'optimizer': optimizer.state_dict(),
                "epoch": epoch,
                'lr_scheduler': lr_scheduler.state_dict(),
                'best_accuracy': acc1
            }
            torch.save(checkpoint, logger.get_checkpoint_path('latest'))

            if acc1 < args.best_pred:
                args.best_pred = acc1
                shutil.copy(logger.get_checkpoint_path('latest'), logger.get_checkpoint_path('best'))
                no_improvement_count = 0
            else:
                no_improvement_count += 1

            print(f"Epoch {epoch} / Best RMSE: {args.best_pred:.4f} / "
                  f"Current RMSE: {acc1:.4f} / No Improvement: {no_improvement_count}")

            # (4) Early stopping
            if no_improvement_count >= args.early_stop_patience:
                print(f"[Early Stopping] No improvement for {args.early_stop_patience} epochs. Stop training.")
                break

    logger.close()

def train(train_loader: DataLoader, model: nn.Module, criterion: nn.Module,
          optimizer: torch.optim.Optimizer, lr_scheduler,
          epoch: int, args: argparse.Namespace):

    model.train()

    for i, data in enumerate(tqdm(train_loader, desc=f"Train Epoch {epoch}/{args.epochs}")):
        optimizer.zero_grad()

        s1_img, s2_img, mask_bh, mask_uis, img_name = data
        s1_img = s1_img.float().to(device)
        s2_img = s2_img.float().to(device)
        mask_bh = mask_bh.float().to(device)
        mask_uis = mask_uis.long().to(device)

        pred_bh, pred_uis = model(s1_img, s2_img)

        # mask_bh > 3 인 부분에 대해서만 local loss
        mask_bh_gt3 = torch.where(mask_bh > 3, torch.ones_like(mask_bh), torch.zeros_like(mask_bh))
        pred_bh_mask = pred_bh * mask_bh_gt3

        loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
        loss_mse_local = F.mse_loss(pred_bh_mask, mask_bh, reduction='mean')
        loss_uis = criterion(pred_uis, mask_uis)

        loss = (args.uis_weight * loss_uis
                + args.local_bh_weight * loss_mse_local
                + args.bh_weight * loss_mse)

        loss.backward()
        optimizer.step()

    lr_scheduler.step()

def validate(val_loader, model, criterion, args, device, epoch):
    model.eval()
    epoch_rmse_loss = 0

    with torch.no_grad():
        for ind, data in enumerate(tqdm(val_loader, desc=f"Val Epoch {epoch}/{args.epochs}")):
            s1_img, s2_img, mask_bh, mask_uis, img_name = data
            s1_img = s1_img.float().to(device)
            s2_img = s2_img.float().to(device)
            mask_bh = mask_bh.float().to(device)
            mask_uis = mask_uis.long().to(device)

            pred_bh, pred_uis = model(s1_img, s2_img)

            # RMSE 계산
            loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
            epoch_rmse_loss += loss_mse.item()

    epoch_RMSE = np.sqrt(epoch_rmse_loss)
    print(f"Validation RMSE for Epoch {epoch}: {epoch_RMSE:.4f}")
    return epoch_RMSE

if __name__ == '__main__':
    parser = argparse.ArgumentParser(description='Code for Building Height Estimate')

    # ----------------------------
    # dataset parameters
    # ----------------------------
    parser.add_argument('--log', default='run/na_exp/',
                        help='logger folder path')
    parser.add_argument('--resume', action='store_true',
                        help='resume from latest checkpoint')

    parser.add_argument('--data-path', metavar='DIR', default='data/park/',
                        help='dataset dir')
    parser.add_argument('--train-index', type=str, default='data_path/ntraining_data_cbw_30.csv',
                        help='train index file path')
    parser.add_argument('--val-index', type=str, default='data_path/nvalidation_data_cbw.csv',
                        help='val index file path')
    parser.add_argument('--data-name', type=str, default='default',
                        help='dataset name')
    parser.add_argument('--uis-name', type=str, default='cbra',
                        help='building footprint dataset')

    # ----------------------------
    # model parameters
    # ----------------------------
    parser.add_argument('--s1-band', default=2, type=int,
                        help='the band number of sentinel1 data')
    parser.add_argument('--s2-band', default=4, type=int,
                        help='the band number of sentinel2 data')
    parser.add_argument('--num-class', type=int, default=2,
                        help='numbers of class')

    parser.add_argument('--epochs', default=200, type=int, metavar='N',
                        help='number of total epochs to run')
    parser.add_argument('-i', '--start-epoch', default=1, type=int,
                        help='Number of start epoch')
    parser.add_argument('--batch-size', default=8, type=int,
                        metavar='N', help='mini-batch size')
    parser.add_argument('--val-batch-size', default=8, type=int,
                        metavar='N', help='mini-batch size for val')

    parser.add_argument('--lr', type=float, default=0.001, metavar='LR',
                        help='initial learning rate')
    parser.add_argument('--momentum', type=float, default=0.9,
                        metavar='M', help='momentum')
    parser.add_argument('--wd', '--weight-decay', type=float, default=1e-4,
                        metavar='M', help='weight decay')
    parser.add_argument('--lr-gamma', default=0.0003, type=float,
                        help='parameter for lr scheduler')
    parser.add_argument('--lr-decay', default=0.75, type=float,
                        help='parameter for lr scheduler')

    parser.add_argument('--uis-weight', default=30, type=float,
                        help='weight for segmentation loss')
    parser.add_argument('--local-bh-weight', default=0.5, type=float,
                        help='weight for local regression loss')
    parser.add_argument('--bh-weight', default=1, type=float,
                        help='weight for regression loss')

    parser.add_argument('--plot-freq', default=1, type=int,
                        help='print frequency')

    parser.add_argument('--workers', default=4, type=int, metavar='N',
                        help='number of data loading workers')

    # ----------------------------
    # Early stopping
    # ----------------------------
    parser.add_argument('--early-stop-patience', default=1000, type=int,
                        help='number of consecutive epochs without improvement before early stopping')
    parser.add_argument('--seed', default=0, type=int,
                        help='seed for initializing training.')
    parser.add_argument('--per-class-eval', action='store_true',
                        help='whether output per-class accuracy during evaluation')

    parser.add_argument("--phase", type=str, default='train',
                        choices=['train', 'test', 'analysis'],
                        help="train, test, or analysis")

    args = parser.parse_args()
    main(args)