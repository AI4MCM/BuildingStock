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

from dataloader.student_dataset import get_dataset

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
    print("Using MPS device")
else:
    raise RuntimeError("No GPU backend available (CUDA or MPS).")

def main(args: argparse.Namespace):
    # logger 설정
    logger = CompleteLogger(args, args.phase)
    print(args)

    # seed 고정(재현성)
    if args.seed is not None:
        setup_seed(args.seed)

    cudnn.benchmark = True
    torch.multiprocessing.set_sharing_strategy('file_system')

    # 모델 생성
    model = Unet_basic_plus_bySEnet(s1_band=args.s1_band, s2_band=args.s2_band).to(device)

    # optimizer, lr_scheduler
    optimizer = AdamW(model.parameters(), lr=args.lr, weight_decay=args.wd)
    lr_scheduler = StepLR(optimizer, step_size=10, gamma=0.95)

    # loss function 예: CrossEntropy + MSE 등
    criterion = nn.CrossEntropyLoss().to(device)

    # Dataset & Dataloader
    train_dataset, val_dataset = get_dataset(args)  # pseudo+real 라벨 데이터 합쳐진 경로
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

    args.best_pred = 1e6
    no_improvement_count = 0  # early stopping용

    # (resume) 모델 재시작 옵션
    if args.resume:
        checkpoint = torch.load(logger.get_checkpoint_path('latest'), map_location=device)
        model.load_state_dict(checkpoint['net'])
        args.start_epoch = checkpoint['epoch'] + 1
        optimizer.load_state_dict(checkpoint['optimizer'])
        lr_scheduler.load_state_dict(checkpoint['lr_scheduler'])
        args.best_pred = checkpoint['best_accuracy']
        print('Resume Training. start from epoch:', args.start_epoch)

    # 학습 모드
    if args.phase == 'train':
        for epoch in range(args.start_epoch, args.epochs + 1):
            train(train_loader, model, criterion, optimizer, lr_scheduler, epoch, args)
            acc1 = validate(val_loader, model, criterion, args, device, epoch, logger)

            # checkpoint 저장
            checkpoint = {
                "net": model.state_dict(),
                'optimizer': optimizer.state_dict(),
                "epoch": epoch,
                'lr_scheduler': lr_scheduler.state_dict(),
                'best_accuracy': acc1
            }
            torch.save(checkpoint, logger.get_checkpoint_path('latest'))

            # best 갱신 시 복사
            if acc1 < args.best_pred:
                args.best_pred = acc1
                shutil.copy(logger.get_checkpoint_path('latest'), logger.get_checkpoint_path('best'))
                no_improvement_count = 0
            else:
                no_improvement_count += 1

            print(f"Epoch {epoch} / Best RMSE: {args.best_pred:.4f} / Current RMSE: {acc1:.4f} / No Improvement: {no_improvement_count}")

            # Early stopping
            if no_improvement_count >= args.early_stop_patience:
                print(f"[Early Stopping] {args.early_stop_patience} epochs 동안 개선 없어서 중단.")
                break

    elif args.phase == 'test':
        validate(val_loader, model, criterion, args, device, 0, logger, is_test=True)

    logger.close()

def train(train_loader: DataLoader, model: nn.Module, criterion: nn.Module,
          optimizer: torch.optim.Optimizer, lr_scheduler, epoch: int, args: argparse.Namespace):

    model.train()

    for i, data in enumerate(tqdm(train_loader, desc=f"Train Epoch {epoch}/{args.epochs}")):
        optimizer.zero_grad()

        s1_img, s2_img, mask_bh, mask_uis, img_name = data
        s2_img = s2_img.float().to(device=device)
        s1_img = s1_img.float().to(device=device)
        mask_bh = mask_bh.float().to(device=device)
        mask_uis = mask_uis.long().to(device=device)

        pred_bh, pred_uis = model(s1_img, s2_img)

        mask_bh_gt3 = torch.where(mask_bh > 3, torch.ones_like(mask_bh), torch.zeros_like(mask_bh))
        pred_bh_mask = torch.mul(mask_bh_gt3, pred_bh)

        # Losses
        loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
        loss_mse_local = F.mse_loss(pred_bh_mask, mask_bh, reduction='mean')
        loss_uis = F.cross_entropy(pred_uis, mask_uis)

        loss = args.uis_weight * loss_uis \
               + args.local_bh_weight * loss_mse_local \
               + args.bh_weight * loss_mse

        loss.backward()
        optimizer.step()

    lr_scheduler.step()

def validate(val_loader, model, criterion, args, device, epoch, logger, is_test=False):
    model.eval()
    epoch_rmse_loss = 0
    with torch.no_grad():
        for ind, data in enumerate(tqdm(val_loader, desc=f"Val Epoch {epoch}/{args.epochs}")):
            s1_img, s2_img, mask_bh, mask_uis, img_name = data

            s1_img = s1_img.float().to(device=device)
            s2_img = s2_img.float().to(device=device)
            mask_bh = mask_bh.float().to(device=device)
            mask_uis = mask_uis.long().to(device=device)

            pred_bh, pred_uis = model(s1_img, s2_img)

            # RMSE
            loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
            epoch_rmse_loss += loss_mse.item()

        epoch_RMSE = np.sqrt(epoch_rmse_loss)
        if not is_test:
            print(f"[Validation] Epoch={epoch}  RMSE={epoch_RMSE:.4f}")
        else:
            print(f"[Test] RMSE={epoch_RMSE:.4f}")

    return epoch_RMSE


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description='Student Model Training')

    # ★ student용 데이터 경로(이미 pseudo label + real label이 합쳐진 폴더)
    parser.add_argument('--data-path',
                        default='/Users/parkseongjun/semitest/data/park/',
                        help='dataset folder that includes both pseudo labels & real labels')

    parser.add_argument('--train-index', type=str, default='data_path/ntraining_data_cbw_30.csv',
                        help='CSV for training data (pseudo + real)')  
    parser.add_argument('--val-index', type=str, default='data_path/nvalidation_data_cbw.csv',
                        help='CSV for validation data')
    parser.add_argument('--log', default='run/student_exp/', help='logger folder')
    parser.add_argument('--resume', action='store_true', help='resume checkpoint')
    parser.add_argument('--phase', type=str, default='train', choices=['train', 'test', 'analysis'])
    parser.add_argument('--seed', type=int, default=0, help='random seed')

    # Dataset 요구 인자
    parser.add_argument('--uis-name', type=str, default='cbra',
                        help='Building footprint dataset (cbra/wsf etc.)')
    parser.add_argument('--data-name', type=str, default='default',
                        help='Data name (e.g., default, cai)')

    # model params
    parser.add_argument('--s1-band', default=2, type=int, help='sentinel1 band')
    parser.add_argument('--s2-band', default=4, type=int, help='sentinel2 band')
    parser.add_argument('--num-class', type=int, default=2, help='segmentation class count')

    # optimization params
    parser.add_argument('--epochs', default=200, type=int)
    parser.add_argument('--start-epoch', default=1, type=int)
    parser.add_argument('--batch-size', default=8, type=int)
    parser.add_argument('--val-batch-size', default=8, type=int)
    parser.add_argument('--lr', type=float, default=0.001)
    parser.add_argument('--wd', '--weight-decay', type=float, default=1e-4, metavar='M')
    parser.add_argument('--uis-weight', default=30, type=float)
    parser.add_argument('--local-bh-weight', default=0.5, type=float)
    parser.add_argument('--bh-weight', default=1, type=float)
    parser.add_argument('--workers', default=4, type=int)

    # early stopping
    parser.add_argument('--early-stop-patience', default=1000, type=int)

    args = parser.parse_args()
    main(args)