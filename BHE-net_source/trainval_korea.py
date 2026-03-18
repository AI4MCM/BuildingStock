import os
import sys
import warnings
import argparse
import shutil
import numpy as np
from torch import autograd
from tqdm import tqdm
import torch
import torch.nn as nn
import torch.nn.functional as F
import torch.multiprocessing
from torch.optim import SGD, AdamW
from torch.optim.lr_scheduler import LambdaLR, StepLR
import torch.backends.cudnn as cudnn
from torch.utils.data import DataLoader

import utils.evaluator
from dataloader.train_dataset_korea import get_dataset
from model.Unet import Unet_basic_plus_bySEnet
from loss.loss_function import calc_loss, dice_loss
from utils.strategy import setup_seed
from utils.logger import CompleteLogger
from utils.lr_scheduler import get_lr
from utils.evaluator import REL, LOSS_OR, LOSS_OR_2, LOSS_OR_3

warnings.filterwarnings('ignore')
device = utils.evaluator.getDevice()

# for NaN error (slowing down the model)
# autograd.set_detect_anomaly(True)


def main(args: argparse.Namespace):
    logger = CompleteLogger(args, args.phase)
    print(args)

    if args.seed is not None:
        setup_seed(args.seed)

    # Enable cuDNN benchmark mode for improved performance
    cudnn.benchmark = True

    # Set sharing strategy for multiprocessing
    torch.multiprocessing.set_sharing_strategy('file_system')

    # create model
    model = Unet_basic_plus_bySEnet(s1_band=args.s1_band, s2_band=args.s2_band).to(device)

    # define optimizer and lr scheduler
    optimizer = AdamW(model.parameters(), lr=args.lr, weight_decay=args.wd)
    lr_scheduler = StepLR(optimizer, step_size=10, gamma=0.95)
    # define loss function
    criterion = nn.CrossEntropyLoss().to(device)


    train_dataset, val_dataset = get_dataset(args)


    # train_loader = DataLoader(train_dataset, shuffle=True, num_workers=args.workers,
    #                           batch_size=args.batch_size, drop_last=True, pin_memory=True)
    # val_loader = DataLoader(val_dataset, shuffle=False, num_workers=args.workers,
    #                         batch_size=args.val_batch_size, drop_last=True, pin_memory=True)

    # DataLoader parameters
    loader_params = {
        "shuffle": True,
        "num_workers": args.workers,
        "drop_last": True,
        "pin_memory": True,
        #"prefetch_factor": 2,  # Increase this factor if necessary
        # "persistent_workers": True  # Helps to maintain workers across multiple epochs
    }

    # Create data loaders
    train_loader = DataLoader(train_dataset, batch_size=args.batch_size, **loader_params)
    val_loader = DataLoader(val_dataset, batch_size=args.val_batch_size, **loader_params)



    args.best_pred = 1000

    if args.resume:
        checkpoint = torch.load(logger.get_checkpoint_path('latest'), map_location= device)
        model.load_state_dict(checkpoint['net'])
        args.start_epoch = checkpoint['epoch']+1
        optimizer.load_state_dict(checkpoint['optimizer'])
        lr_scheduler.load_state_dict(checkpoint['lr_scheduler'])
        args.best_pred = checkpoint['best_accuracy']
        print('Restore the model and start breakpoint training..... start from epoch:', args.start_epoch)

    if args.phase == 'train':

        for epoch in range(args.start_epoch, args.epochs+1):


            # train for one epoch
            train(train_loader, model, criterion, optimizer, lr_scheduler, epoch, args)
            # evaluate on validation set
            acc1 = validate(val_loader, model, criterion, args, device, epoch, logger)
            print("best acc:", args.best_pred, " epoch acc:", acc1)

            # remember best acc@1 and save checkpoint
            checkpoint = {
                "net": model.state_dict(),
                'optimizer': optimizer.state_dict(),
                "epoch": epoch,
                'lr_scheduler': lr_scheduler.state_dict(),
                'best_accuracy': acc1
            }
            torch.save(checkpoint, logger.get_checkpoint_path('latest'))

            print(f'Epoch {epoch + 1}: Learning rate is set to {optimizer.param_groups[0]["lr"]}')

            if acc1 < args.best_pred:
                shutil.copy(logger.get_checkpoint_path('latest'), logger.get_checkpoint_path('best'))

    logger.close()


def train(train_loader: DataLoader, model: nn.Module, criterion: nn.Module,
          optimizer: torch.optim.Optimizer, lr_scheduler,
          epoch: int, args: argparse.Namespace):

    model.train()


    lrs = []
    for i, data in enumerate(tqdm(train_loader, desc="Train Epoch %d/%d" % (epoch, args.epochs))):

        optimizer.zero_grad()

        s1_img, s2_img, mask_bh, mask_uis, img_name = data

        # Move data to device
        #s2_img = s2_img.float().to(device=device)
        #s1_img = s1_img.float().to(device=device)
        #mask_bh = mask_bh.float().to(device=device)
        # mask_uis = mask_uis.long().to(device=device)

        s2_img = s2_img.to(device=device, dtype=torch.float)
        s1_img = s1_img.to(device=device, dtype=torch.float)
        mask_bh = mask_bh.to(device=device, dtype=torch.float)
        mask_uis = mask_uis.to(device=device, dtype=torch.long)

        # Forward pass
        pred_bh, pred_uis = model(s1_img, s2_img)

        # only for debugging
        # if(np.isnan(pred_bh.cpu().detach().numpy()).any()):
        #     print('WARNING: NaN prediction causes non-finite loss, ending training ')
        #     print(pred_bh)
        #     print(img_name)
        #     exit(1)


        mask_bh_gt3 = torch.where(mask_bh > 3, torch.ones_like(mask_bh), torch.zeros_like(mask_bh))
        pred_bh_mask = torch.mul(mask_bh_gt3, pred_bh)


        # Loss calculation
        loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
        loss_mse_local = F.mse_loss(pred_bh_mask, mask_bh, reduction='mean')
        loss_uis = F.cross_entropy(pred_uis, mask_uis)

        loss = args.uis_weight * loss_uis + \
               args.local_bh_weight * loss_mse_local + \
               args.bh_weight * loss_mse

        # Backward pass and optimization
        loss.backward()

        # Update model parameters
        optimizer.step()

        lrs.append(get_lr(optimizer)) # Store learning rate

        print("loss")
        print(loss_mse)
        print(loss_mse_local)
        print(loss_uis)
        # print(loss)

        if not torch.isfinite(loss):
            print('WARNING: non-finite loss, ending training ')
            print(img_name)
            exit(1)


    lr_scheduler.step()


def validate(val_loader, model, criterion, args, device, epoch, logger):

    model.eval()
    epoch_rmse_loss = 0

    with torch.no_grad():
        for ind, data in enumerate(tqdm(val_loader, desc="Val Epoch %d/%d" % (epoch, args.epochs))):
            s1_img, s2_img, mask_bh, mask_uis, img_name = data

            s2_img = s2_img.float().to(device=device)
            s1_img = s1_img.float().to(device=device)
            mask_bh = mask_bh.float().to(device=device)
            mask_uis = mask_uis.long().to(device=device)

            pred_bh, pred_uis = model(s1_img, s2_img)

            # if (np.isnan(pred_bh.cpu().detach().numpy()).any()):
            #     print('WARNING: NaN prediction causes non-finite loss, ending training ')
            #     print(pred_bh)
            #     print(img_name)
            #     exit(1)

            mask_bh_gt3 = torch.where(mask_bh > 3, torch.ones_like(mask_bh), torch.zeros_like(mask_bh))
            pred_bh_mask = torch.mul(mask_bh_gt3, pred_bh)

            loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
            loss_mse_local = F.mse_loss(pred_bh_mask, mask_bh, reduction='mean')
            loss_uis = F.cross_entropy(pred_uis, mask_uis)

            loss = args.uis_weight * loss_uis + \
                   args.local_bh_weight * loss_mse_local + \
                   args.bh_weight * loss_mse

            if not torch.isfinite(loss):
                print('WARNING: non-finite loss, ending validation ')
                print(img_name)
                exit(1)

            # local_rel = REL(pred_bh_mask, mask_bh)
            # rel = REL(pred_bh, mask_bh)
            # los_or1 = LOSS_OR(pred_bh, mask_bh)
            # los_or2 = LOSS_OR_2(pred_bh, mask_bh)
            # los_or3 = LOSS_OR_3(pred_bh, mask_bh)

            # pred_uis_np = torch.sigmoid(pred_uis).cpu().detach().numpy()
            # pred_uis_np[pred_uis_np <= 0.5] = 0
            # pred_uis_np[pred_uis_np > 0.5] = 1

            epoch_rmse_loss += loss_mse.item()

        epoch_RMSE = np.sqrt(epoch_rmse_loss)
        print("epoch_RMSE=")
        print(epoch_RMSE)


        return epoch_RMSE



if __name__ == '__main__':
    parser = argparse.ArgumentParser(description='Code for Building Height Estimate')
    # dataset parameters
    parser.add_argument('--log', default='run/exp/', help='logger')
    parser.add_argument('--resume', action='store_true', help='resume checkpoint')

    parser.add_argument('--data-path', metavar='DIR',
                        default='data/cai/',
                        help='dataset dir')
    parser.add_argument('--train-index', type=str, default='data_path/ntraining_data_cbw_30.csv',
                        help='train index file path')
    parser.add_argument('--val-index', type=str, default='data_path/nvalidation_data_cbw.csv',
                        help='val index file path')
    parser.add_argument('--data-name', type=str, default='default',
                        help='dataset name ')
    parser.add_argument('--uis-name', type=str, default='footprint',
                        help='building footprint dataset ')

    # model parameters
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
    parser.add_argument('--batch-size', default=32, type=int,
                        metavar='N',
                        help='mini-batch size (default: 32)')
    parser.add_argument('--val-batch-size', default=4, type=int,
                        metavar='N',
                        help='mini-batch size (default: 4)')

    parser.add_argument('--lr', type=float, default=0.001, metavar='LR',
                        help='learning rate (default: 0.001)')
    parser.add_argument('--momentum', type=float, default=0.9,
                        metavar='M', help='momentum (default: 0.9)')
    parser.add_argument('--wd', '--weight-decay', type=float, default=1e-4,
                        metavar='M', help='w-decay (default: 1e-4)')
    parser.add_argument('--lr-gamma', default=0.0003, type=float, help='parameter for lr scheduler')
    parser.add_argument('--lr-decay', default=0.75, type=float, help='parameter for lr scheduler')

    parser.add_argument('--uis-weight', default=30, type=float, help='weight for segmentation loss')
    parser.add_argument('--local-bh-weight', default=0.5, type=float, help='weight for local regression loss')
    parser.add_argument('--bh-weight', default=1, type=float, help='weight for regression loss')

    parser.add_argument('--plot-freq', default=1, type=int,
                        metavar='N', help='print frequency (default: 10)')

    parser.add_argument('--workers', default=4, type=int, metavar='N',
                        help='number of data loading workers (default: 4)')
    parser.add_argument('--seed', default=1978, type=int,
                        help='seed for initializing training. ')
    parser.add_argument('--per-class-eval', action='store_true',
                        help='whether output per-class accuracy during evaluation')
    parser.add_argument("--phase", type=str, default='train', choices=['train', 'test', 'analysis'],
                        help="When phase is 'test', only test the model."
                             "When phase is 'analysis', only analysis the model.")
    args = parser.parse_args()
    main(args)