import warnings
import argparse
import shutil
import numpy as np
from tqdm import tqdm
import torch
import torch.nn as nn
import torch.nn.functional as F
import torch.multiprocessing
from torch.optim import SGD, AdamW
from torch.optim.lr_scheduler import LambdaLR, StepLR
import torch.backends.cudnn as cudnn
from torch.utils.data import DataLoader

import time
import gc

import utils.evaluator
from dataloader.train_dataset_tile import get_dataset

from model.Unet import Unet_basic_plus_bySEnet
from model.SegFormer_b3 import BoostedSegFormer

# from loss.loss_function import calc_loss, dice_loss
from utils.strategy import setup_seed
from utils.logger import CompleteLogger
from utils.lr_scheduler import get_lr
# from utils.evaluator import REL, LOSS_OR, LOSS_OR_2, LOSS_OR_3

import torch.multiprocessing as mp


warnings.filterwarnings('ignore')
device = utils.evaluator.getDevice()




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
    # model = Unet_basic_plus_bySEnet(s1_band=2, s2_band=4, uis_class=2).to(device)
    if (args.model_name == "unet"):
        model = Unet_basic_plus_bySEnet(s1_band=args.s1_band, s2_band=args.s2_band, uis_class=args.num_class).to(device)
    elif (args.model_name == "segb3"):
        model = BoostedSegFormer(s1_band=args.s1_band, s2_band=args.s2_band, uis_class=args.num_class).to(device)
    # elif (args.model_name == "swin2"):
    #     model = SwinV2Unet(s1_band=args.s1_band, s2_band=args.s2_band, uis_class=args.num_class).to(device)



    # define optimizer and lr scheduler
    optimizer = AdamW(model.parameters(), lr=args.lr, weight_decay=args.wd)
    lr_scheduler = StepLR(optimizer, step_size=10, gamma=0.95)
    # define loss function
    criterion = nn.CrossEntropyLoss().to(device)


    # Create a shared dictionary using Manager
    manager = mp.Manager()
    shared_dict = manager.dict()     # Cache for storing image data across instances



    train_dataset, val_dataset = get_dataset(args, shared_dict)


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
        s2_img = s2_img.to(device=device, dtype=torch.float)
        s1_img = s1_img.to(device=device, dtype=torch.float)
        mask_bh = mask_bh.to(device=device, dtype=torch.float)
        mask_uis = mask_uis.to(device=device, dtype=torch.long)

        # Forward pass
        pred_bh, pred_uis = model(s1_img, s2_img)

        # pred_bh = pred_bh.cpu().detach().numpy()

        # only for debugging
        if(torch.isnan(pred_bh.any())):
            print('WARNING: NaN prediction detected which causes non-finite loss, padding with zero and continuing training ')

            print("Prediction:", pred_bh.cpu().detach().numpy())  # Move tensor to CPU before converting
            print("Image Name:", img_name)

            # Replace NaNs with zeros
            # pred_bh[torch.isnan(pred_bh)] = 0

            exit(1)


        mask_bh_gt3 = torch.where(mask_bh > 3, torch.ones_like(mask_bh), torch.zeros_like(mask_bh))
        pred_bh_mask = torch.mul(mask_bh_gt3, pred_bh)


        # Loss calculation
        loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
        loss_mse_local = F.mse_loss(pred_bh_mask, mask_bh, reduction='mean')
        loss_uis = F.cross_entropy(pred_uis, mask_uis)

        # loss = args.uis_weight * loss_uis + \utm
        #        args.local_bh_weight * loss_mse_local + \
        #        args.bh_weight * loss_mse
        #
        # # Backward pass and optimization
        # loss.backward()
        #
        # # Update model parameters
        # optimizer.step()
        #
        # lrs.append(get_lr(optimizer)) # Store learning rate
        #
        # print("loss")
        # print(loss_mse)
        # print(loss_mse_local)
        # print(loss_uis)
        # print(loss)
        #
        # if not torch.isfinite(loss):
        #
        #     print(f"WARNING: Non-finite loss encountered in {img_name}.")
        #     exit(1)



        #  Key improvements:
        #
        # Checks for finite values in each loss component before combining them
        # Final check on the total loss before backward pass
        # Gradient clipping to prevent exploding gradients
        # Proper gradient clearing when skipping a batch
        # More detailed warning messages

        # Additional recommendations:
        #
        # Consider adding gradient norm logging to detect potential problems early
        # You might want to implement learning rate warmup if you're getting unstable training
        # Check your input data for anomalies (NaN/inf values) before feeding to the model
        # Consider using mixed precision training with gradient scaling for better numerical stability

        # If you're still experiencing infinite losses, you might need to:
        #
        # Reduce your learning rate
        # Normalize your input data
        # Add batch normalization layers
        # Add gradient clipping with a smaller max_norm value

        # Check for finite values in individual losses
        if not (torch.isfinite(loss_mse) or not (torch.isfinite(loss_mse_local)) or not (torch.isfinite(loss_uis))):

            print(f"WARNING: Non-finite loss components in {img_name}:")
            print(f"MSE: {loss_mse}, Local MSE: {loss_mse_local}, UIS: {loss_uis}")
            # Skip this batch by continuing to next iteration
            optimizer.zero_grad()  # Clear any accumulated gradients
            torch.cuda.empty_cache()
            continue

        data_loss = args.uis_weight * loss_uis + \
               args.local_bh_weight * loss_mse_local + \
               args.bh_weight * loss_mse

        # Physics: In real cities, building heights and footprints are spatially correlated — they don't vary wildly
        # from one pixel to the next (especially over small areas).
        # In urban form, a reasonable physics-informed partial differential equation (PDE) could express that building height and footprint fields should be smooth or evolve gradually across space.
        # This leads us to something like a diffusion equation in space:
        # This is just saying: the Laplacian of height or footprint is close to zero — meaning no abrupt changes in nearby areas.

        laplacian_height = compute_laplacian(pred_bh)
        laplacian_footprint = compute_laplacian(pred_uis)

        laplacian_loss = torch.mean(laplacian_height ** 2) + torch.mean(laplacian_footprint ** 2)

        # Non-Negativity Loss
        # Physics: Building height and footprint area cannot be negative.

        height_nonnegativity_loss = torch.mean(torch.clamp(-pred_bh, min=0))
        footprint_nonnegativity_loss = torch.mean(torch.relu(-pred_uis))

        # Building Density Constraints
        # Physics: In dense city areas, footprints should cover a significant portion of the land. In suburban areas, maybe not. If you have a target footprint density per region, you could encourage footprint predictions to match it.

        # Loss:
        # predicted_density = footprint_pred.mean(dim=(1,2))  # Mean footprint per image
        density_loss = 0 # torch.mean((predicted_density - target_density)**2)

        # Height-to-Footprint Ratio
        # Physics: Tall buildings tend to have smaller footprints (e.g., skyscrapers), while large footprints tend to be low-rise (e.g., warehouses). You can encourage a physically reasonable height/footprint ratio.

        # Loss:
        # ratio = height_pred / (footprint_pred + 1e-6)  # Avoid division by zero
        ratio_loss = 0 # torch.mean((ratio - expected_ratio)**2)
        # where expected_ratio can be estimated from real data (e.g., tall skinny towers vs flat malls).
        max_allowed_height = 550
        height_exceedance_loss = torch.mean(torch.relu(pred_bh - max_allowed_height))

        args.nonneg_weight = 2
        args.smoothness_weight = 1
        args.density_weight = 1
        args.ratio_weight = 1
        args.height_cap_weight = 2

        physics_loss = (args.nonneg_weight * (height_nonnegativity_loss + footprint_nonnegativity_loss) +
                        args.smoothness_weight * (laplacian_loss) +
                        args.density_weight * density_loss +
                        args.ratio_weight * ratio_loss +
                        args.height_cap_weight * height_exceedance_loss)

        # Total loss
        loss = data_loss + physics_loss

        # def adaptive_loss_scaling(data_loss, physics_loss):
        #     # Example scaling approach: dynamically scale the physics loss based on data loss magnitude
        #     data_loss_value = data_loss.item()
        #     physics_loss_value = physics_loss.item()
        #
        #     if (physics_loss_value == 0):
        #         return data_loss
        #
        #     # If physics loss is much larger than data loss, reduce its influence
        #     if physics_loss_value > data_loss_value:
        #         scaling_factor = data_loss_value / physics_loss_value
        #     else:
        #         scaling_factor =  data_loss_value / physics_loss_value / 4 # 25%
        #
        #     # Scale the physics loss dynamically
        #     scaled_physics_loss = physics_loss * scaling_factor
        #
        #     # Total loss
        #     total_loss = data_loss + scaled_physics_loss
        #     return total_loss
        #
        # loss = adaptive_loss_scaling(data_loss, physics_loss)


        # Final check before backward pass
        if not torch.isfinite(loss):
            print(f"WARNING: Non-finite total loss in {img_name}: {loss}")

            # Comprehensive cleanup
            optimizer.zero_grad(set_to_none=True)
            loss.detach_() if hasattr(loss, 'detach_') else None
            del loss
            gc.collect()
            torch.cuda.empty_cache()
            time.sleep(0.1)

            continue

        print(f"data loss", data_loss)
        print(f"physics loss", physics_loss)


        print(f"total loss", loss)

        # Backward pass and optimization
        loss.backward()

        # Optional: gradient clipping to prevent exploding gradients
        # torch.nn.utils.clip_grad_norm_(model.parameters(), max_norm=1.0)

        # Update model parameters
        optimizer.step()
        optimizer.zero_grad()  # Clear gradients for next iteration

        lrs.append(get_lr(optimizer))  # Store learning rate

        print(f"Epoch {epoch}: loss  = {loss}")
        print(loss_mse)
        print(loss_mse_local)
        print(loss_uis)

    lr_scheduler.step()


def validate(val_loader, model, criterion, args, device, epoch, logger):

    model.eval()
    epoch_mse_loss = 0

    total_squared_error = 0
    total_samples = 0  # Keep track of the number of elements for averaging

    with torch.no_grad():
        for ind, data in enumerate(tqdm(val_loader, desc="Val Epoch %d/%d" % (epoch, args.epochs))):
            s1_img, s2_img, mask_bh, mask_uis, img_name = data

            s2_img = s2_img.float().to(device=device)
            s1_img = s1_img.float().to(device=device)
            mask_bh = mask_bh.float().to(device=device)
            mask_uis = mask_uis.long().to(device=device)

            pred_bh, pred_uis = model(s1_img, s2_img)

            if (np.isnan(pred_bh.cpu().detach().numpy()).any()):
                print('WARNING: NaN prediction causes non-finite loss, ending validation')
                print(pred_bh)
                print(img_name)
                # pred_bh[np.isnan(pred_bh)] = 0
                torch.cuda.empty_cache()
                continue
                # exit(1)

            mask_bh_gt3 = torch.where(mask_bh > 3, torch.ones_like(mask_bh), torch.zeros_like(mask_bh))
            pred_bh_mask = torch.mul(mask_bh_gt3, pred_bh)

            loss_mse = F.mse_loss(pred_bh, mask_bh, reduction='mean')
            print(loss_mse)
            loss_mse_local = F.mse_loss(pred_bh_mask, mask_bh, reduction='mean')
            loss_uis = F.cross_entropy(pred_uis, mask_uis)

            loss = args.uis_weight * loss_uis + \
                   args.local_bh_weight * loss_mse_local + \
                   args.bh_weight * loss_mse

            if not torch.isfinite(loss):
                print('WARNING: non-finite loss, ending validation ')
                print(img_name)
                # exit(1)
                torch.cuda.empty_cache()

                continue

            # local_rel = REL(pred_bh_mask, mask_bh)
            # rel = REL(pred_bh, mask_bh)
            # los_or1 = LOSS_OR(pred_bh, mask_bh)
            # los_or2 = LOSS_OR_2(pred_bh, mask_bh)
            # los_or3 = LOSS_OR_3(pred_bh, mask_bh)

            # pred_uis_np = torch.sigmoid(pred_uis).cpu().detach().numpy()
            # pred_uis_np[pred_uis_np <= 0.5] = 0
            # pred_uis_np[pred_uis_np > 0.5] = 1

            epoch_mse_loss += loss_mse.item()

            batch_mse = F.mse_loss(pred_bh, mask_bh, reduction='sum')  # Sum squared errors for batch
            total_squared_error += batch_mse.item()
            total_samples += mask_bh.numel()  # Count total number of elements

        epoch_RMSE = np.sqrt(epoch_mse_loss)
        print("epoch_RMSE loss=")
        print(epoch_RMSE)


        if (total_samples > 0):
            epoch_mse2 = total_squared_error / total_samples  # Compute mean squared error
            epoch_rmse2 = np.sqrt(epoch_mse2)  # Compute RMSE

            print(f"epoch_RMSE= {epoch_rmse2}")


        return epoch_RMSE





def compute_laplacian(u, edge_sensitivity=5.0):
    """
    Computes edge-aware Laplacian by modulating the penalty using gradient magnitude.
    This method reduces smoothing at strong edges.
    u: Tensor of shape [B, 1, H, W]
    edge_sensitivity: higher values suppress smoothing more strongly at edges.
    """
    # Compute gradients using Sobel filters
    sobel_x = torch.tensor([[-1, 0, 1],
                            [-2, 0, 2],
                            [-1, 0, 1]], dtype=torch.float32, device=u.device).view(1, 1, 3, 3)

    sobel_y = torch.tensor([[-1, -2, -1],
                            [0, 0, 0],
                            [1, 2, 1]], dtype=torch.float32, device=u.device).view(1, 1, 3, 3)

    # Repeat filters for batch and channel dimensions
    sobel_x = sobel_x.repeat(u.size(1), 1, 1, 1)
    sobel_y = sobel_y.repeat(u.size(1), 1, 1, 1)

    grad_x = F.conv2d(u, sobel_x, padding=1, groups=u.size(1))
    grad_y = F.conv2d(u, sobel_y, padding=1, groups=u.size(1))

    # Compute edge magnitude and weights
    edge_strength = torch.sqrt(grad_x ** 2 + grad_y ** 2)
    edge_weights = torch.exp(-edge_sensitivity * edge_strength)

    # Compute Laplacian
    laplacian = compute_laplacian_simple(u)

    # Apply edge-aware weighting
    edge_aware_laplacian_loss = torch.mean((laplacian ** 2) * edge_weights)
    return edge_aware_laplacian_loss





def compute_laplacian_simple(u):
    # Assume u is [B, 1, H, W]
    # Padding by replication
    u_pad = F.pad(u, (1, 1, 1, 1), mode='replicate')

    u_xx = u_pad[:, :, 1:-1, 2:] - 2 * u[:, :, :, :] + u_pad[:, :, 1:-1, :-2]
    u_yy = u_pad[:, :, 2:, 1:-1] - 2 * u[:, :, :, :] + u_pad[:, :, :-2, 1:-1]

    laplacian_u = u_xx + u_yy
    return laplacian_u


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

    parser.add_argument('--wholeimg_dir_tif', default = "~/DATA_RemoteSensing/Sentinel_2015-2023/EPSG5179", type=str,
                        help='training image directory for image dataset')
    parser.add_argument('--wholeimg_dir_bh', default= "~/DATA_SHARED/BHE-net/", type=str, help='image directory for bh')

    # new model parameters
    parser.add_argument('--model-name', type=str, default='unet', choices=['unet', 'segb3', 'swin2'],
                        help='model name ')

    args = parser.parse_args()
    main(args)