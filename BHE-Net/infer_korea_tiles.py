"""Run the dual-branch BHE-Net U-Net on paired Sentinel mosaics."""
import argparse
import os
from pathlib import Path


def main():
    root = Path(__file__).resolve().parent
    data = Path(os.environ.get("BDMI_DATA_ROOT") or root.parents[1] / "data").expanduser()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--weight-path", type=Path, required=True,
                        help="U-Net checkpoint containing the net state dictionary")
    parser.add_argument("--infer-index", type=Path,
                        default=None,
                        help="CSV columns: city_name, year, s1_name, s2_name")
    parser.add_argument("--infer-data-path", type=Path,
                        default=data / "DATA_RemoteSensing/Sentinel_2015-2023/EPSG5179",
                        help="Base directory for s1_name and s2_name")
    parser.add_argument("--save-dir", type=Path,
                        default=data / "BHE-Net", help="Directory for the bh height rasters")
    parser.add_argument("--tile-size", type=int, default=256)
    parser.add_argument("--batch-size", type=int, default=96)
    parser.add_argument("--optical-bands", choices=["archived", "distinct"], default="archived",
                        help="Archived order: B2,B3,B3,B3. Distinct order: B2,B3,B4,B8.")
    parser.add_argument("--device", help="PyTorch device, e.g. cpu, cuda:0 or mps")
    args = parser.parse_args()
    if args.tile_size < 16 or args.tile_size % 16 or args.batch_size < 1:
        parser.error("Tile size must be a positive multiple of 16 and batch size must be positive.")

    import torch
    from dataloader.sentinel import SentinelMosaics
    from model.Unet import Unet_basic_plus_bySEnet
    from utils.inference_bh import inference

    device = args.device or ("cuda:0" if torch.cuda.is_available() else
                             "mps" if torch.backends.mps.is_available() else "cpu")
    torch.backends.cudnn.benchmark = True
    index = args.infer_index or args.infer_data_path / "infer_korea_entire2023.csv"
    dataset = SentinelMosaics(index, args.infer_data_path, args.optical_bands)
    model = Unet_basic_plus_bySEnet(s1_band=2, s2_band=4, uis_class=2).to(device)
    checkpoint = torch.load(args.weight_path.expanduser(), map_location=device, weights_only=True)
    model.load_state_dict(checkpoint["net"])
    model.eval()
    inference(model, args.save_dir, dataset, args.tile_size, args.batch_size)


if __name__ == "__main__":
    main()
