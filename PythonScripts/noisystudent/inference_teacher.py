"""
inference_teacher.py
------------------------------------------
1) 모델 추론(utils.inference_bh.inference 사용) → save_dir 에 TIF 생성
2) apply_na_pseudo()
   - save_dir 결과 파일 목록 확인
   - 지역명 prefix 제거 규칙 적용
   - B 구역 라벨(na_label_dir) 존재 여부 검사
   - -9999 부분만 모델 값으로 교체
   - 결과를 pseudo_dir 에 저장
   - 모든 단계별로 [Debug] 로그 출력
"""

import os
import warnings
import torch
import torch.multiprocessing
import torch.backends.cudnn as cudnn
import numpy as np
import rasterio

from dataloader.test_dataset import Testdataset
from model.Unet import Unet_basic_plus_bySEnet
from utils.evaluator import getDevice
from utils.inference_bh import inference         

warnings.filterwarnings("ignore")
device = getDevice()

# -----------------------------------------------------------------
# 경로 설정
# -----------------------------------------------------------------
weight_path   = "/Users/parkseongjun/semitest/run/na_exp/checkpoints/best.pth"

save_dir      = "/Users/parkseongjun/semitest/run/infer"             # 1차 inference 결과
pseudo_dir    = "/Users/parkseongjun/semitest/run/infer/pseudo_B"    # 최종 pseudo 저장

infer_data_path = "/Users/parkseongjun/semitest/data/infer_test"     # 입력 이미지 루트
infer_index     = "/Users/parkseongjun/semitest/data_path/training_B.csv"  # B 구역 CSV

na_label_dir = "/Users/parkseongjun/semitest/data/park/beijing_height_na"  # 지역명 없는 라벨

os.makedirs(save_dir,  exist_ok=True)
os.makedirs(pseudo_dir, exist_ok=True)

# -----------------------------------------------------------------
# 지역명(prefix) 제거 함수  (예: "beijing_0_96.tif" -> "0_96.tif")
# -----------------------------------------------------------------
def remove_prefix(fname: str) -> str:
    base, ext = os.path.splitext(fname)   # "beijing_0_96", ".tif"
    if "_" in base:
        return base.split("_", 1)[1] + ext
    return fname   # "_" 가 없으면 그대로


# -----------------------------------------------------------------
# NA 영역만 모델 예측으로 교체 (디버깅 로그 포함)
# -----------------------------------------------------------------
def apply_na_pseudo(src_infer_dir, dst_pseudo_dir, na_label_dir):
    all_files = os.listdir(src_infer_dir)
    print("\n[Debug] save_dir 파일 목록 =", all_files, "\n")

    for fname in all_files:
        if not fname.lower().endswith(".tif"):
            print(f"[Debug] {fname} : tif 아님 → skip")
            continue

        print(f"\n[Debug] 처리 대상 파일: {fname}")

        # 1) 지역명 prefix 제거
        tile_no_prefix = remove_prefix(fname)
        print("[Debug] prefix 제거 후:", tile_no_prefix)

        # 2) B 구역 라벨 경로
        na_path = os.path.join(na_label_dir, tile_no_prefix)
        print("[Debug] na_path =", na_path)

        if not os.path.exists(na_path):
            print("[Warning] 라벨 파일 없음 → skip")
            continue

        # 3) 모델 추론 결과 열기
        bh_path = os.path.join(src_infer_dir, fname)
        with rasterio.open(bh_path) as src_bh:
            bh_data = src_bh.read(1).astype("float32")
            print("[Debug] bh_data min/max =", bh_data.min(), bh_data.max())

        # 4) NA 라벨 열기
        with rasterio.open(na_path) as src_na:
            na_data = src_na.read(1).astype("float32")
            na_profile = src_na.profile.copy()
            print("[Debug] na_data 원본 min/max =", na_data.min(), na_data.max())

        mask_na = (na_data == -9999)
        print("[Debug] NA 픽셀 개수 =", int(mask_na.sum()))

        if mask_na.sum() == 0:
            print("[Debug] -9999 픽셀 없음 → skip")
            continue

        # 5) 교체
        na_data[mask_na] = bh_data[mask_na]
        print("[Debug] 교체 후 na_data min/max =", na_data.min(), na_data.max())

        na_profile.update(dtype="float32", nodata=-9999)

        out_path = os.path.join(dst_pseudo_dir, tile_no_prefix)   # 예: "0_96.tif"
        with rasterio.open(out_path, "w", **na_profile) as dst:
            dst.write(na_data, 1)

        print(f"[완료] pseudo 저장 → {out_path}")


# -----------------------------------------------------------------
# main
# -----------------------------------------------------------------
# -----------------------------------------------------------------
# main
# -----------------------------------------------------------------
def main():
    cudnn.benchmark = True
    torch.multiprocessing.set_sharing_strategy("file_system")

    # ---------------------------------
    # 1) teacher 모델 로드
    # ---------------------------------
    model = Unet_basic_plus_bySEnet(s1_band=2, s2_band=4, uis_class=2).to(device)
    checkpoint = torch.load(weight_path, map_location=device)
    model.load_state_dict(checkpoint["net"])
    model.eval()

    # ---------------------------------
    # 2) Dataset (A→B 추론용)
    # ---------------------------------
    infer_dataset = Testdataset(infer_index, infer_data_path, resize=None)

    # ---------------------------------
    # 3) inference → save_dir/bh/*.tif
    # ---------------------------------
    inference(
        model,
        save_dir,
        infer_dataset,
        tile_size_h=256,
        tile_size_w=256,
        tile_step=128
    )
    print("\n[Inference] 완료. →", save_dir)

    # ---------------------------------
    # 4) NA 영역만 교체하여 pseudo 라벨 생성
    # ---------------------------------
    bh_pred_dir = os.path.join(save_dir, "bh")           # ← 핵심 변경
    if not os.path.isdir(bh_pred_dir):
        raise FileNotFoundError(f"'bh' 폴더가 없습니다: {bh_pred_dir}")

    apply_na_pseudo(bh_pred_dir, pseudo_dir, na_label_dir)
    print("\n[작업 종료] pseudo 라벨은", pseudo_dir, "에 저장되었습니다.")


if __name__ == "__main__":
    main()