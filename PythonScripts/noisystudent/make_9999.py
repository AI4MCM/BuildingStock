import os
import csv
import numpy as np
import rasterio
from rasterio import shutil as rio_shutil

B_CSV_PATH     = "/Users/parkseongjun/semitest/data_path/training_B.csv"     # B 구역 tile CSV
SRC_HEIGHT_DIR = "/Users/parkseongjun/semitest/data/cai/beijing_height"      # 원본 건물 높이 폴더
DST_HEIGHT_DIR = "/Users/parkseongjun/semitest/data/park/beijing_height_na"  # 결과 저장 폴더
NODATA_VALUE   = -9999

def main():
    """
    1) B 구역에 해당하는 TIF만 2등분 중 1개 부분을 -9999로 오염
    2) B 구역이 아닌 타일은 그대로 복사
    """
    os.makedirs(DST_HEIGHT_DIR, exist_ok=True)

    # 1) B 구역 tile_id 목록
    b_tiles = set()
    with open(B_CSV_PATH, 'r', encoding='utf-8') as f:
        reader = csv.DictReader(f)
        for row in reader:
            tile_id = row['tile_id']  # 예) "beijing_0_96.tif"
            b_tiles.add(tile_id)

    # 2) SRC_HEIGHT_DIR 내 tif 순회
    all_files = os.listdir(SRC_HEIGHT_DIR)
    for filename in all_files:
        if not filename.lower().endswith(".tif"):
            continue

        src_path = os.path.join(SRC_HEIGHT_DIR, filename)
        dst_path = os.path.join(DST_HEIGHT_DIR, filename)

        if filename in b_tiles:
            # B 구역 → 2등분 후 일부를 -9999
            contaminate_half_and_save(src_path, dst_path, NODATA_VALUE)
        else:
            # A 구역 등 → 그대로 복사
            rio_shutil.copy(src_path, dst_path, copy_src_overviews=True)
            print(f"[복사] B 구역 아님: {filename} -> {os.path.basename(dst_path)}")

    print("[Done] 2등분 오염 완료: B 구역만 오염, 나머지는 복사.")

def contaminate_half_and_save(src_tif, dst_tif, nodata_val=-9999):
    """
    tif 이미지를 2등분 (상/하) 후, 무작위로 1개 부분을 -9999로 설정
    """
    with rasterio.open(src_tif) as src:
        profile = src.profile.copy()
        bh_data = src.read(1).astype('float32')  # 단일밴드 가정

    height, width = bh_data.shape
    half_h = height // 2

    # 무작위로 top/bottom 선택
    halves = ['top','bottom']
    chosen = np.random.choice(halves)

    if chosen == 'top':
        bh_data[0:half_h, :] = nodata_val
    else:  # chosen == 'bottom'
        bh_data[half_h:height, :] = nodata_val

    # nodata 설정
    profile.update(
        dtype='float32',
        nodata=nodata_val
    )

    # 저장
    with rasterio.open(dst_tif, 'w', **profile) as dst:
        dst.write(bh_data, 1)

    print(f"[오염] B 구역: {os.path.basename(src_tif)} -> half={chosen} -> {os.path.basename(dst_tif)}")

if __name__ == "__main__":
    main()