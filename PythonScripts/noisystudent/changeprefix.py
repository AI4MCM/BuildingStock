import os

def remove_city_prefix(directory):
    """
    'directory' 내부의 .tif 파일들에 대하여
    파일명이 'beijing_0_96.tif'처럼 '도시명_나머지.tif' 형태라면,
    '도시명_' 부분을 제거해 '0_96.tif'처럼 변경한다.
    """
    for filename in os.listdir(directory):
        if filename.lower().endswith('.tif'):
            # 예) filename = "beijing_0_96.tif"
            parts = filename.split('_', 1)  # 언더바 '_'를 기준으로 최대 1회만 분리
            if len(parts) == 2:
                # parts[0] = "beijing", parts[1] = "0_96.tif"
                new_filename = parts[1]  # "0_96.tif"
                old_path = os.path.join(directory, filename)
                new_path = os.path.join(directory, new_filename)

                # 파일명 충돌이 없는지 확인 후 rename
                os.rename(old_path, new_path)
                print(f"Renamed: {filename}  ->  {new_filename}")

if __name__ == "__main__":
    dir_path = "/Users/parkseongjun/semitest/run/infer/pseudo_B/bh"
    remove_city_prefix(dir_path)