#!/bin/sh
python trainval_korea_tile.py --model-name=segb3  --train-index data_path/ntraining_data_Seoul_2023_n89_BH_0.2_v2.csv --val-index data_path/nvalidation_data_Seoul_2023_n29_BH_0.2_v2.csv --batch-size=64 --epochs=1000  --lr=0.0002 --val-batch-size=64 --log=run/seoul_bh50_segb3 --uis-weight=10 




