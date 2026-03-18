#!/bin/sh
python trainval_korea_tile.py --model-name=unet --train-index data_path/ntraining_data_Korea_ALL_2023_n2114_BH_0.5_v2.csv --val-index data_path/nvalidation_data_Korea_ALL_2023_n552_BH_0.7_v2.csv --batch-size=96 --epochs=1000  --lr=0.001 --val-batch-size=96 --log=run/korea_bh50_unet --uis-weight=10 --resume
