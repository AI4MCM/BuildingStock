#!/bin/sh
python trainval_korea_tile.py --model-name=segb3 --train-index data_path/ntraining_data_Korea_ALL_2023_n2114_BH_0.5_v2.csv --val-index data_path/nvalidation_data_Korea_ALL_2023_n552_BH_0.7_v2.csv --batch-size=32 --epochs=4000  --lr=0.0002 --val-batch-size=32 --log=run/korea_bh50_segb3 --uis-weight=10 --resume
