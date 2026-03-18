#!/bin/sh
python trainval_korea_tile_tf_b2.py  --train-index data_path/ntraining_data_Korea_ALL_2023_n2114_BH_0.5_v2.csv --val-index data_path/nvalidation_data_Korea_ALL_2023_n552_BH_0.7_v2.csv --batch-size=32 --epochs=100000  --lr=0.01 --val-batch-size=32 --log=run/korea_bhqual_50_tf_b2 --uis-weight=100 --resume
