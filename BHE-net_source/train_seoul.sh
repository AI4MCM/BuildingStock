#!/bin/sh
python trainval_korea.py --data-path ~/DATA_BHE-net/data/seoul/2023 --train-index data_path/ntraining_data_seoul_31k_v3.csv --val-index data_path/nvalidation_data_seoul_7k_v3.csv --batch-size=96  --epochs=2000 --lr=0.0002 --resume --val-batch-size=96 --uis-weight=1000  --log=run/big

