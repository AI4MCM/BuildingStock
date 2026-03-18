import os
from zipfile import ZipFile
import pandas as pd
# import os
# from datetime import datetime

os.chdir("/Users/seo-b/DATA_SHARED")

# zf = ZipFile('MART/Raw data/국토교통부_건물에너지_전기에너지+(2023년).zip')
#
source_chunks = pd.read_csv(
  'MART/mart_key_01_2023.txt',
  # zf.open('mart_djy_09.txt'),
  sep='|',
  encoding='CP949',
  header=None,
  dtype='string',
  chunksize=500_000
)

full_data = pd.concat(source_chunks, ignore_index=True)


# Write the DataFrame to a Parquet file
full_data.to_parquet('MART/mart_key_01_2023.parquet', engine='pyarrow')


#
#
# full_data.to_csv("MART_BasicSummary_djy_01_June2023.csv", index=False)






