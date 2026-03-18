# install.packages("data.table")
library(data.table)


# only UTF-8
# my_data <- fread("~/Downloads/국토교통부_건축물대장_표제부+(2023년+06월)/mart_djy_03.txt", encoding = "EUC-KR")
path_data = "~/DATA_SHARED/"


# Apache Parquet
library(arrow)


# use the python script 


# # 기본 개요
# # MARTdt_tmp <- read.csv("~/DATA_SHARED/MART/MART_BasicSummary_djy_01_June2023.txt", sep = "|", fileEncoding="CP949", header = F) 
# MARTdt_tmp <- fread("~/DATA_SHARED/MART/MART_BasicSummary_djy_01_June2023.txt", encoding = "unknown")
# 
# str(MARTdt_tmp)                  
# 
# colnames(MARTdt_tmp)
# 
# arrow::write_parquet(MARTdt_tmp, sink = "MART_BasicSummary_djy_01_June2023.parquet")
# 
# 
# 
# 
# # 표제부
# my_data <- readLines("~/Downloads/국토교통부_건축물대장_표제부+(2023년+06월)/mart_djy_03.txt", encoding = "EUC-KR")
# str(my_data)                  
# 
# Encoding(my_data) = "CP949"
# 
# str(my_data)                  
# 
# 
# my_data2 <- readLines("~/Downloads/국토교통부_건축물대장_표제부+(2023년+06월)/mart_djy_03.txt")
# str(my_data)                  
# str(my_data2)                  
# 
# 
# my_data3 <- readLines(textConnection("~/Downloads/국토교통부_건축물대장_표제부+(2023년+06월)/mart_djy_03.txt", encoding = "bytes"), encoding="CP949")
# str(my_data3)                  
# arrow::write_parquet(my_data3, sink = "MART_BasicSummary_djy_01_June2023.parquet")
# 
# 
# my_data4 <- read.csv("~/Dropbox/Sustainable AI/MFA workshop/MART_DJY.csv")
# str(my_data4)                  
# 
# 

 