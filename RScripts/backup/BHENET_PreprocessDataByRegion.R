library(sf)

library(dplyr)
library(foreach)
# library(data.table)
# library("bit64")
# library(openxlsx)
# library(tidyr)
# library(stringr)
# 
# # Use Apache Parquet 
# library(arrow)
# 
# # Levelplot
# library(latticeExtra)

# read an external R script
source("RScripts/WD.R")

setwd(path_data) # set working directory (to the folder where data files stored)

# getwd()

path_data = "~/DATA_SHARED/"


path_GISdata = "~/Dropbox/GIS Data/Korea/Admin/"

sido_shp = read_sf("~/Dropbox/GIS Data/Korea/Admin/ctprvn_20230729/ctprvn.shp", options = "ENCODING=EUC-KR")



# Lon-Lat projection 
proj4_LL <- "+proj=longlat +datum=WGS84"
proj4_EPSG5179 = "+proj=tmerc +lat_0=38 +lon_0=127.5 +k=0.9996 +x_0=1000000 +y_0=2000000 +ellps=GRS80 +towgs84=0,0,0,0,0,0,0 +units=m +no_defs"

st_crs(sido_shp) = proj4_EPSG5179

sido_shp_LL = st_transform(sido_shp, proj4_LL)

st_bbox(sido_shp_LL)

for (i in 1:nrow(sido_shp_LL)) { 
  print(sido_shp_LL$CTP_ENG_NM[i])
  print(st_bbox(sido_shp_LL[i,]))
}


# 시도코드_법정동	시도
# 11000	서울특별시
# 26000	부산광역시
# 27000	대구광역시
# 28000	인천광역시
# 29000	광주광역시
# 30000	대전광역시
# 31000	울산광역시
# 41000	경기도
# 42000	강원도
# 43000	충청북도
# 44000	충청남도
# 45000	전라북도
# 46000	전라남도
# 47000	경상북도
# 48000	경상남도
# 50000	제주도


# REGION_CODE = 42 # or 51 for Gangwon Special.. 
# REGION_CODE_BJD = 51 # Gangwon Special.. 

REGION_CODE = 30 # or 51 for Gangwon Special.. 
REGION_CODE_BJD = 30 # Gangwon Special.. 


# 표제부
path_MART = paste0(path_data, "MART/MART_Title_DJY_June2023.parquet")
system.time({ # 0.7 sec
  buildingregister_df_all = arrow::read_parquet(path_MART)
})



# [건축물대장 기본개요 - 관리건축물대장pk]가 전유부의 pk 값이고 [건축물대장 기본개요 - 관리_상위_건축물대장_PK]가 표제부의 pk값 (2015년 3월 부터 추가)
# 출처: https://www.vw-lab.com/32 


table( substr(buildingregister_df_all$X8, 1,2) )

region_idx = substr(buildingregister_df_all$X9, 1,2) == REGION_CODE 
table(region_idx)
buildingregister_df = buildingregister_df_all[region_idx, ]



# Building PK 
# [건축물대장 기본개요 - 관리건축물대장pk]가 전유부의 pk 값이고 [건축물대장 기본개요 - 관리_상위_건축물대장_PK]가 표제부의 pk값 
# 출처: https://www.vw-lab.com/32 [VWL:티스토리]
# 


# Read GIS 건물통합정보

path_BuildingSHP = paste0(path_data, "GIS건물통합정보/전국GIS통합정보_20230615/AL_", REGION_CODE_BJD, "_D010_20230615/AL_",REGION_CODE_BJD,"_D010_20230615.shp")

buildingSHP = read_sf(path_BuildingSHP, options = "ENCODING=EUC-KR")
str(buildingSHP)



buildingSHP$Building_PK = paste0(substr(buildingSHP$A3, 1,5), "-", buildingSHP$A19)#, "_", buildingSHP$A5)

tb1 = table(buildingSHP$Building_PK) 
head(tb1[tb1>1])

# data.frame(buildingSHP[buildingSHP$Building_PK == "11110-11906",])
# data.frame(buildingSHP[buildingSHP$Building_PK == "11110-29280",])


buildingSHP_unique = buildingSHP %>% dplyr::distinct(Building_PK, .keep_all = T)

nrow(buildingSHP)
nrow(buildingSHP_unique)



buildingregister_df$Building_PK = buildingregister_df$X0



buildingSHP_all = dplyr::left_join(buildingSHP_unique, buildingregister_df, by = "Building_PK")
nrow(buildingSHP_all)

head(which(buildingSHP_all$X1!=""))

# buildingSHP_all[7,]$Building_PK
# buildingSHP_all[7,]$X0
# buildingSHP_all[7,1:10]
# buildingSHP_all[7,][30:35]



nrow(buildingSHP_all)


plot(buildingSHP_all$X43, buildingSHP_all$A16, xlab = "Height_Record (m)", ylab = "Height_SHP (m)", main = "All data points", cex=0.3, pch=15, xlim=c(0, 200), ylim=c(0,200))


# buildingSHP_all_nona = buildingSHP_all[!is.na(buildingSHP_all$X43), ]
buildingSHP_all_nona = buildingSHP_all[!is.na(buildingSHP_all$A16), ]




write_sf(buildingSHP_unique, paste0(path_out, "AL_", REGION_CODE, "_D010_20230615_UTF8_cleaned.gpkg"),  encoding="UTF-8", driver = "GPKG")


write_sf(buildingSHP_all, paste0(path_out, "AL_", REGION_CODE, "_D010_20230615_UTF8_cleaned_joined.gpkg"),  encoding="UTF-8", driver = "GPKG")



# sfarrow::st_write_parquet(buildingSHP_all, dsn =path_BuildingSHP_new )




### 
# plot(buildingSHP_problematic$A16, buildingSHP_problematic$Height_DSM, xlab = "Height_SHP (m)", ylab = "Height_DSM (m)", main = "Problematic data records", cex=0.5, pch=15)

plot(buildingSHP_unique$X43, buildingSHP_unique$Height_DSM, xlab = "Height_Record (m)", ylab = "Height_DSM (m)", main = "All data points", cex=0.5, pch=15)
plot(buildingSHP_all$X43, buildingSHP_all$Height_DSM, xlab = "Height_Record (m)", ylab = "Height_DSM (m)", main = "All data points", cex=0.5, pch=15, xlim=c(0, 200), ylim=c(0,200))


plot(buildingSHP_all$X43, buildingSHP_all$A16, xlab = "Height_Record (m)", ylab = "Height_SHP (m)", main = "All data points", cex=0.3, pch=15)

plot(buildingSHP_all$X43, buildingSHP_all$A16, xlab = "Height_Record (m)", ylab = "Height_SHP (m)", main = "All data points", cex=0.3, pch=15, xlim=c(0, 200), ylim=c(0,200))


c1 = cor(buildingSHP_unique$Height_DSM,  buildingSHP_unique$A16, use = "complete.obs")
c1 = round(c1, 2)
rmse1 = mean((buildingSHP_unique$Height_DSM - buildingSHP_unique$A16)^2, na.rm=T) %>% sqrt %>% round(2)
plot(buildingSHP_unique$Height_DSM, buildingSHP_unique$A16, xlab = "Height_DSM (m)", ylab = "Height_SHP (m)", main = paste0("Building Height comparison (r=", c1, ", RMSE=", rmse1, ")"), cex=0.3, pch=15, xlim=c(0, 400), ylim=c(0,400))

m1 = lm(buildingSHP_unique$Height_DSM ~ buildingSHP_unique$A16)
anova(m1)


plot(buildingSHP_unique$A16, buildingSHP_unique$Height_DSM , xlab = "Height_SHP (m)", ylab = "Height_DSM (m)", main = "All data points", cex=0.1, pch=15, col="blue", xlim=c(0, 200), ylim=c(0,200))

points(buildingSHP_unique$A16, buildingSHP_unique$X43, cex=0.1, pch=15, col= "red", xlim=c(0, 200), ylim=c(0,200))

legend("topright", c("DSM", "Record"), col=c(4,2), pch=15)


plot(buildingSHP_all$A12 , buildingSHP_all$X27 , xlab = "Building Area_SHP (m2)", ylab = "Building Area_MART (m2)", main = "Construction Area", cex=0.5, pch=15, col="blue") # , xlim=c(0, 200), ylim=c(0,200))
plot(buildingSHP_all$A12 , buildingSHP_all$X27 , xlab = "Building Area_SHP (m2)", ylab = "Building Area_MART (m2)", main = "Construction Area (under 200 m2)", cex=0.3, pch=15, col="blue", xlim=c(0, 2E2), ylim=c(0,2E2))


plot(buildingSHP_all$A12 , buildingSHP_all$X27 , xlab = "Building Area_SHP (m2)", ylab = "Building Area_MART (m2)", main = "Construction Area", cex=0.5, pch=15, col="blue") # , xlim=c(0, 200), ylim=c(0,200))


