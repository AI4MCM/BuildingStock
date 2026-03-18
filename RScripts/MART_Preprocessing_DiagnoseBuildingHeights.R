library(sf)

library(dplyr)
library(foreach)
 
# read an external R script
source("RScripts/WD.R")

setwd(path_data) # set working directory (to the folder where data files stored)

# getwd()

path_data = "~/OneDrive - SNU/DATA_SHARED/"
path_data_confidential = "~/DATA_MBP/"

# 표제부
path_MART = paste0(path_data, "MART/MART_Title_DJY_June2023.parquet")
system.time({ # 0.7 sec
  buildingregister_df = arrow::read_parquet(path_MART)
})

# 기본 개요
path_MART_Summary = paste0(path_data, "MART/MART_BasicSummary_djy_01_June2023.parquet")
system.time({ # 0.7 sec
  buildingregister_summary_df = arrow::read_parquet(path_MART_Summary)
})

head(buildingregister_summary_df)
# a1 = as.vector(buildingregister_summary_df[36,])


# table(is.na(buildingregister_summary_df$X1)) 
table(buildingregister_summary_df$X1 == "")
#    FALSE     TRUE 
# 20605290  6478656 

buildingregister_summary_df = buildingregister_summary_df[substr(buildingregister_summary_df$X9,1,2)=="11", ]

nrow(buildingregister_summary_df)


# [건축물대장 기본개요 - 관리건축물대장pk]가 전유부의 pk 값이고 [건축물대장 기본개요 - 관리_상위_건축물대장_PK]가 표제부의 pk값 (2015년 3월 부터 추가)
# 출처: https://www.vw-lab.com/32 

# Seoul data

seoul_idx = substr(buildingregister_df$X9, 1,2) == 11 
table(seoul_idx)
buildingregister_df = buildingregister_df[seoul_idx, ]

path_MART_problematic = paste0(path_data, "Raw data_backup/건축물대장/표제부 연면적 이상치_2023년 9월_종로구.xlsx")
system.time({ # 0.7 sec
  buildingregister_problematic_df = openxlsx::read.xlsx(path_MART_problematic)
})
nrow(buildingregister_problematic_df)
colnames(buildingregister_problematic_df)
# nrow(buildingregister_df)


# head(buildingregister_df)

# Building PK 
# [건축물대장 기본개요 - 관리건축물대장pk]가 전유부의 pk 값이고 [건축물대장 기본개요 - 관리_상위_건축물대장_PK]가 표제부의 pk값 
# 출처: https://www.vw-lab.com/32 [VWL:티스토리]

Building_problematic_PK = buildingregister_problematic_df$관리건축물대장PK

stopifnot(Building_problematic_PK %in% buildingregister_df$X0  %>% all)


paste0(buildingregister_problematic_df$시군구코드, buildingregister_problematic_df$법정동코드)


# Read GIS 건물통합정보

path_BuildingSHP = paste0(path_data, "Raw data_backup/GIS건물통합정보월간/Seoul/AL_11_D010_20230615/AL_11_D010_20230615_UTF8.shp")
# path_BuildingSHP_new = paste0(path_data, "Raw data_backup/GIS건물통합정보월간/Seoul/AL_11_D010_20230615/AL_11_D010_20230615_UTF8_NoOverlap.shp")

buildingSHP = read_sf(path_BuildingSHP)

# head(buildingSHP)
# head(buildingSHP$A19)
# head(buildingSHP$A2)

# buildingregister_problematic_df$관리건축물대장PK
# buildingregister_df[buildingregister_df$X0 == "11110-25403",]

# 기본개요
# 관리_건축물대장_PK (전유부)
# 관리_상위_건축물대장_PK (표제부)

# 표제부





buildingSHP$Building_PK = paste0(substr(buildingSHP$A3, 1,5), "-", buildingSHP$A19)#, "_", buildingSHP$A5)

tb1 = table(buildingSHP$Building_PK) 
head(tb1[tb1>1])

# data.frame(buildingSHP[buildingSHP$Building_PK == "11110-11906",])
# data.frame(buildingSHP[buildingSHP$Building_PK == "11110-29280",])


buildingSHP_unique = buildingSHP %>% dplyr::distinct(Building_PK, .keep_all = T)

nrow(buildingSHP)
nrow(buildingSHP_unique)








buildingregister_problematic_df$Building_PK = buildingregister_problematic_df$관리건축물대장PK

buildingregister_df$Building_PK = buildingregister_df$X0
buildingregister_summary_df$Building_PK = buildingregister_summary_df$X0



buildingSHP_all = dplyr::left_join(buildingSHP_unique, buildingregister_df, by = "Building_PK")
nrow(buildingSHP_all)

head(which(buildingSHP_all$X1!=""))

buildingSHP_all[7,]$Building_PK
buildingSHP_all[7,]$X0
buildingSHP_all[7,1:10]
buildingSHP_all[7,][30:35]



nrow(buildingSHP_all)

as.vector(buildingSHP_all[100,])

plot(buildingSHP_all$X43, buildingSHP_all$A16, xlab = "Height_Record (m)", ylab = "Height_SHP (m)", main = "All data points", cex=0.3, pch=15, xlim=c(0, 200), ylim=c(0,200))


buildingSHP_all_nona = buildingSHP_all[!is.na(buildingSHP_all$X43), ]

as.vector(buildingSHP_all_nona[100,])



# 
# tb1 = table(buildingSHP$Building_PK)
# tb2 = tb1[tb1>1]
# tb2

# 완전히 같은 중복된 레코드였음
# buildingSHP[buildingSHP$Building_PK == "1171010100-14433",] %>% data.frame

# Read DSM data 
path_DSM = paste0(path_data_confidential, "/S-MAP/DSM_Seoul.tif")
path_DTM = paste0(path_data_confidential, "/S-MAP/DEM_SEOUL/Seoul_DEM(1m)_230412.img")

dsm_img = terra::rast(path_DSM)
dem_img = terra::rast(path_DTM)
dem_img = terra::project(dem_img, dsm_img)

height_img = dsm_img - dem_img
height_img = height_img * (dsm_img!=0)
height_img[height_img==0] = NA

terra::writeRaster(height_img, paste0(path_out, "Height_DSM_Seoul.tif"), overwrite=T)


height_img = terra::rast( paste0(path_out, "Height_DSM_Seoul.tif"))


buildingSHP_TM = st_transform(buildingSHP_unique,crs = st_crs(height_img))


n_chunks = 30
idxs_l = parallel::splitIndices(nrow(buildingSHP_TM), n_chunks)

# library(foreach)
# library(doSNOW)
# 
# cl = makeCluster(8)
# 
# registerDoSNOW(cl)

# 416.689 sec
system.time({
  DSM_l = foreach(i = seq_along(idxs_l)) %do% {
    print(i)
    terra::extract(height_img, buildingSHP_TM[idxs_l[[i]],1], fun = "mean", method= "simple", ID= F )
    
  }})

# stopCluster(cl)

DSM_v = do.call(rbind, DSM_l)$DSM_Seoul
str(DSM_v)

buildingSHP_unique$Height_DSM =  DSM_v


buildingSHP_problematic = dplyr::inner_join(buildingSHP_unique, buildingregister_problematic_df, by = "Building_PK")




# path_BuildingSHP_problematic = paste0(path_out, "/AL_11_D010_20230615_UTF8_Problematic_Jongno")



write_sf(buildingSHP_problematic, paste0(path_out, "AL_11_D010_20230615_UTF8_Problematic_Jongno.gpkg"),  encoding="UTF-8", driver = "GPKG")

write_sf(buildingSHP_unique, paste0(path_out, "AL_11_D010_20230615_UTF8_cleaned.gpkg"),  encoding="UTF-8", driver = "GPKG")

write_sf(buildingSHP_unique, paste0(path_out, "AL_11_D010_20230615_UTF8_cleaned.shp"),  encoding="UTF-8", driver = "ESRI Shapefile")

write_sf(buildingSHP_all, paste0(path_out, "AL_11_D010_20230615_UTF8_cleaned_joined.gpkg"),  encoding="UTF-8", driver = "GPKG")


 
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


