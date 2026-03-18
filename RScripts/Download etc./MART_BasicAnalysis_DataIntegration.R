library(sf)
library(data.table)
library(dplyr)
library(foreach)
library(stringr)
library(arrow)

# read an external R script
source("RScripts/WD.R")


path_info = "~/Dropbox/Sustainable AI/Data/MART/"

setwd(path_data) # set working directory (to the folder where data files stored)

# getwd()

path_data = "~/DATA_SHARED/"

path_MART = paste0(path_data, "MART/")


system.time({ # 0.7 sec
  # 기본 개요
  mart_basicsummary_df = arrow::read_parquet(paste0(path_MART, "MART_BasicSummary_djy_01_June2023.parquet")) 
  # 총괄표제부
  mart_reptitle_df = arrow::read_parquet(paste0(path_MART, "MART_RepresentativeTitle_djy_02_June2023.parquet"))  
  # 표제부
  mart_title_df = arrow::read_parquet(paste0(path_MART, "MART_Title_djy_03_June2023.parquet"))  
  # 층별개요
  mart_floorsummary_df = arrow::read_parquet(paste0(path_MART, "MART_FloorSummary_djy_04_June2023.parquet"))
  # 부속지번
  mart_additional_df = arrow::read_parquet(paste0(path_MART, "MART_AdditionalParcel_djy_05_June2023.parquet"))
  # 전유공용면적
  mart_size_df = arrow::read_parquet(paste0(path_MART, "MART_SizeByOwnership_djy_06_June2023.parquet"))
  # 오수처리시설
  mart_wastewater_df = arrow::read_parquet(paste0(path_MART, "MART_WasteWater_djy_07_June2023.parquet"))
  # 주택가격
  mart_price_df = arrow::read_parquet(paste0(path_MART, "MART_Price_djy_08_June2023.parquet"))
  # 전유부
  mart_byowner_df = arrow::read_parquet(paste0(path_MART, "MART_ByOwnership_djy_09_June2023.parquet")) 
  # 지역지구구역
  mart_zoning_df = arrow::read_parquet(paste0(path_MART, "MART_Zoning_djy_10_June2023.parquet"))
  
  
  # 가스에너지
  mart_gasenergy_df = arrow::read_parquet(paste0(path_MART, "MART_GasEnergy_02_2023.parquet")) 
  # 전기에너지
  mart_electricenergy_df = arrow::read_parquet(paste0(path_MART, "MART_ElectricEnergy_01_2023.parquet")) 
  
  
})


# 기본개요 건축물대장 대장 종류별 관리
# 총괄표제부 총괄표제부 관리
# 표제부 건축물의 표제부를 관리
# 층별개요 건축물의 층별개요
# 전유부 건축물의 호별개요
# 전유공용면적 호별개요의 전유/공용부분
# 오수정화시설 건축물의 오수정화시설
# 지역지구구역 건축물의 총괄/동 단위 지역지구구역
# 부속지번 건축물의 관련지번(대표지번 외의 지번)
# 주택가격 건축물대장 공동주택가격 정보
# 가스/전기 에너지 연간 사용량 Kwh


colnames(mart_basicsummary_df) = readxl::read_xls(path = paste0(path_info, "MART 기본개요 데이터구조_01.xls"), skip = 1)[,1][[1]]
colnames(mart_reptitle_df) = readxl::read_xls(path = paste0(path_info, "MART 총괄표제부 데이터구조_02.xls"), skip = 1)[,1][[1]]
colnames(mart_title_df) = readxl::read_xls(path = paste0(path_info, "MART 표제부 데이터구조_03.xls"), skip = 1)[,1][[1]]
colnames(mart_floorsummary_df) = readxl::read_xls(path = paste0(path_info, "MART 층별개요 데이터구조_04.xls"), skip = 1)[,1][[1]]
colnames(mart_additional_df) = readxl::read_xls(path = paste0(path_info, "MART 부속지번 데이터구조_05.xls"), skip = 1)[,1][[1]]
colnames(mart_size_df) = readxl::read_xls(path = paste0(path_info, "MART 전유공용면적 데이터구조_06.xls"), skip = 1)[,1][[1]]
colnames(mart_wastewater_df) = readxl::read_xls(path = paste0(path_info, "MART 오수정화시설 데이터구조_07.xls"), skip = 1)[,1][[1]]
colnames(mart_price_df) = readxl::read_xls(path = paste0(path_info, "MART 주택가격 데이터구조_08.xls"), skip = 1)[,1][[1]]
colnames(mart_byowner_df) = readxl::read_xls(path = paste0(path_info, "MART 전유부 데이터구조_09.xls"), skip = 1)[,1][[1]]
colnames(mart_zoning_df) = readxl::read_xls(path = paste0(path_info, "MART 지역지구계획 데이터구조_10.xls"), skip = 1)[,1][[1]]
colnames(mart_gasenergy_df) = readxl::read_xls(path = paste0(path_info, "MART 가스에너지 데이터구조.xls"), skip = 1)[,1][[1]]
colnames(mart_electricenergy_df) =  readxl::read_xls(path = paste0(path_info, "MART 전기에너지 데이터구조.xls"), skip = 1)[,1][[1]]


colnames(mart_basicsummary_df)
colnames(mart_reptitle_df)
colnames(mart_title_df)
colnames(mart_floorsummary_df)
colnames(mart_additional_df)
colnames(mart_size_df)
colnames(mart_wastewater_df)
colnames(mart_price_df)
colnames(mart_byowner_df)
colnames(mart_zoning_df)
colnames(mart_gasenergy_df) #   https://www.i-se.co.kr/mass911
colnames(mart_electricenergy_df)

if (FALSE) { 
  
  # 건축물대장 표제부의 '관리_건축물대장_PK' = GIS건물통합정보(월간)의 '시군구코드' + '건축물 ID'
  mart_basicsummary_df$`관리_건축물대장_PK` %>% unique %>% length == mart_basicsummary_df$`관리_건축물대장_PK` %>% length
  mart_reptitle_df$`관리_건축물대장_PK` %>% unique %>% length
  #table((mart_reptitle_df$`관리_건축물대장_PK` %>% unique) %in% mart_basicsummary_df$`관리_건축물대장_PK` )
  mart_title_df$`관리_건축물대장_PK` %>% unique %>% length
  # table((mart_title_df$`관리_건축물대장_PK` %>% unique) %in% mart_basicsummary_df$`관리_건축물대장_PK` )
  mart_floorsummary_df$`관리_건축물대장_PK` %>% unique %>% length
  # table((mart_floorsummary_df$`관리_건축물대장_PK` %>% unique) %in% mart_basicsummary_df$`관리_건축물대장_PK` )
  
  mart_additional_df$`관리_건축물대장_PK` %>% unique %>% length
  mart_size_df$`관리_건축물대장_PK` %>% unique %>% length
  mart_wastewater_df$`관리_건축물대장_PK` %>% unique %>% length
  mart_price_df$`관리_건축물대장_PK` %>% unique %>% length
  mart_byowner_df$`관리_건축물대장_PK` %>% unique %>% length
  mart_zoning_df$`관리_건축물대장_PK` %>% unique %>% length
  mart_gasenergy_df$`새주소_도로_코드` %>% unique %>% length
  mart_electricenergy_df$`새주소_도로_코드` %>% unique %>% length
  
  
  
  (mart_basicsummary_df$`관리_건축물대장_PK`)[1:5]
  
  
  mart_floorsummary_df[1:5,]
}


# 전유부의 역할과 정보
# 
# 전유부는 집합건축물 내의 각 개별 공간, 즉 호실이나 세대에 대한 상세 정보를 기록한 부분으로, 각 공간의 소유권과 이용 형태를 명확히 합니다.
# 
# 역할:
#   
#   소유권 명시: 각 호실이나 세대의 소유자를 명시함으로써, 건물 내 개별 공간의 소유권을 분명히 합니다.
# 공간 구분: 건물 내에서 개별적으로 사용되는 공간의 범위와 구분을 명확히 하여, 소유자 간의 권리와 의무를 명확히 구분합니다.
# 이용 및 관리 정보 제공: 각 공간의 용도, 면적 및 이용 조건을 기록함으로써, 건물 내에서의 효율적인 공간 이용과 관리에 필요한 정보를 제공합니다.




# [건축물대장 기본개요 - 관리건축물대장pk]가 전유부의 pk 값이고 [건축물대장 기본개요 - 관리_상위_건축물대장_PK]가 표제부의 pk값 (2015년 3월 부터 추가)
# 출처: https://www.vw-lab.com/32 


# 신원메트로빌 남부순환로 1811
# 신원메트로빌 단지프로필
# 서울특별시 관악구 봉천동 870-13
# 면적유형 : 69㎡, 93㎡, 119㎡, 139B㎡, 138A㎡
# 규모 : 162세대 / 15층
# 사용승인일 : 2006.03.20
# 건설사 : (주)신원종합건설
# 난방/냉방 : 개별난방 / 개별냉방 [도시가스]
comp_idx = which(str_detect(mart_basicsummary_df$`관리_건축물대장_PK`, "11620-28553" ))

mart_basicsummary_df[comp_idx,] %>% data.frame



# 총괄표제부
comp_idx1 = which(mart_reptitle_df$`관리_건축물대장_PK` == "11620-28553")
rt = mart_reptitle_df[comp_idx1,] %>% data.frame 
rt # 없음


# 표제부
comp_idx2 = which(mart_title_df$`관리_건축물대장_PK` == "11620-28553")

tt = mart_title_df[comp_idx2,] %>% data.frame

tt$'높이.m.'
tt$'지상_층_수'
tt$'지하_층_수'
tt$'주_용도_코드_명'

# 층별개요
comp_idx3 = which(mart_floorsummary_df$`관리_건축물대장_PK` == "11620-28553")
fs = mart_floorsummary_df[comp_idx3,] %>% data.frame 
fs[order(as.numeric(fs$`층_번호`)), c("층_번호", "주_용도_코드_명", "기타_용도" ) ]

# 3층 부터 오피스텔
fs$'주_용도_코드_명'

# 계획
comp_idx4 = which(mart_zoning_df$`관리_건축물대장_PK` == "11620-28553")
zo = mart_zoning_df[comp_idx4,] %>% data.frame 
zo


# 부속지번
comp_idx5 = which(mart_additional_df$`관리_건축물대장_PK` == "11620-28553")
ad = mart_additional_df[comp_idx5,] %>% data.frame 
ad # 없음

# 면적
# size_pk = mart_size_df$`관리_건축물대장_PK`
# length(size_pk)

# size_idx = str_detect(size_pk, "11620-28553", )
# str(size_idx)
# mart_size_df %>%
  # filter(!is.na('관리_건축물대장_PK')) # %>%
  # filter('관리_건축물대장_PK' == "11620-28553") 


comp_idx_size = which(mart_size_df$`관리_건축물대장_PK` == "11620-28553")
comp_idx_size2 = which(mart_size_df$`도로명_대지_위치` == "서울특별시 관악구 남부순환로 1811") # 위치로도 없음
head(comp_idx_size)

# sz = mart_size_df[comp_idx_size,] %>% data.frame
# sz # 없음


# 하수처리
comp_idx8 = which(mart_wastewater_df$`관리_건축물대장_PK` == "11620-28553")
ww = mart_wastewater_df[comp_idx8,] %>% data.frame 
ww 

# 가격
comp_idx9 = which(mart_price_df$`관리_건축물대장_PK` == "11620-28553")
comp_idx9
pc = mart_price_df[comp_idx9,] %>% data.frame 
comp_idx10 = which(mart_price_df$`도로명_대지_위치` == "서울특별시 관악구 남부순환로 1811") # 위치로도 없음
comp_idx10 # 없음


# 전유부 (안 봐도 될 듯)
comp_idx6 = which(mart_byowner_df$`관리_건축물대장_PK` == "11620-100215701") # 기본개요의 상위PK, PK 둘 다 없음
comp_idx7 = which(mart_byowner_df$`도로명_대지_위치` == "서울특별시 관악구 남부순환로 1811") # 위치로도 없음

ow = mart_byowner_df[comp_idx7,] %>% data.frame 
ow # 없음


# 가스에너지
comp_idx11 = which(mart_gasenergy_df$`도로명_대지_위치` == "서울특별시 관악구 남부순환로 1811")
ge = mart_gasenergy_df[comp_idx11,] %>% data.frame 
comp_idx12 = which(mart_electricenergy_df$`도로명_대지_위치` == "서울특별시 관악구 남부순환로 1811") # 위치로도 없음
ee = mart_electricenergy_df[comp_idx12,] %>% data.frame 
# 없음
plot(ge$'사용_량.KWh.', type="l", col = "blue", ylab = "Energy Use (KWh)", xlab= "Month", main = "2023", sub = ge$'도로명_대지_위치')
lines(ee$'사용_량.KWh.', col="brown")



### integrate 
colnames(mart_basicsummary_df)
colnames(mart_reptitle_df)
colnames(mart_title_df)
colnames(mart_floorsummary_df)
colnames(mart_additional_df)
colnames(mart_wastewater_df)
colnames(mart_zoning_df)


### Processing By Region

# Seoul data

seoul_idx = substr(buildingregister_df$X9, 1,2) == 11
table(seoul_idx)
buildingregister_df = buildingregister_df[seoul_idx, ]
# 
# path_MART_problematic = paste0(path_data, "Raw data_backup/건축물대장/표제부 연면적 이상치_2023년 9월_종로구.xlsx")
# system.time({ # 0.7 sec
#   buildingregister_problematic_df = openxlsx::read.xlsx(path_MART_problematic)
# })
# nrow(buildingregister_problematic_df)
# colnames(buildingregister_problematic_df)
# # nrow(buildingregister_df)


# head(buildingregister_df)

# Building PK 
# [건축물대장 기본개요 - 관리건축물대장pk]가 전유부의 pk 값이고 [건축물대장 기본개요 - 관리_상위_건축물대장_PK]가 표제부의 pk값 
# 출처: https://www.vw-lab.com/32 [VWL:티스토리]
# 
# Building_problematic_PK = buildingregister_problematic_df$관리건축물대장PK
# 
# stopifnot(Building_problematic_PK %in% buildingregister_df$X0  %>% all)
# 
# 
# paste0(buildingregister_problematic_df$시군구코드, buildingregister_problematic_df$법정동코드)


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
path_DSM = paste0(path_data , "/S-MAP/DSM_Seoul.tif")
path_DTM = paste0(path_data , "/S-MAP/DEM_SEOUL/Seoul_DEM(1m)_230412.img")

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


