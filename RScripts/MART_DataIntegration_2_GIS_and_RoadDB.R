library(openxlsx)
library(sf)
library(data.table)
library(dplyr)
library(foreach)
library(stringr)
library(arrow)
library(ggplot2)



path_info = "~/Dropbox/Sustainable AI/Data/MART/"


# getwd()

path_data = "~/DATA_SHARED/" %>% path.expand
# setwd(path_data) # set working directory (to the folder where data files stored)

path_MART = paste0(path_data, "MART/")


source("RScripts/MART_Common.R")
system.time({ # 0.7 sec
  
  # 표제부
  # 표제부 건축물의 표제부를 관리
  # mart_title_df = arrow::read_parquet(paste0(path_MART, "MART_Title_djy_03_June2023.parquet"))  
  # colnames(mart_title_df) = readxl::read_xls(path = paste0(path_info, "MART 표제부 데이터구조_03.xls"), skip = 1)[,1][[1]]
  # mart_fullinfo_df = read_parquet(file =paste0(path_info, "MART_June2023_Attributes_ByTitlePK_6Nov2024.parquet"))
  mart_fullinfo_df = read_parquet(file =paste0(path_info, "MART_June2023_Attributes_ByTitlePK_23J.   une2025.parquet"))
  
  
})


# Select data with unique keys that occur only once
select_unique_keys <- function(data, key_column) {
  out =  data %>%
    group_by({{ key_column }}) %>%
    filter(n() == 1) 
  return(out)
}


ROAD_DB_FNAME = paste0(path_data, "RoadName/RoadNameBuildingDB_Guide.xlsx")

road_bd_db_info = read.xlsx(path.expand(ROAD_DB_FNAME))
road_bd_db_colnames = road_bd_db_info$'컬럼명'


# # Read GIS 건물통합정보
# 
# path_BuildingSHP = paste0(path_data, "GIS건물통합정보/전국GIS통합정보_20230615/AL_11_D010_20230615/AL_11_D010_20230615.shp")
# # path_BuildingSHP_new = paste0(path_data, "Raw data_backup/GIS건물통합정보월간/Seoul/AL_11_D010_20230615/AL_11_D010_20230615_UTF8_NoOverlap.shp")
# 
# buildingSHP = read_sf(path_BuildingSHP, options = "ENCODING=EUC-KR")
# colnames(buildingSHP)
# head(buildingSHP)
# head(buildingSHP$A4)
# 
# buildingSHP$Building_PK = paste0(substr(buildingSHP$A3, 1,5), "-", buildingSHP$A19)#, "_", buildingSHP$A5)


# mart_basicsummary_df[mart_basicsummary_df$'Building_PK' == "11620-100280288", ] %>% data.table

# # alt PK 
# pk_title_alt_v = paste0(mart_title_df$'시군구_코드', "",mart_title_df$'법정동_코드', "1", mart_title_df$'번', mart_title_df$'지' )
# # pk_title_alt_v2 = paste0(mart_title_df$'시군구_코드', "",mart_title_df$'법정동_코드', "2", mart_title_df$'번', mart_title_df$'지' )
# # 
# # 
# # pk_title_alt_vr = paste0(mart_title_df$'시군구_코드', "",mart_title_df$'법정동_코드', mart_title_df$'대지_구분_코드', mart_title_df$'번', mart_title_df$'지' )



# table(buildingSHP$대지_구분_코드)

# pk_title_alt_v_non = paste0(mart_title_df$시군구_코드, "",mart_title_df$법정동_코드,  mart_title_df$번,  mart_title_df$지 )

# table(buildingSHP$A2 %in% pk_title_alt_v)

# PK 안 맞는경우 두 번째 
# "1159010200101840224" # 재개발 부지
# "1141011000100030292"
# 
# which(pk_title_alt_v == "1141011000100030292")


# which(pk_title_alt_v == "114101020010007")

# a = mart_title_df[which(pk_title_alt_v_add == "1141011000100030508"), ]
# a = mart_title_df[which(pk_title_alt_v_add == "114101020010007"),] # 0073"), ] # 재개발?

#  

# tb1 = table(buildingSHP$Building_PK) 
# head(tb1[tb1>1])

# data.frame(buildingSHP[buildingSHP$Building_PK == "11110-11906",])
# data.frame(buildingSHP[buildingSHP$Building_PK == "11110-29280",])


# buildingSHP_unique = buildingSHP %>% dplyr::distinct(Building_PK, .keep_all = T)
# 
# nrow(buildingSHP)
# nrow(buildingSHP_unique)

# # PK_SHP = buildingSHP$Building_PK %>% unique
# # length(PK_SHP)
# 

# 도로명 주소로 확인하니 폐지된 주소 
# 아니면 신규?? 이상함..
# jhm_idx0  = which(str_detect(mart_basicsummary_df$'도로명_대지_위치', pattern = "자하문로1길 49"))
# jhm_idx0
# jhm_idx00  = which(str_detect(mart_basicsummary_df$대지_위치, pattern = "필운동 152"))
# jhm_idx00
# 
# mart_basicsummary_df[jhm_idx00, ] %>% data.table
# 
# 
# gp_idx = which(str_detect(mart_title_df$`건폐_율(%)`, pattern = "49.733"))
# mart_title_df[gp_idx, ]
# 
# jhm_idx  = which(str_detect(mart_title_df$'도로명_대지_위치', pattern = "자하문로1길 46"))
# mart_title_df[jhm_idx, ] %>% data.table
# jhm_idx2  = which(str_detect(mart_title_df$'대지_위치', pattern = "종로구 필운동 152"))
# mart_title_df[jhm_idx2, ] %>% data.table
# 
# jhm_idx3  = which(str_detect(mart_basicsummary_df$'대지_위치', pattern = "종로구 필운동 152"))
# mart_basicsummary_df[jhm_idx3, ] %>% data.table
# 
# jhm_idx4  = which(str_detect(mart_basicsummary_df$Building_PK, pattern= "2842451"))
# jhm_idx5  = which(str_detect(mart_basicsummary_df$관리_상위_건축물대장_PK, pattern= "2842451"))
# jhm_idx5
# jhm_idx6  = which(str_detect(mart_floorsummary_df$도로명_대지_위치, pattern= "자하문로1길 4"))
# mart_floorsummary_df[jhm_idx6,] %>% data.table
# 
# # which(str_detect(mart_title_df$Building_PK, pattern = "2842451"))
# which(pk_title_v  == "11110-1000000000000002842451")




### 

# floor_pk = mart_floorsummary_df$`Building_PK` %>% unique
# floor_pk = setdiff(floor_pk, "48250-102074784") # 표제부에 없는 한림풀에버7단지


# pktb1 = table(mart_floorsummary_df$'Building_PK')
# 
# # 여러 층 있는 건물들
# multifloor_pk = names(pktb1 > 1)
# 
# mart_title_multifloor_df = mart_title_df[mart_title_df$'Building_PK' %in% multifloor_pk, ]
# nrow(mart_title_multifloor_df)
# floor_over_v = as.numeric(mart_title_multifloor_df$'지상_층_수')
# floor_under_v = as.numeric(mart_title_multifloor_df$'지하_층_수')
# 
# table(mart_title_multifloor_df$'지상_층_수')
# table(mart_title_multifloor_df$'지하_층_수')
# 
# 
# table(is.na(floor_over_v))
# table(is.na(floor_under_v))
# 
# floor_total_v = floor_over_v + floor_under_v
# table(floor_over_v == 0) # 
# table(floor_under_v == 0 )
# table(floor_under_v == 0 )
# table(floor_total_v == 0 )
# table(floor_total_v == 1 )

# floor_total_df = data.table(cbind(PK = mart_title_multifloor_df$'Building_PK', NUM_OF_FLOORS_RECORDED = as.numeric(floor_total_v)))
# 
# 
# ## 표제부의 층수와 비교
# 
# 
# floor_byfloorsummary_df = cbind(PK = names(pktb1), NUM_OF_FLOORS = as.numeric(pktb1)) %>% data.table
# 
# floor_byfloorsummary_df2 = left_join(floor_byfloorsummary_df, floor_total_df, by = "PK")
# 
# floor_byfloorsummary_df2$NUM_OF_FLOORS = as.numeric(floor_byfloorsummary_df2$NUM_OF_FLOORS)
# floor_byfloorsummary_df2$NUM_OF_FLOORS_RECORDED = as.numeric(floor_byfloorsummary_df2$NUM_OF_FLOORS_RECORDED)
# 
# 
# # plot(floor_byfloorsummary_df2$NUM_OF_FLOORS_RECORDED, floor_byfloorsummary_df2$NUM_OF_FLOORS)
# p1 <- ggplot(floor_byfloorsummary_df2, aes(x = NUM_OF_FLOORS_RECORDED, y = NUM_OF_FLOORS)) +
#   geom_bin2d() +
#   scale_fill_continuous(type = "viridis") +
#   # stat_density_2d(aes(fill = ..level..), geom = "polygon", colour="white")+ 
#   # geom_point(color = "blue", size = 0.1) +  # Custom point color and size
#   geom_smooth(method = "loess", color = "red") +  # Adds a linear regression line
#   labs(title = "Number of Floors (MART)",
#        x = "NUM_OF_FLOORS (counted)",
#        y = "NUM_OF_FLOORS_RECORDED") + 
#   xlim(0, 100) +
#   ylim(0, 100)
# # theme_minimal()
# 
# ggsave(plot = p1, filename = "NUM_OF_FLOORS_RECORDED_LOESS.jpg", width = 30, height = 24)
# 

### 

# str_remove_all("a a b. ", pattern = "\\ ")

# mart_floorsummary_df$'층_번호_명' = str_remove_all(mart_floorsummary_df$'층_번호_명', "\\ ")
# 
# mart_floorsummary_df[is.na(mart_floorsummary_df$'층_구분_코드'),]
# table(mart_floorsummary_df$'층_번호_명') %>% sort %>% tail(100)
# 
# table(mart_floorsummary_df$'층_구분_코드_명') %>% data.table
# 
# mart_floorsummary_df_empty = mart_floorsummary_df[is.na(mart_floorsummary_df$'층_구분_코드'),]
# table(mart_floorsummary_df_empty$'층_번호_명')
# table(mart_floorsummary_df_empty$'층_번호_명' %>% is.na)
# table(mart_floorsummary_df_empty$'층_번호') #  %>% is.na)
# table(mart_floorsummary_df_empty$'층_번호', mart_floorsummary_df_empty$'층_번호_명') #  %>% is.na)
# 
# floornames_v = names(table(mart_floorsummary_df$'층_번호_명'))
# 
# floornames_v[str_detect(floornames_v, "하 1층")] 
# floornames_v[str_detect(floornames_v, "지하 1층")] 
# floornames_v[str_detect(floornames_v, "하  1층")] 
# 
# floornames_v[str_detect(floornames_v, "1층")] 
# floornames_v[str_detect(floornames_v, "1 층")] 
# floornames_v[str_detect(floornames_v, "1  층")] 
# 
# 
# floorno_v = mart_floorsummary_df$'층_번호'
# table(mart_floorsummary_df$'층_번호_명'[floorno_v==1])




# mart_fullinfo_df = cbind(mart_title_df, mart_zoning_byPK2, mart_floorsummary_mainuse_count_byPK,  mart_floorsummary_otheruse_count_byPK)
# colnames(mart_fullinfo_df)[1] = "Building_PK"
# mart_fullinfo_df$"Building_PK...1" = NULL



# 지역 별 처리 

# list.dirs(paste0(path_data, "GIS건물통합정보/전국GIS통합정보_20230615/"))

# 11	서울특별시
# 26	부산광역시
# 27	대구광역시
# 28	인천광역시
# 29	광주광역시
# 30	대전광역시
# 31	울산광역시
# 36  세종시 
# 41	경기도
# 43	충청북도
# 44	충청남도
# 45	전라북도
# 46	전라남도 (2개 파일)
# 47	경상북도 (3개 파일)
# 48	경상남도 (2개 파일)
# 50	제주도
# 51  (구 42)	강원도


PROVINCE_CODE = c(11, 26, 27, 28, 29, 30, 31, 36, 41, 43, 44, 45, 46, 47, 48, 50, 51)
PROVINCE_NAME = c("Seoul", "Busan", "Daegu", "Incheon", "Gwangju", "Daejeon", "Ulsan", "Sejong", 
                  "Gyeonggi", "Chungbuk", "Chungnam", "Jeonbuk", "Jeonnam", "Gyeongbuk", "Gyeongnam", 
                  "Jeju", "Gangwon")
PROVINCE_NAME_KOR = c("서울", "부산", "대구", "인천", "광주", "대전", "울산", "세종", 
                      "경기", "충북", "충남", "전북특별자치도", "전남", "경북", "경남", 
                      "제주", "강원특별자치도")
# 
# shp_names = paste0(path_data, "GIS건물통합정보/전국GIS통합정보_20230615/AL_", PROVINCE_CODE, "_D010_20230615/AL_", PROVINCE_CODE, "_D010_20230615.shp")
# 
# # r_idx = 15 # 경남
# r_idx = 1 # 서울
# 
# gc()
# 
# 
# for(r_idx in seq_along(PROVINCE_CODE)) {
#   
#   shp_name = shp_names[r_idx] 
#   print(PROVINCE_NAME[r_idx])
#   
#   shp_prefix = str_split(shp_name, "\\.shp", simplify = T)[1]
#   shp_out_name = paste0(shp_prefix, "_MARTinfo.gpkg")
#   
#   
#   shp_names_tmp = list.files(dirname(shp_prefix), pattern = basename(paste0("\\.shp")))
#   
#   # 2개나 3개 파일 있는 경우 
#   buildingSHP_l = foreach(shp_name = shp_names_tmp) %do% { 
#     print(shp_name)
#     
#     shp_tmp = read_sf(paste0(dirname(shp_prefix), "/", shp_name), options = "ENCODING=EUC-KR")
#     
#     empty_idx = which(sf::st_is_empty(shp_tmp) )
#     
#     if (length(empty_idx) > 0) {
#       shp_tmp = shp_tmp[-empty_idx, ]  
#     }
#     
#     if (st_geometry_type(shp_tmp, F) == "POLYGON") { 
#       print("cast to MULTIPOLYGON") # slow 
#       shp_tmp = st_cast(shp_tmp, "MULTIPOLYGON")  # geometry type이 멀티폴리곤이 아니고 폴리곤인 경우 있음 
#     }
#     return(shp_tmp)
#   }
#   
#   buildingSHP = do.call(rbind, buildingSHP_l)
#   rm(buildingSHP_l)
#   
#   # colnames(buildingSHP)
#   # head(buildingSHP)
#   # head(buildingSHP$A4)
#   
#   buildingSHP$Building_PK = paste0(substr(buildingSHP$A3, 1,5), "-", buildingSHP$A19)#, "_", buildingSHP$A5)
#   
#   
#   
#   PK_SHP_FOUND_IDX = buildingSHP$Building_PK %in% pk_title_v
#   buildingSHP$PK_SOURCE = "PK"
#   buildingSHP$PK_SOURCE[!PK_SHP_FOUND_IDX] = NA
#   
#   # A1 GIS건물통합식별번호
#   # "건물공간정보DB 식별자 (층별번호, 호별번호는 '0'으로 통일함)
#   # * 건축물생성년도(4)+위치정보(x,y)(16)+층별정보(지상 _지하)(5)+호별정보(3)"
#   
#   buildingSHP[1,] %>% data.frame
#   # 19717286, 45426138
#   # st_centroid(buildingSHP[1,]$geometry) # centroid
#   # 층별
#   
#   # A2 고유번호
#   # 각 필지를 서로 구별하기 위하여 필지마다 붙이는 고유한 번호 
#   
#   
#   A2_1_idx = buildingSHP$A2 %in% pk_title_alt_v 
#   A2_2_idx = buildingSHP$A2 %in% pk_title_alt_v2
#   A2_r_idx = buildingSHP$A2 %in% pk_title_alt_vr
#   
#   A2_1_idx_final = (!PK_SHP_FOUND_IDX) & A2_1_idx
#   A2_2_idx_final = (!PK_SHP_FOUND_IDX) & (!A2_1_idx) & A2_2_idx
#   A2_r_idx_final = (!PK_SHP_FOUND_IDX) & (!A2_1_idx) & (!A2_2_idx) & A2_r_idx
#   
#   table(A2_r_idx_final)
#   
#   
#   PK_A2_1 = pk_title_v[match(buildingSHP$A2, pk_title_alt_v )][A2_1_idx_final]
#   buildingSHP$Building_PK[A2_1_idx_final] = PK_A2_1
#   PK_A2_2 = pk_title_v[match(buildingSHP$A2, pk_title_alt_v2 )][A2_2_idx_final]
#   buildingSHP$Building_PK[A2_2_idx_final] = PK_A2_2
#   
#   buildingSHP$PK_SOURCE[A2_1_idx_final] = "A2_1"
#   buildingSHP$PK_SOURCE[A2_2_idx_final] = "A2_2"
#   
#   # table(buildingSHP$PK_SOURCE)
#   # aa = buildingSHP[is.na(buildingSHP$PK_SOURCE),]
#   # str(aa)
#   
#    
#   
#   (table(buildingSHP$PK_SOURCE) / nrow(buildingSHP) ) %>% sum
#   
#   
#   
#   
#   # Give additional information   
#   
#   
#   # unique(mart_zoning_df$Building_PK) %>% length
#   # nrow(mart_zoning_df)
#   
#   buildingSHP = left_join(buildingSHP, y= mart_fullinfo_df, by = c("Building_PK" ))
#   # buildingSHP = left_join(buildingSHP, y= mart_zoning_byPK2, by = c("Building_PK" ))
#   # buildingSHP = left_join(buildingSHP, y= mart_floorsummary_mainuse_count_byPK2, by = c("Building_PK" ))
#   # buildingSHP = left_join(buildingSHP, y= mart_floorsummary_otheruse_count_byPK2, by = c("Building_PK" ))
#   
#   # 주상복합
#   buildingSHP$RESIDENTIAL = NA
#   buildingSHP$RESIDENTIAL[ buildingSHP$Building_PK %in% MIXED_USE_PK ] = "MIXED"
#   buildingSHP$RESIDENTIAL[ buildingSHP$Building_PK %in% RESIDENTIAL_PK] = "RESIDENTIAL"
#   
#   
#   write_sf(buildingSHP, paste0(shp_out_name), options = "ENCODING=UTF-8")
#   
# }
#   
# 시기 차로 매칭 안 되는 경우 있음  
# buildingSHP_notmatched = buildingSHP[!(buildingSHP$BD_MGT_SN %in% road_db$BD_MGT_SN),]
# write_sf(buildingSHP_notmatched, "buildingSHP_notmatched.gpkg")
# 디에이치퍼스티어아이파크 개포주공아파트 1단지를 재건축 등이 시기 차이로 없는 것으로 



mart_title_sido_v = substr(mart_fullinfo_df$'시군구_코드', 1,2) %>% as.numeric



# shp_names = paste0(path_data, "GIS건물통합정보/전국GIS통합정보_20230615/AL_", PROVINCE_CODE, "_D010_20230615/AL_", PROVINCE_CODE, "_D010_20230615.shp")



gc()
# zip_names = paste0(path_data, "도로명주소/SHP/도로명주소건물/202306/", PROVINCE_NAME, ".zip")  

# 대지구분코드
# 0:대지 1:산 2:블록



# table(is.na(mart_title_df$새주소_도로_코드))
# table((mart_title_df$새주소_도로_코드)=="")




# 건물정보 DB 레이아웃 (MS949)
# 
# 순번	컬럼명	크기	형식	PK	비고
# 1	법정동코드	10	문자		
# 2	시도명	40	문자		
# 3	시군구명	40	문자		
# 4	법정읍면동명	40	문자		
# 5	법정리명	40	문자		
# 6	산여부	1	문자		0:대지, 1:산
# 7	지번본번(번지)	4	숫자		
# 8	지번부번(호)	4	숫자		
# 9	도로명코드	12	문자		시군구코드(5)+도로명번호(7)
# 10	도로명	80	문자		
# 11	지하여부	1	문자		0:지상, 1:지하, 2:공중, 3:수상
# 12	건물본번	5	숫자		
# 13	건물부번	5	숫자		
# 14	건축물대장건물명	40	문자		
# 15	상세건물명	100	문자		
# 16	건물관리번호	25	문자	PK	
# 17	읍면동일련번호	2	문자		
# 18	행정동코드	10	문자		참고용
# 19	행정동명	20	문자		참고용
# 20	우편번호	5	문자		2015. 8. 1 이후 기초구역번호(신우편번호) 제공
# 21	우편일련번호	3	문자		2015. 8. 1 이후 미제공(NULL)
# 22	다량배달처명	40	문자		2015. 8. 1 이후 미제공(NULL)
# 23	이동사유코드	2	문자		31:신규, 34:변동, 63:폐지,
# 72:건물군내일부건물폐지,
# 73:건물군내일부건물생성
# 24	고시일자	8	문자		YYYYMMDD
# 25	변동전도로명주소	25	문자		NULL
# 26	시군구용건물명	40	문자		
# 27	공동주택여부	1	문자		0:비공동주택, 1:공동주택
# 28	기초구역번호	5	문자		
# 29	상세주소여부	1	문자		0:미부여, 1:부여
# 30	비고1	15	문자		
# 31	비고2	15	문자		


# 도로명주소 API에서 제공되고 있는 코드를 조합하여 
# 도로명주소관리번호를 생성하는 방법을 정리해드립니다.
# 
# 도로명주소관리번호(26자리)는 다음과 같이 구성되어 있습니다.
# - 시군구코드(5) + 읍면동(3) + 도로명번호(7) + 지하여부(1) + 건물본번(5) + 건물부번(5)
# 
# 도로명주소 API에서 제공되고 있는 코드 정보는 다음과 같이 구성되어 있습니다.
# - 행정구역코드(admCd) 〓 시군구코드(5) + 읍면동코드(3) + 리코드(2) 
# 예시) 3611011000 〓  36110 + 110 + 00 
# 
# - 도로명코드(rnMgtSn) 〓 시군구코드(5) + 도로명번호(7)
# 예시) 361103258085 〓 36110 + 3258085
# 
# - 지하여부(udrtYn) 〓 0 또는 1
# 예시) 0:지상, 1:지하
# 
# - 건물본번(buldMnnm) 〓 숫자 5자리
# 예시) 자릿수가 부족하면 앞자리에 0을 넣어 5자리를 만든다.
# 572 -> 00572
# 
# - 건물부번(buldSlno) 〓 숫자 5자리
# 예시) 자릿수가 부족하면 앞자리에 0을 넣어 5자리를 만든다.
# 0 -> 00000
# 
# 위 API에서 제공하는 코드 구성 정보를 참고하여 도로명주소관리번호를 조합하여 사용하실 수 있습니다
# - 시군구코드(5) + 읍면동(3) + 도로명번호(7) + 지하여부(1) + 건물본번(5) + 건물부번(5) 〓 도로명주소관리번호(26)
# 예시 ) 36110 + 110 + 3258085 + 0 + 00572 + 00000 〓 36110110325808500057200000
# 


# r_idx = 15 # 경남
r_idx = 1 # 서울
r_idx = 13 # 전남
r_idx = 5 # 광주


for(r_idx in (seq_along(PROVINCE_CODE))) {
  
  
  print(PROVINCE_NAME[r_idx])
  province_code_tmp = (PROVINCE_CODE[r_idx])
  province_name_tmp = (PROVINCE_NAME[r_idx])
  
  
  
  # 도로명전자지도의 건물자료 
  dt_dir = paste0(path_data, "RoadName/SHP/202306/", province_name_tmp, "/", province_code_tmp, "000")
  shp_name = list.files(dt_dir, pattern = "TL_SPBD_BULD[0-9a-zA-Z._]*\\.shp$", full.names = T)
  shp_tmp = read_sf(shp_name, options = "ENCODING=CP949") # MS-949
  
  empty_idx = which(sf::st_is_empty(shp_tmp) )
  
  if (length(empty_idx) > 0) {
    shp_tmp = shp_tmp[-empty_idx, ]  
  }
  
  if (st_geometry_type(shp_tmp, F) == "POLYGON") { 
    print("cast to MULTIPOLYGON") # slow 
    shp_tmp = st_cast(shp_tmp, "MULTIPOLYGON")  # geometry type이 멀티폴리곤이 아니고 폴리곤인 경우 있음 
  }
  
  buildingSHP = shp_tmp
  rm(shp_tmp)
  
  
  table( buildingSHP$EQB_MAN_SN == 0)
  # 여기서 EQB 번호가 있으면 상세에 건물이 있음. 번호 없는 집합건물은 제외 
  # buildingGroupSHP = buildingGroupSHP %>% filter(EQB_MAN_SN== 0 )
  
  # 도로명전자지도의 건물군자료 
  shp_name = list.files(dt_dir, pattern = "TL_SPBD_EQB.shp$", full.names = T)
  shp_tmp = read_sf(shp_name, options = "ENCODING=CP949") # MS-949
  
  empty_idx = which(sf::st_is_empty(shp_tmp) )
  
  if (length(empty_idx) > 0) {
    shp_tmp = shp_tmp[-empty_idx, ]  
  }
  
  if (st_geometry_type(shp_tmp, F) == "POLYGON") { 
    print("cast to MULTIPOLYGON") # slow 
    shp_tmp = st_cast(shp_tmp, "MULTIPOLYGON")  # geometry type이 멀티폴리곤이 아니고 폴리곤인 경우 있음 
  }
  
  buildingGroupSHP = shp_tmp
  rm(shp_tmp)
  
  
  table( buildingSHP$EQB_MAN_SN == 0)
  # 여기서 EQB 번호가 있으면 상세에 건물이 있음. 번호 없는 집합건물은 제외 
  # buildingGroupSHP = buildingGroupSHP %>% filter(EQB_MAN_SN== 0 )
  
  
  
  ### MART data 
  mart_fullinfo_region_df = mart_fullinfo_df[mart_title_sido_v %in% province_code_tmp, ]
  mart_fullinfo_region_df$'도로명_대지_위치' = str_squish(mart_fullinfo_region_df$'도로명_대지_위치')
  
  
  # # 11650_4163462_0_69_37 군사시설. 빌딩 도형 없음
  # mart_fullinfo_region_df[which(pk_road_tmp == "11650_4163462_0_69_37"), ] %>% data.frame
  # # 서울특별시 강서구 강서로 266 우장산 아이파크 이편한세상  
  # mart_fullinfo_region_df[which(pk_road_tmp == "11500_3115001_0_266_0"), ] %>% data.frame
  
  # 
  road_db_fname = paste0(path_data, "/RoadName/202306_RoadNameBuildingDB/build_", tolower(province_name_tmp), ".txt")
  
  # Converted to UTF-8 apriori
  road_db = read.csv(road_db_fname, sep = "|", header = F, colClasses = "character") %>% data.table
  # str(road_db)
  # nrow(road_db)
  
  colnames(road_db) = road_bd_db_colnames
  colnames(road_db)[16] = "BD_MGT_SN"
  
  
  # 건물군 자료 
  # - 시군구코드(5) + 읍면동(3) + 도로명번호(7) + 지하여부(1) + 건물본번(5) + 건물부번(5) 〓 도로명주소관리번호(26)
  head(road_db)
  
  
  
  # 상세건물의 경우 건물관리번호로 바로 매칭 
  buildingSHP_0 = left_join(buildingSHP, road_db, by = "BD_MGT_SN")
  # colnames(buildingGroupSHP)
  nrow(buildingSHP_0)
  stopifnot((unique(buildingSHP_0$BD_MGT_SN) %>% length) == nrow(buildingSHP))
  # table(is.na(buildingGroupSHP$시군구명))
  
  
  head(buildingGroupSHP)
  
  
  # idx = which(road_db$V9 == "115303000028") # 경남아너스빌 (115603118028)
  # idx = which(road_db$V9 == "115303000028") # 경남아너스빌 (115603118028)
  
  
  # table(table(buildingSHP$BD_MGT_SN))
  # table(table(road_db$BD_MGT_SN))
  
  
  
  buildingSHP_0$BULD_NM = str_squish(buildingSHP_0$BULD_NM  )
  
  
  
  # Join with MART data (1st step)
  
  
  mart_fullinfo_region_df$BD_MATCHING_KEY1 = paste0(mart_fullinfo_region_df$'새주소_도로_코드', mart_fullinfo_region_df$'새주소_지상지하_코드', formatC(as.numeric(mart_fullinfo_region_df$'새주소_본_번'), width = 5,  flag = "0"), formatC(as.numeric(mart_fullinfo_region_df$'새주소_부_번'), width = 5,  flag = "0"))
  nrow(mart_fullinfo_region_df)
  
  # Unique 한 경우만 매칭 시킴
  mart_title_region_forJ1 = select_unique_keys(mart_fullinfo_region_df[!is.na(mart_fullinfo_region_df$'새주소_도로_코드'), ], BD_MATCHING_KEY1)  
  
  # sample(mart_title_region_forJ1$BD_MATCHING_KEY1, 100)
  nrow(mart_title_region_forJ1)
  
  
  buildingSHP_0$BD_MATCHING_KEY1 = paste0(buildingSHP_0$'SIG_CD', buildingSHP_0$'RN_CD',  buildingSHP_0$'지하여부', formatC(as.numeric(buildingSHP_0$BULD_MNNM), width = 5,  flag = "0"), formatC(as.numeric(buildingSHP_0$BULD_SLNO), width = 5,  flag = "0"))
  
  head(mart_title_region_forJ1$BD_MATCHING_KEY1)
  head(buildingSHP_0$BD_MATCHING_KEY1)
  
  buildingSHP_0$BD_MATCHING_KEY1 =  str_replace_all(buildingSHP_0$BD_MATCHING_KEY1, "NA", "")
  buildingSHP_0$BD_MATCHING_KEY1 =  str_replace_all(buildingSHP_0$BD_MATCHING_KEY1, " ", "")
  
  mart_title_region_forJ1$BD_MATCHING_KEY1 =  str_replace_all(mart_title_region_forJ1$BD_MATCHING_KEY1, "NA", "")
  mart_title_region_forJ1$BD_MATCHING_KEY1 =  str_replace_all(mart_title_region_forJ1$BD_MATCHING_KEY1, " ", "")
  
  
  tmp_idxs = which(str_detect(mart_fullinfo_region_df$건물_명, pattern = "해링턴플레이스"))
  # 
  unique(mart_fullinfo_region_df[tmp_idxs, ]$Building_PK)
  (mart_fullinfo_region_df[tmp_idxs, ]$BD_MATCHING_KEY1)
  
  tmp_sf = (mart_fullinfo_region_df[tmp_idxs, ])
  tmp_sf$FLOOR_NO = NULL
  tmp_sf$OTHER_ZONING_INFO = NULL
  tmp_sf$ZONING_CODE = NULL
  
  # write.xlsx(tmp_sf,   "효성해링턴플레이스.xlsx")
  
  unique(tmp_sf$BD_MATCHING_KEY1)
  
  
  #  바로 조인 
  buildingSHP_J1 = left_join(buildingSHP_0, mart_title_region_forJ1, by = "BD_MATCHING_KEY1")
  # table(table(buildingSHP_J1$'Building_PK'))
  buildingSHP_J1 = buildingSHP_J1[!is.na(buildingSHP_J1$'Building_PK'), ]
  
  which(buildingSHP_J1$Building_PK == "41463-100375509")
  
  
  
  # Join 후 PK에 중복 있음 
  # table(table(buildingSHP_J1$'Building_PK'))
  
  buildingSHP_J1 = select_unique_keys(buildingSHP_J1, Building_PK)
  nrow(buildingSHP_J1) / nrow(buildingSHP_0) # 53% matched (Seoul ) 12% (Jeonnam)
  
  # match 되지 않은 경우 
  buildingSHP_forJ2 = buildingSHP_0[!(buildingSHP_0$BD_MGT_SN %in% buildingSHP_J1$BD_MGT_SN), ]
  nrow(buildingSHP_forJ2)
  
  
  # 아마도 MART 데이터에서 Unique 하지 않은 경우. 
  mart_title_region_forJ2 = mart_fullinfo_region_df  [!(mart_fullinfo_region_df$'Building_PK' %in% buildingSHP_J1$'Building_PK'), ]
  nrow(mart_title_region_forJ2)
  
  mart_title_region_forJ2$BD_MATCHING_KEY2 = paste0(mart_title_region_forJ2$'시군구_코드',mart_title_region_forJ2$'법정동_코드', "_",  mart_title_region_forJ2$'대지_구분_코드',"_",  mart_title_region_forJ2$'새주소_지상지하_코드', "_", formatC(as.numeric(mart_title_region_forJ2$'번'), width = 5,  flag = "0"), formatC(as.numeric(mart_title_region_forJ2$'지'), width = 5,  flag = "0")) # , "_", mart_title_region_forJ2$'건물_명') # , "_", mart_title_region_forJ2$'동_명') 
  
  table(table(mart_title_region_forJ2$BD_MATCHING_KEY2))
  
  # Unique 한 경우만 매칭 시킴
  mart_title_region_forJ2 = select_unique_keys(mart_title_region_forJ2, BD_MATCHING_KEY2)
  nrow(mart_title_region_forJ2)
  
  
  # dta = buildingGroupSHP_forJ2[buildingGroupSHP_forJ2$건축물대장건물명 == "워커힐현대빌",]  %>% data.frame
  # dtb = mart_fullinfo_region_df[mart_fullinfo_region_df$건물_명 == "워커힐현대빌",] 
  # dtb = dtb[!is.na(dtb$BD_MATCHING_KEY1), ] %>% data.frame
  
  # dta = buildingGroupSHP_forJ2[buildingGroupSHP_forJ2$건축물대장건물명 == "워커힐현대빌",]  %>% data.frame
  # dtb = mart_fullinfo_region_df %>% filter(도로명_대지_위치 == "전라남도 나주시 산포면 등수평야길 110")
  # dtb %>% data.frame
  # dtc = mart_fullinfo_region_df %>% filter(건물_명 == "크라운제과 순천영업소")
  # dtc
  # dtd = mart_fullinfo_region_df %>% filter(새주소_도로_코드 == "461504649359" & 번 == "0149")
  # dtd %>% data.frame
  # unique 하지 않아도 부여해야함 (집합건축물이 건축물대장에 1개만 등록)
  
  buildingSHP_forJ2$BD_MATCHING_KEY2 = paste0(buildingSHP_forJ2$'법정동코드', "_", buildingSHP_forJ2$'산여부', "_", buildingSHP_forJ2$'지하여부',"_", formatC(as.numeric(buildingSHP_forJ2$'지번본번(번지)'), width = 5,  flag = "0"), formatC(as.numeric(buildingSHP_forJ2$'지번부번(호)'), width = 5,  flag = "0")) # , "_", buildingSHP_forJ2$'건축물대장건물명') # , "_", buildingSHP_forJ2$'상세건물명') 
  
  buildingSHP_forJ2$BD_MATCHING_KEY2 =  str_replace_all(buildingSHP_forJ2$BD_MATCHING_KEY2, "NA", "")
  buildingSHP_forJ2$BD_MATCHING_KEY2 =  str_replace_all(buildingSHP_forJ2$BD_MATCHING_KEY2, " ", "")
  
  mart_title_region_forJ2$BD_MATCHING_KEY2 =  str_replace_all(mart_title_region_forJ2$BD_MATCHING_KEY2, "NA", "")
  mart_title_region_forJ2$BD_MATCHING_KEY2 =  str_replace_all(mart_title_region_forJ2$BD_MATCHING_KEY2, " ", "")
  
  
  
  # unique 하지 않음
  table(table(buildingSHP_forJ2$BD_MATCHING_KEY2))
  
  # Unique 한 경우만 매칭 시킴
  buildingSHP_forJ2 = select_unique_keys(buildingSHP_forJ2, BD_MATCHING_KEY2)
  nrow(buildingSHP_forJ2)
  
  
  # table(buildingGroupSHP_forJ2$BD_MATCHING_KEY1_2 %in% mart_title_region_forJ2_2$BD_MATCHING_KEY1_2)
  
  buildingSHP_J2 = left_join(buildingSHP_forJ2, mart_title_region_forJ2, by = "BD_MATCHING_KEY2")
  table(is.na(buildingSHP_J2$'Building_PK'))
  
  buildingSHP_J2 = buildingSHP_J2[!is.na(buildingSHP_J2$'Building_PK'), ]
  # table(is.na(buildingSHP_J2$Building_PK))
  
  # 위에서 처리 함
  (nrow(buildingSHP_J1) + nrow(buildingSHP_J2))/ nrow(buildingSHP_0) # 77% matched (Seoul ) 16% (Jeonnam)
  
  
  # 
  # itw = buildingGroupSHP_forJ2[buildingGroupSHP_forJ2$BD_MGT_SN == "1117013000101900010009215",]
  # itw %>% data.frame
  # itw_mart = mart_fullinfo_region_df[mart_fullinfo_region_df$Building_PK == "11170-15025", ]
  # 
  # 
  # itw_mart %>% data.frame
  # 
  # 안되는 경우 
  # 공공건물 (지하철역)
  # 개별 건물 폴리곤 매칭 안 되고 (건물 부번 정보가 건축물 대장에 없음)
  # 집합건물만 되는 경우, 이 때 집합건물은 폴리곤이 대지 까지 포함해서 빌딩은 아님 
  
  buildingSHP_forJ3 = buildingSHP_0[!( buildingSHP_0$BD_MGT_SN %in% c(buildingSHP_J1$BD_MGT_SN, buildingSHP_J2$BD_MGT_SN)), ]
  
  
  # 홍릉로29길
  # 건축물대장이없는 경우도 있다 (무허가 건물 등. 도로명 주소는 있음)
  # 그런데 건축물대장을 열람 또는 발급받으려고 했더니, 건축물대장이 없는 경우가 있다. 건축물대장이 없는 이유는 1991년에 건축법이 개정되면서 신설된 ‘건축물대장의 기재 및 관리 등에 관한 규칙’ 때문이다.
  
  # 이 규칙은 건축법 제38조에 의하여 만들어진 것으로 1992.6.1 시행되었는데, 그 전에는 건축물 공부가 건축물대장(1975년 신설)이 아니라 주택은 가옥대장, 건축물(상가)은 건축물관리대장이 있었다.(규칙 부칙 제2조) 이 공부를 건축물대장으로 통합ㆍ일원화하면서 건축법의 기준에 적합하지 않는 건축물은 건축물대장으로 이기(移記)하지 못하였기 때문이다.(건축법시행령제25조) 그래서 건축물대장이 없는데 건물등기부가 있는 건축물이 있다. 이런 건물은 주로 도시지역에 있다.
  
  # 그리고 비도시지역의 경우에 건축물대장이 없는 경우는, 2006.5.8까지 건축허가나 신고 없이 지을 수 있는 건축물이 있었기 때문이다. 2006.5.8 이전에는 농지나 임야를 대지로 전용하여 건축물을 짓기 위해서는, 건축허가나 신고 그리고 개발행위허가 없이 단순히 농지전용이나 산지전용허가(신고)를 받아서 먼저 건축이 가능했다.
  
  # mart_title_hrr29 = mart_fullinfo_region_df %>% filter(str_detect(도로명_대지_위치,"홍릉로29길"))
  # 
  # mart_title_hrr29 = mart_title_hrr29[mart_title_hrr29$번 == "0205",]
  # 
  # mart_title_hrr29 %>% data.frame
  # 
  # mart_title_mjd = mart_fullinfo_region_df %>% filter(str_detect(건물_명,"동방빌딩"))
  # mart_title_mjd %>% data.frame
  
  # 본번 만으로 일치해 보자 (X) <- 하면 안 됨 
  
  
  # 3단계 매칭
  mart_title_region_forJ3 = mart_fullinfo_region_df[!is.na(mart_fullinfo_region_df$'새주소_도로_코드'), ]
  mart_title_region_forJ3 = mart_title_region_forJ3[!(mart_title_region_forJ3$'Building_PK' %in% c(buildingSHP_J1$'Building_PK', buildingSHP_J2$'Building_PK')),  ]
  nrow(mart_title_region_forJ3)
  
  mart_title_region_forJ3$'동_명'[is.na( mart_title_region_forJ3$'동_명')] = ""
  mart_title_region_forJ3$'건물_명'[is.na( mart_title_region_forJ3$'건물_명')] = ""
  
  mart_title_region_forJ3$BD_MATCHING_KEY3 = paste0(mart_title_region_forJ3$'시군구_코드',mart_title_region_forJ3$'법정동_코드', "_",  mart_title_region_forJ3$'대지_구분_코드',"_",  mart_title_region_forJ3$'새주소_지상지하_코드', "_", formatC(as.numeric(mart_title_region_forJ3$'번'), width = 5,  flag = "0"),  formatC(as.numeric(mart_title_region_forJ3$'지'), width = 5,  flag = "0"),"_",   str_remove_all(mart_title_region_forJ3$'건물_명', " "), "_",   str_remove_all(mart_title_region_forJ3$'동_명', " "))
  
  
  table(table(mart_title_region_forJ3$BD_MATCHING_KEY3))
  
  
  buildingSHP_forJ3$BD_MATCHING_KEY3 = paste0(buildingSHP_forJ3$'법정동코드', "_", buildingSHP_forJ3$'산여부', "_", buildingSHP_forJ3$'지하여부',"_", formatC(as.numeric(buildingSHP_forJ3$'지번본번(번지)'), width = 5,  flag = "0"), formatC(as.numeric(buildingSHP_forJ3$'지번부번(호)'), width = 5,  flag = "0"), "_", str_remove_all(buildingSHP_forJ3$'건축물대장건물명', " "), "_", str_remove_all(buildingSHP_forJ3$'상세건물명', " "))
  # 
  head(buildingSHP_forJ3$BD_MATCHING_KEY3)
  head(mart_title_region_forJ3$BD_MATCHING_KEY3)  
  
  
  tmp_idxs = which(str_detect(mart_title_region_forJ3$건물_명, pattern = "효성해링턴플레이스"))
  # 
  unique(mart_title_region_forJ3[tmp_idxs, ]$Building_PK)
  unique(mart_title_region_forJ3[tmp_idxs, ]$BD_MATCHING_KEY3)
  (mart_title_region_forJ3[tmp_idxs, ]$BD_MATCHING_KEY3)
  
  tmp_idxs2 = which(str_detect(buildingSHP_forJ3$건축물대장건물명, pattern = "효성해링턴플레이스"))
  
  
  mart_title_region_forJ3[tmp_idxs, ]$건물_명
  
  
  buildingSHP_forJ3$BD_MATCHING_KEY3 =  str_replace_all(buildingSHP_forJ3$BD_MATCHING_KEY3, "NA", "")
  buildingSHP_forJ3$BD_MATCHING_KEY3 =  str_replace_all(buildingSHP_forJ3$BD_MATCHING_KEY3, " ", "")
  
  unique(mart_title_region_forJ3[tmp_idxs, ]$BD_MATCHING_KEY3)
  unique(buildingSHP_forJ3[tmp_idxs2, ]$BD_MATCHING_KEY3)
  unique(buildingSHP_forJ3[tmp_idxs2, ]$BD_MATCHING_KEY3)
  
  
  
  mart_title_region_forJ3$BD_MATCHING_KEY3 =  str_replace_all(mart_title_region_forJ3$BD_MATCHING_KEY3, "NA", "")
  mart_title_region_forJ3$BD_MATCHING_KEY3 =  str_replace_all(mart_title_region_forJ3$BD_MATCHING_KEY3, " ", "")
  
  
  
  buildingSHP_forJ3 = select_unique_keys(buildingSHP_forJ3, BD_MATCHING_KEY3)
  mart_title_region_forJ3 = select_unique_keys(mart_title_region_forJ3, BD_MATCHING_KEY3)
  # 
  nrow(buildingSHP_forJ3)
  nrow(mart_title_region_forJ3)
  # 
  buildingSHP_J3 = left_join(buildingSHP_forJ3, mart_title_region_forJ3, by = "BD_MATCHING_KEY3")
  # buildingGroupSHP_J3 = buildingGroupSHP_J3[!is.na(buildingGroupSHP_J3$Building_PK), ] # NA도 남겨 둘 것
  table(is.na(buildingSHP_J3$'Building_PK')) # 서울은 매칭 거의 없음 
  # 
  
  # 4단계 매칭 집합건물의 경우 중복도 그냥 매칭
  buildingSHP_forJ4 = buildingSHP_0[!( buildingSHP$BD_MGT_SN %in% c(buildingSHP_J1$BD_MGT_SN, buildingSHP_J2$BD_MGT_SN, buildingSHP_J3$BD_MGT_SN)), ]
  
  
  buildingSHP_forJ4$BD_MATCHING_KEY4 = paste0(buildingSHP_forJ4$'SIG_CD', buildingSHP_forJ4$'RN_CD',  buildingSHP_forJ4$'지하여부', formatC(as.numeric(buildingSHP_forJ4$BULD_MNNM), width = 5,  flag = "0"), formatC(as.numeric(buildingSHP_forJ4$BULD_SLNO), width = 5,  flag = "0"),"_", buildingSHP_forJ4$BULD_NM, "_", str_remove_all(buildingSHP_forJ4$'상세건물명', " "))
  
  
  buildingSHP_forJ4$BD_MATCHING_KEY4 =  str_replace_all(buildingSHP_forJ4$BD_MATCHING_KEY4, "NA", "")
  buildingSHP_forJ4$BD_MATCHING_KEY4 =  str_replace_all(buildingSHP_forJ4$BD_MATCHING_KEY4, " ", "")
  
  mart_title_region_forJ4 = mart_fullinfo_region_df[!is.na(mart_fullinfo_region_df$'새주소_도로_코드'), ]
  mart_title_region_forJ4 = mart_title_region_forJ4[!(mart_title_region_forJ4$'Building_PK' %in% c(buildingSHP_J1$'Building_PK', buildingSHP_J2$'Building_PK', buildingSHP_J3$'Building_PK')), ]
  nrow(mart_title_region_forJ4)
  
  mart_title_region_forJ4$BD_MATCHING_KEY4 = paste0(mart_title_region_forJ4$'새주소_도로_코드', mart_title_region_forJ4$'새주소_지상지하_코드', formatC(as.numeric(mart_title_region_forJ4$'새주소_본_번'), width = 5,  flag = "0"), formatC(as.numeric(mart_title_region_forJ4$'새주소_부_번'), width = 5,  flag = "0"), "_", str_remove_all(mart_title_region_forJ4$'건물_명', " "), "_", str_remove_all(mart_title_region_forJ4$'동_명', " ") )
  
  
  mart_title_region_forJ4$BD_MATCHING_KEY4 =  str_replace_all(mart_title_region_forJ4$BD_MATCHING_KEY4, "NA", "")
  mart_title_region_forJ4$BD_MATCHING_KEY4 =  str_replace_all(mart_title_region_forJ4$BD_MATCHING_KEY4, " ", "")
  
  
  
  mart_title_region_forJ4 = select_unique_keys(mart_title_region_forJ4, BD_MATCHING_KEY4 )
  nrow(mart_title_region_forJ4)
  
  
  buildingSHP_J4 = left_join(buildingSHP_forJ4, mart_title_region_forJ4, by = "BD_MATCHING_KEY4")
  # table(table(buildingSHP_J4$'Building_PK'))
  buildingSHP_J4 = buildingSHP_J4[!is.na(buildingSHP_J4$'Building_PK'), ]
  
  # buildingSHP_J4 = select_unique_keys(buildingSHP_J4, Building_PK) # 중복도 매칭
  
  
  # Join 후 PK에 중복 있음, 집합건물 이므로 그냥 매칭 
  # table(table(buildingSHP_J4$'Building_PK'))
  
  nrow(buildingSHP_J4) / nrow(buildingSHP_0) # 35% (Jeonnam)
  
  nrow(buildingSHP_0) - (nrow(buildingSHP_J1) + nrow(buildingSHP_J2) + nrow(buildingSHP_J3) + nrow(buildingSHP_J4))
  
  
  
  
  
  
  # 4-2단계 매칭 집합건물의 경우 중복도 그냥 매칭
  buildingSHP_forJ4_2 = buildingSHP_0[!( buildingSHP$BD_MGT_SN %in% c(buildingSHP_J1$BD_MGT_SN, buildingSHP_J2$BD_MGT_SN, buildingSHP_J3$BD_MGT_SN, buildingSHP_J4$BD_MGT_SN)), ]
  
  buildingSHP_forJ4_2$BD_MATCHING_KEY4_2 = paste0(buildingSHP_forJ4_2$'SIG_CD', buildingSHP_forJ4_2$'RN_CD',  buildingSHP_forJ4_2$'지하여부', formatC(as.numeric(buildingSHP_forJ4_2$BULD_MNNM), width = 5,  flag = "0"), formatC(as.numeric(buildingSHP_forJ4_2$BULD_SLNO), width = 5,  flag = "0"),"_", str_remove_all(buildingSHP_forJ4_2$BULD_NM, " ")) 
  
  
  buildingSHP_forJ4_2$BD_MATCHING_KEY4_2 =  str_replace_all(buildingSHP_forJ4_2$BD_MATCHING_KEY4_2, "NA", "")
  buildingSHP_forJ4_2$BD_MATCHING_KEY4_2 =  str_replace_all(buildingSHP_forJ4_2$BD_MATCHING_KEY4_2, " ", "")
  
  mart_title_region_forJ4_2 = mart_fullinfo_region_df[!is.na(mart_fullinfo_region_df$'새주소_도로_코드'), ]
  mart_title_region_forJ4_2 = mart_title_region_forJ4_2[!(mart_title_region_forJ4_2$'Building_PK' %in% c(buildingSHP_J1$'Building_PK', buildingSHP_J2$'Building_PK', buildingSHP_J3$'Building_PK', buildingSHP_J4$'Building_PK')), ]
  nrow(mart_title_region_forJ4_2)
  
  mart_title_region_forJ4_2$BD_MATCHING_KEY4_2 = paste0(mart_title_region_forJ4_2$'새주소_도로_코드', mart_title_region_forJ4_2$'새주소_지상지하_코드', formatC(as.numeric(mart_title_region_forJ4_2$'새주소_본_번'), width = 5,  flag = "0"), formatC(as.numeric(mart_title_region_forJ4_2$'새주소_부_번'), width = 5,  flag = "0"), "_",str_remove_all(mart_title_region_forJ4_2$'건물_명', " "))  
  
  mart_title_region_forJ4_2$BD_MATCHING_KEY4_2 =  str_replace_all(mart_title_region_forJ4_2$BD_MATCHING_KEY4_2, "NA", "")
  mart_title_region_forJ4_2$BD_MATCHING_KEY4_2 =  str_replace_all(mart_title_region_forJ4_2$BD_MATCHING_KEY4_2, " ", "")
  
  
  nrow(mart_title_region_forJ4_2)
  
  mart_title_region_forJ4_2 = select_unique_keys(mart_title_region_forJ4_2, BD_MATCHING_KEY4_2 )
  nrow(mart_title_region_forJ4_2)
  
  
  buildingSHP_J4_2 = left_join(buildingSHP_forJ4_2, mart_title_region_forJ1, by = "BD_MATCHING_KEY1")
  table(table(buildingSHP_J4_2$'Building_PK'))
  buildingSHP_J4_2 = buildingSHP_J4_2[!is.na(buildingSHP_J4_2$'Building_PK'), ]
  
  # buildingSHP_J4_2 = select_unique_keys(buildingSHP_J4_2, Building_PK) # 중복도 매칭
  
  
  # Join 후 PK에 중복 있음, 집합건물 이므로 그냥 매칭 
  table(table(buildingSHP_J4_2$'Building_PK'))
  
  nrow(buildingSHP_J4_2) / nrow(buildingSHP_0) # 35% (Jeonnam)
  
  nrow(buildingSHP_0) - (nrow(buildingSHP_J1) + nrow(buildingSHP_J2) + nrow(buildingSHP_J3) + nrow(buildingSHP_J4))
  
  
  
  
  
  
  
  
  # 5단계 매칭  
  buildingSHP_forJ5 = buildingSHP_0 [!( buildingSHP_0$BD_MGT_SN %in% c(buildingSHP_J1$BD_MGT_SN, buildingSHP_J2$BD_MGT_SN, buildingSHP_J3$BD_MGT_SN, buildingSHP_J4$BD_MGT_SN, buildingSHP_J4_2$BD_MGT_SN)), ]
  
  buildingSHP_forJ5$BD_MATCHING_KEY5 = paste0(buildingSHP_forJ5$'법정동코드', "_", buildingSHP_forJ5$'산여부', "_", buildingSHP_forJ5$'지하여부',"_", formatC(as.numeric(buildingSHP_forJ5$'지번본번(번지)'), width = 5,  flag = "0"), formatC(as.numeric(buildingSHP_forJ5$'지번부번(호)'), width = 5,  flag = "0"), "_", buildingSHP_forJ5$'상세건물명')# '건물본번', "_", buildingSHP_forJ5$'건물부번') 
  
  head(buildingSHP_forJ5$BD_MATCHING_KEY5)
  
  buildingSHP_forJ5$BD_MATCHING_KEY5 =  str_replace_all(buildingSHP_forJ5$BD_MATCHING_KEY5, "NA", "")
  buildingSHP_forJ5$BD_MATCHING_KEY5 =  str_replace_all(buildingSHP_forJ5$BD_MATCHING_KEY5, " ", "")
  
  
  mart_title_region_forJ5 = mart_fullinfo_region_df
  mart_title_region_forJ5$BD_MATCHING_KEY5 = paste0(mart_title_region_forJ5$'시군구_코드',mart_title_region_forJ5$'법정동_코드', "_",  mart_title_region_forJ5$'대지_구분_코드',"_",  mart_title_region_forJ5$'새주소_지상지하_코드', "_", formatC(as.numeric(mart_title_region_forJ5$'번'), width = 5,  flag = "0"), formatC(as.numeric(mart_title_region_forJ5$'지'), width = 5,  flag = "0"), "_", mart_title_region_forJ2$'동_명') # , "_")# mart_title_region_forJ2$'새주소_부_번') 
  
  mart_title_region_forJ5$BD_MATCHING_KEY5 =  str_replace_all(mart_title_region_forJ5$BD_MATCHING_KEY5, "NA", "")
  mart_title_region_forJ5$BD_MATCHING_KEY5 =  str_replace_all(mart_title_region_forJ5$BD_MATCHING_KEY5, " ", "")
  
  # 
  mart_title_region_forJ5_1 = select_unique_keys(mart_title_region_forJ5, BD_MATCHING_KEY5)
  
  
  buildingSHP_J5_1 = left_join(buildingSHP_forJ5, mart_title_region_forJ5_1, by = "BD_MATCHING_KEY5",  multiple = "all")
  table(table(buildingSHP_J5_1$'Building_PK'))
  
  buildingSHP_J5_1 = buildingSHP_J5_1[!is.na(buildingSHP_J5_1$'Building_PK'),]
  
  # 매칭이 없음 (Jeonnam) 
  table(table(buildingSHP_J5_1$'Building_PK'))
  
  nrow(buildingSHP_J5_1) / nrow(buildingSHP_0) # 8% (Jeonnam)
  
  # 이번에는 J5 인데 중복 허용 
  buildingSHP_forJ5_2 = buildingSHP_forJ5 %>% filter(!(BD_MGT_SN %in% buildingSHP_J5_1$BD_MGT_SN))
  
  
  buildingSHP_J5_2 = left_join(buildingSHP_forJ5_2, mart_title_region_forJ5, by = "BD_MATCHING_KEY5",  multiple = "first")
  table(table(buildingSHP_J5_2$'Building_PK'))
  
  buildingSHP_J5_2 = buildingSHP_J5_2[!is.na(buildingSHP_J5_2$'Building_PK'),]
  buildingSHP_J5_2 = select_unique_keys(buildingSHP_J5_2, BD_MGT_SN)
  
  nrow(buildingSHP_J5_2) / nrow(buildingSHP_0) # 12% (Jeonnam)
  
  
  
  
  # matched %
  unmatched_n = nrow(buildingSHP_0) - (nrow(buildingSHP_J1) + nrow(buildingSHP_J2) + nrow(buildingSHP_J3) + nrow(buildingSHP_J4) + nrow(buildingSHP_J4_2) +  nrow(buildingSHP_J5_1) +  nrow(buildingSHP_J5_2))
  print("Unmatched (%) = ")
  cat(unmatched_n /nrow(buildingSHP_0))
  
  
  
  
  
  
  
  buildingSHP_remained = buildingSHP_0[!( buildingSHP$BD_MGT_SN %in% c(buildingSHP_J1$BD_MGT_SN, buildingSHP_J2$BD_MGT_SN, buildingSHP_J3$BD_MGT_SN, buildingSHP_J4$BD_MGT_SN,buildingSHP_J4_2$BD_MGT_SN, buildingSHP_J5_1$BD_MGT_SN, buildingSHP_J5_2$BD_MGT_SN)), ]
  
  nrow(buildingSHP_0) - (nrow(buildingSHP_J1) + nrow(buildingSHP_J2) + nrow(buildingSHP_J3) + nrow(buildingSHP_J4) +nrow(buildingSHP_J4_2) + nrow(buildingSHP_J5_1) +  nrow(buildingSHP_J5_2) + nrow(buildingSHP_remained))
  
  
  # table(buildingSHP_remained$MNTN_YN == buildingSHP_remained$산여부)
  # table(buildingSHP_remained$BULD_SE_CD == buildingSHP_remained$지하여부)
  # table(buildingSHP_remained$BDTYP_CD) %>% sort
  
  # a = mart_title_region_forJ2 %>% filter(새주소_도로_코드 == "111104100014"  &  번 == "0084")
  # a %>% data.frame
  
  # 
  # 
  
  buildingSHP_J1$MATCH_SRC = "KEY1"
  buildingSHP_J2$MATCH_SRC = "BUN_JI"
  buildingSHP_J3$MATCH_SRC = "BUN_JI_BDNAME"
  buildingSHP_J4$MATCH_SRC = "KEY4"
  buildingSHP_J4_2$MATCH_SRC = "KEY4_DUP"
  buildingSHP_J5_1$MATCH_SRC = "KEY5"
  buildingSHP_J5_2$MATCH_SRC = "KEY5_DUP"
  
  # buildingSHP_final = rbindlist(list(buildingSHP_J1, buildingSHP_J2,buildingSHP_J3, buildingSHP_remained), use.names = T, fill = T)
  buildingSHP_final = bind_rows(buildingSHP_J1, buildingSHP_J2,buildingSHP_J3,buildingSHP_J4,buildingSHP_J4_2, buildingSHP_J5_1, buildingSHP_J5_2,  buildingSHP_remained) # , use.names = T, fill = T)
  
  # GroupSHP colnames 
  
  # Remove duplicated columns
  col_tokeep = !(str_detect(colnames(buildingSHP_final), c("\\.x|\\.y")))
  
  buildingSHP_final = buildingSHP_final[,  col_tokeep, with = TRUE]
  
  colnames(buildingSHP_final)
  
  # # Drop unnecessary columns
  # buildingSHP_final$"BD_MATCHING_KEY3" = NULL
  # buildingSHP_final$"BD_MATCHING_KEY2" = NULL
  # buildingSHP_final$"BD_MATCHING_KEY5" = NULL
  # buildingSHP_final$"BD_MATCHING_KEY5" = NULL
  # 
  # colnames(buildingSHP_final)
  
  
  st_crs(buildingSHP_final) = st_crs("EPSG:5179")
  
  # write_sf(buildingSHP_final, paste0(province_name_tmp, "_buildingSHP_MARTinfo_v2.gpkg"))
  
  
  
  
  # Give additional information
  
  
  # unique(mart_zoning_df$Building_PK) %>% length
  # # nrow(mart_zoning_df)
  # 
  
  
  
  
  # buildingSHP = left_join(buildingSHP, y= mart_zoning_byPK2, by = c("Building_PK" ))
  # buildingSHP = left_join(buildingSHP, y= mart_floorsummary_mainuse_count_byPK2, by = c("Building_PK" ))
  # buildingSHP = left_join(buildingSHP, y= mart_floorsummary_otheruse_count_byPK2, by = c("Building_PK" ))
  
  # 주상복합
  # buildingSHP$RESIDENTIAL = NA
  # buildingSHP$RESIDENTIAL[ buildingSHP$Building_PK %in% MIXED_USE_PK ] = "MIXED"
  # buildingSHP$RESIDENTIAL[ buildingSHP$Building_PK %in% RESIDENTIAL_PK] = "RESIDENTIAL"
  
  buildingSHP_final$TitleUse_fac = NULL
  buildingSHP_final$OTHER_ZONING_INFO = NULL
  buildingSHP_final$ZONING_CODE = NULL
  buildingSHP_final$FLOOR_NO = NULL
  
  write_sf(buildingSHP_final, paste0(province_name_tmp, "_buildingSHP_MARTinfo_v4.gpkg"), options = "ENCODING=UTF-8")
  
  
  # # 번지는 있는데 새주소는 없는 경우가 많이 있음.  
  # # 지번소재지 식별 컬럼조합 : 법정동코드(10)+산여부(1)+지번본번(4)+지번부번(4) *
  # mart_title_region_2ndstep_df$BD_MATCHING_KEY2 = paste0(mart_title_region_2ndstep_df$'시군구_코드', mart_title_region_2ndstep_df$'법정동_코드',  mart_title_region_2ndstep_df$'대장_종류_코드',  mart_title_region_2ndstep_df$'대지_구분_코드', mart_title_region_2ndstep_df$'번', mart_title_region_2ndstep_df$'지', "_", mart_title_region_2ndstep_df$'건물_명', "_",  mart_title_region_2ndstep_df$'동_명', "_",   mart_title_region_2ndstep_df$'새주소_도로_코드', "_", mart_title_region_2ndstep_df$'도로명_대지_위치', mart_title_region_2ndstep_df$'주_부속_구분_코드')
  # 
  # tb1 = table(mart_title_region_2ndstep_df$BD_MATCHING_KEY2) 
  # tb1[tb1>2]
  # table(tb1)
  # 
  # length( unique(mart_title_region_2ndstep_df$BD_MATCHING_KEY2))
  # nrow(mart_title_region_2ndstep_df)
  # 
  # # 여러 개에 매칭 되면 무작위 할당 해야 할 듯 
  # # 이제 안되는 건 공간 join 해야 함.. (GIS 통합 정보 등과.. )
  # 
  # # 건축물대장과는 어려움 이 경우는. 일단 보류
  # # mart_fullinfo_region_df_prb = mart_fullinfo_region_df[mart_fullinfo_region_df$'건물_명' == "한국국방연구원", ]
  # # mart_fullinfo_region_df_prb = mart_fullinfo_region_df_prb[!is.na(mart_fullinfo_region_df_prb$Building_PK), ]
  # # mart_fullinfo_region_df_prb %>% data.frame
  # # 
  # # 
  # # mart_basicsummary_df_prf = mart_basicsummary_df %>% filter (mart_basicsummary_df$'건물_명' == "한국국방연구원")
  # # mart_basicsummary_df_prf %>% data.frame
  # # 
  # # Join buindilg Group SHP and ROAD NAME DB
  # buildingGroupSHP[1,] %>% data.table
  # "1111013721000010004"
  # 
  # # "11110137210000100044400000" %in% road_db$BD_MGT_SN  # FALSE
  # 
  # road_db %>% filter(V9 == "111102100001", V12 == "444", V13 == "0")  
  # 
  # 
  # buildingSHP %>% filter(BD_MGT_SN == "1111013700100020000015160") %>% data.frame
  # buildingSHP %>% filter(BD_MGT_SN == "1111013700100030000015161") %>% data.frame
  # 
  # head(road_db)
  # 
  # buildingGroupSHP = left_join(buildingGroupSHP, road_db, by = "BD_MGT_SN")
  # table(buildingSHP$BD_MGT_SN %in% road_db$BD_MGT_SN)
  # nrow(buildingSHP)
  # 
  # 
  # 
  # # nrow(buildingSHP)
  # # table(is.na(buildingSHP$BD_MGT_SN))
  # 
  # # 법정동코드(10자리 중 8자리)+도로명코드(12)+지하여부(1)+건물본번(5)+건물부번(5) 
  # buildingSHP$Building_PK = paste0(substr(buildingSHP$A3, 1,5), "-", buildingSHP$RN_CD)#, "_", buildingSHP$A5)
  # 
  # buildingSHP[1,] %>% data.frame
  # 
  # # which(mart_title_df[,]$건물_명 == "디에이치퍼스티어아이파크")
  # # 
  # # mart_title_df[1,]$법정동_코드
  # # mart_title_df[1,]$시군구_코드
  # 
  # 
  # 
  # PK_SHP_FOUND_IDX = buildingSHP$Building_PK %in% pk_title_v
  # buildingSHP$PK_SOURCE = "PK"
  # buildingSHP$PK_SOURCE[!PK_SHP_FOUND_IDX] = NA
  # 
  # # A1 GIS건물통합식별번호
  # # "건물공간정보DB 식별자 (층별번호, 호별번호는 '0'으로 통일함)
  # # * 건축물생성년도(4)+위치정보(x,y)(16)+층별정보(지상 _지하)(5)+호별정보(3)"
  # 
  # buildingSHP[1,] %>% data.frame
  # # 19717286, 45426138
  # # st_centroid(buildingSHP[1,]$geometry) # centroid
  # # 층별
  # 
  # # A2 고유번호
  # # 각 필지를 서로 구별하기 위하여 필지마다 붙이는 고유한 번호 
  # 
  # 
  # A2_1_idx = buildingSHP$A2 %in% pk_title_alt_v 
  # A2_2_idx = buildingSHP$A2 %in% pk_title_alt_v2
  # A2_r_idx = buildingSHP$A2 %in% pk_title_alt_vr3443256/6                                                                                                                                                                                                                                                                                                                                                        6
  # 
  # A2_1_idx_final = (!PK_SHP_FOUND_IDX) & A2_1_idx
  # A2_2_idx_final = (!PK_SHP_FOUND_IDX) & (!A2_1_idx) & A2_2_idx
  # A2_r_idx_final = (!PK_SHP_FOUND_IDX) & (!A2_1_idx) & (!A2_2_idx) & A2_r_idx
  # 
  # table(A2_r_idx_final)
  # 
  # 
  # PK_A2_1 = pk_title_v[match(buildingSHP$A2, pk_title_alt_v )][A2_1_idx_final]
  # buildingSHP$Building_PK[A2_1_idx_final] = PK_A2_1
  # PK_A2_2 = pk_title_v[match(buildingSHP$A2, pk_title_alt_v2 )][A2_2_idx_final]
  # buildingSHP$Building_PK[A2_2_idx_final] = PK_A2_2
  # 
  # buildingSHP$PK_SOURCE[A2_1_idx_final] = "A2_1"
  # buildingSHP$PK_SOURCE[A2_2_idx_final] = "A2_2"
  # 
  # # table(buildingSHP$PK_SOURCE)
  # # aa = buildingSHP[is.na(buildingSHP$PK_SOURCE),]
  # # str(aa)
  # 
  # 
  # 
  # (table(buildingSHP$PK_SOURCE) / nrow(buildingSHP) ) %>% sum
  # 
  # 
  
}




