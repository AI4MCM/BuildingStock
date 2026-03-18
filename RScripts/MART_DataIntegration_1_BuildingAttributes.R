library(openxlsx)
library(sf)
library(data.table)
library(dplyr)
library(foreach)
library(stringr)
library(arrow)
library(ggplot2)

library(foreach)
library(parallel)
library(doSNOW)

path_info = "~/Dropbox/Sustainable AI/Data/MART/"


# getwd()

path_data = "~/DATA_SHARED/"
# setwd(path_data) # set working directory (to the folder where data files stored)

path_MART = paste0(path_data, "MART/")
path_MART_GIS = paste0(path_data, "MART_GIS/")
source("RScripts/MART_Common.R")


# 층구분코드 
# 00: (없음)
# 10: 지하
# 20: 지상
# 21: 복수층(하층)
# 22: 복수층(상층)
# 30: 옥탑
# 40: 각층



system.time({ # 0.7 sec
  # 표제부
  # 표제부 건축물의 표제부를 관리
  mart_title_df = arrow::read_parquet(paste0(path_MART, "MART_Title_djy_03_June2023.parquet"))  
  colnames(mart_title_df) = readxl::read_xls(path = paste0(path_info, "MART 표제부 데이터구조_03.xls"), skip = 1)[,1][[1]]
  
  # 층별개요
  # 층별개요 건축물의 층별개요
  mart_floorsummary_df = arrow::read_parquet(paste0(path_MART, "MART_FloorSummary_djy_04_June2023.parquet"))
  colnames(mart_floorsummary_df) = readxl::read_xls(path = paste0(path_info, "MART 층별개요 데이터구조_04.xls"), skip = 1)[,1][[1]]
  
  
  # 지역지구구역
  mart_zoning_df = arrow::read_parquet(paste0(path_MART, "MART_Zoning_djy_10_June2023.parquet"))
  colnames(mart_zoning_df) = readxl::read_xls(path = paste0(path_info, "MART 지역지구계획 데이터구조_10.xls"), skip = 1)[,1][[1]]
  
  
  
  # # 기본 개요
  # # 기본개요 건축물대장 대장 종류별 관리
  # mart_basicsummary_df = arrow::read_parquet(paste0(path_MART, "MART_BasicSummary_djy_01_June2023.parquet"))
  # colnames(mart_basicsummary_df) = readxl::read_xls(path = paste0(path_info, "MART 기본개요 데이터구조_01.xls"), skip = 1)[,1][[1]]
  
  
  # table( (mart_zoning_df$관리_건축물대장_PK) %in% mart_basicsummary_df$관리_건축물대장_PK)
  # table( (mart_zoning_df$관리_건축물대장_PK) %in% mart_basicsummary_df$관리_상위_건축물대장_PK)
  # table( (mart_zoning_df$관리_건축물대장_PK) %in% mart_title_df$관리_건축물대장_PK)
  
  # 
  # # 총괄표제부
  # # 총괄표제부 총괄표제부 관리
  # mart_reptitle_df = arrow::read_parquet(paste0(path_MART, "MART_RepresentativeTitle_djy_02_June2023.parquet"))  
  # colnames(mart_reptitle_df) = readxl::read_xls(path = paste0(path_info, "MART 총괄표제부 데이터구조_02.xls"), skip = 1)[,1][[1]]
  # 
  # 
  # 
  # # 부속지번
  # # 부속지번 건축물의 관련지번(대표지번 외의 지번)
  # mart_additional_df = arrow::read_parquet(paste0(path_MART, "MART_AdditionalParcel_djy_05_June2023.parquet"))
  # colnames(mart_additional_df) = readxl::read_xls(path = paste0(path_info, "MART 부속지번 데이터구조_05.xls"), skip = 1)[,1][[1]]
  #  
  
  
  # 전유부 건축물의 호별개요
  # 전유공용면적 호별개요의 전유/공용부분
  # 오수정화시설 건축물의 오수정화시설
  # 지역지구구역 건축물의 총괄/동 단위 지역지구구역
  # 주택가격 건축물대장 공동주택가격 정보
  # 가스/전기 에너지 연간 사용량 Kwh
  
  
  
  
  # 전유부의 역할과 정보
  # 
  # 전유부는 집합건축물 내의 각 개별 공간, 즉 호실이나 세대에 대한 상세 정보를 기록한 부분으로, 각 공간의 소유권과 이용 형태를 명확히 합니다.
  # 
  # 역할:
  #   
  #   소유권 명시: 각 호실이나 세대의 소유자를 명시함으로써, 건물 내 개별 공간의 소유권을 분명히 합니다.
  # 공간 구분: 건물 내에서 개별적으로 사용되는 공간의 범위와 구분을 명확히 하여, 소유자 간의 권리와 의무를 명확히 구분합니다.
  # 이용 및 관리 정보 제공: 각 공간의 용도, 면적 및 이용 조건을 기록함으로써, 건물 내에서의 효율적인 공간 이용과 관리에 필요한 정보를 제공합니다.
  
  
  
  
  
  # colnames(mart_basicsummary_df)
  # colnames(mart_reptitle_df)
  # colnames(mart_title_df)
  # colnames(mart_floorsummary_df)
  # colnames(mart_zoning_df)
  # 
  # nrow(mart_basicsummary_df)
  
  # Building PK 
  # [건축물대장 기본개요 - 관리건축물대장pk]가 전유부의 pk 값이고 [건축물대장 기본개요 - 관리_상위_건축물대장_PK]가 표제부의 pk값 
  # 출처: https://www.vw-lab.com/32 [VWL:티스토리]
  
})




# PK 추출 
# PK_all_parent_v = mart_basicsummary_df$'관리_상위_건축물대장_PK' %>% unique  
# PK_all_v = mart_basicsummary_df$'관리_건축물대장_PK' %>% unique  
PK_title_v = unique(mart_title_df$'관리_건축물대장_PK')
# table(str_detect(PK_title_v, pattern = "NA"))
# PK_reptitle_v = unique(mart_reptitle_df$'관리_건축물대장_PK')


# # 전혀 들어있지 않음  
# # table(PK_reptitle_v %in% PK_title_v)
# 
# # 표제부 PK가 기본개요의 상위 PK 인가? 
# table(PK_title_v %in% PK_all_parent_v)
# # FALSE    TRUE 
# # 7427053  537688 
# # 근데 그냥 PK로도 들어감 
# table(PK_title_v %in% PK_all_v)
# TRUE 
# 7964741 

# all included (전유부 PK임)
# table(PK_reptitle_v %in% PK_all_v) 




### 층별개요의 PK
PK_floor_v = mart_floorsummary_df$`관리_건축물대장_PK` %>% unique
# PK_floor_v = setdiff(PK_floor_v, "48250-102074784") # 표제부에 없는 한림풀에버7단지
# "48250-102074784" %in% PK_title_v
# mart_title_df %>% filter(건물_명 == "한림풀에버7단지") # 없음

PK_floor_v = PK_floor_v[PK_floor_v %in% PK_title_v] # 표제부에 있는 애들만

# pktb1 = table(mart_floorsummary_df$'관리_건축물대장_PK')
# 
# # 여러 층 있는 건물들
# multifloor_pk = names(pktb1 > 1)
# 
# mart_title_multifloor_df = mart_title_df[mart_title_df$'관리_건축물대장_PK' %in% multifloor_pk, ]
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

# floor_total_df = data.table(cbind(PK = mart_title_multifloor_df$'관리_건축물대장_PK', NUM_OF_FLOORS_RECORDED = as.numeric(floor_total_v)))
# 
# 
# ## 표제부의 층수와 비교 

# 이건 의미가 없음. 같은 층에도 층별개요 여러 레코드 있음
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


### 층별개요의 건물 용도와 기타 용도 
# mainuse_unique_v = mart_floorsummary_df$'주_용도_코드_명' %>% unique 
# otheruse_unique_v = mart_floorsummary_df$'기타_용도' %>% unique 
# length(mainuse_unique_v) # 480
# length(otheruse_unique_v) #  543345 


mainuse_v = str_squish(str_replace_all(mart_floorsummary_df$'주_용도_코드_명', " ", ""))
mainuse_unique_v = unique(mainuse_v)
# table(mainuse_v) %>% sort %>% tail(50)
# 병원                고시원              복리시설              유해공장      기타일반숙박시설                중학교 
# 23695                 26356                 26568                 27095                 29115                 29553 
# 주유소        기타종교집회장        국방ㆍ군사시설                대학교                  사찰      기타교육연구시설 
# 29845                 30543                 33556                 34953                 35203                 36376 
# 고등학교          기타공공시설                대피소          마을공동시설                수리점              마을회관 
# 38871                 41543                 42419                 43354                 48566                 53511 
# 주차장          노인복지시설      기타일반업무시설              초등학교          물품제조공장              다중주택 
# 58511                 63483                 63664                 67858                 72590                 78708 
# 일반창고                  교회                  여관            기타사무소                  의원          기타창고시설 
# 83302                 86093                 88645                 92617                108156                130795 
# 학원            휴게음식점              연립주택    기타동식물관련시설              제조업소              오피스텔 
# 135080                141691                154506                163509                188074                191702 
# 기타제2종근린생활시설              부대시설              기타공장 기타제1종근린생활시설              일반공장                  축사 
# 219634                227170                264518                333009                438849                505312 
# 일반음식점                  창고                사무소                소매점            다세대주택            다가구주택 
# 554151                668322                680394                899830               1254778               1929490 
# 아파트              단독주택 
# 2728267               6145856 


otheruse_v = str_replace_all(mart_floorsummary_df$'기타_용도', " ", "")
# otheruse_v = str_replace_all(otheruse_v, "/", "")
# otheruse_v = str_replace_all(otheruse_v, "\\[", "")
# otheruse_v = str_replace_all(otheruse_v, "\\]", "")
# otheruse_v = str_replace_all(otheruse_v, "\\_", "")
# otheruse_v = str_replace_all(otheruse_v, "\\-", "")
# otheruse_v = str_replace_all(otheruse_v, "\\.", "")
otheruse_v = str_squish(str_remove_all(otheruse_v, "[ /\\[\\] _\\-\\.\\#\\:]"))

otheruse_unique_v = unique(otheruse_v)
# sample(otheruse_unique_v)
# table(otheruse_v) %>% sort %>% tail(50)
# 
#  otheruse_v
# 부속                          여관             제1종근린생활시설          공동주택(다세대주택) 
# 42333                         44840                         45837                         48822 
# 물치             다세대주택(1세대)                      보일러실            업무시설(오피스텔) 
# 48971                         51313                         52155                         56422 
# 제조업소                      공동주택          근린생활시설(소매점)             다가구주택(3가구) 
# 58772                         59947                         60532                         61058 
# 다가구주택(4가구)   제2종근린생활시설(제조업소)                      연립주택            단독주택(단독주택) 
# 65932                         69202                         72406                         73307 
# 주택(2가구)                        대피소                        퇴비사                        부속사 
# 76790                         78275                         82277                         88035 
# 제2종근린생활시설                   주택(1가구)            계단실(연면적제외)          단독주택(다가구주택) 
# 91115                         98445                         98664                        100008 
# 농가주택             다가구주택(2가구)             다가구주택(1가구)                        화장실 
# 117266                        125072                        148778                        151208 
# 변소                          점포 제2종근린생활시설(일반음식점)     제1종근린생활시설(소매점) 
# 158766                        164368                        169086                        185475 
# 주차장                        사무실             다세대주택(2세대)     제2종근린생활시설(사무소) 
# 187674                        191144                        193532                        197011 
# 계단실                    다가구주택                  근린생활시설                    일반음식점 
# 201559                        207952                        217305                        224788 
# 사무소                          공장                          축사                        소매점 
# 235459                        239916                        252215                        286610 
# 다세대주택              공동주택(아파트)                          창고                      단독주택 
# 357174                        596282                        822680                       1578597 
# 아파트                          주택 
# 1731266                       3521740 


# length(mainuse_unique_v) # 478
length(otheruse_unique_v) #  484240

# PK_title_idx = match(PK_title_v, mart_title_df$'관리_건축물대장_PK')
PK_floor_idx = match(PK_title_v, mart_floorsummary_df$'관리_건축물대장_PK', )

mart_floorsummary_df$'주_용도_코드_명_cleaned' = mainuse_v
mart_floorsummary_df$'기타_용도_cleaned' = otheruse_v







### 연면적 정보
# table(is.na(mart_floorsummary_df$`면적(㎡)`) # NA 인 경우는 없음
# sample(mart_floorsummary_df$`면적(㎡)`)
mart_floorsummary_df$AREA_M2 = as.numeric(mart_floorsummary_df$`면적(㎡)`)
# table(mart_floorsummary_df$AREA_M2 <= 0)

# table(is.na(mart_floorsummary_df$AREA_M2)) # NA 인 경우는 없음
mart_floorsummary_df$AREA_M2[mart_floorsummary_df$AREA_M2 <= 0] = NA
# table(mart_floorsummary_df$AREA_M2 ==1 ) # 1평이나 그런 것 오기일 가능성이 높은 
# boxplot(mart_floorsummary_df$AREA_M2)
# summary(mart_floorsummary_df$AREA_M2)

# mart_floorsummary_df %>% filter(mart_floorsummary_df$AREA_M2 ==1 )

 
# 주거 관련 키워드  
residential_keywords = c("주택", "오피스텔", '아파트', '숙소', '기숙', '공부방', '주거용', '사택', '안채', '주 택', '다가구', paste0(0:10, '가구'),  paste0(1:10, ' 가구'),paste0('가구-', 1:2), paste0('가구', 1:2),paste0(c("a", "b"), '가구'), '주인가구', '농가구조', '동일가구', '복층가구', '단독가구', '공동생활가정', '공동가정시설', '공동생활시설가정', '가정어린이집', "노인생활 공동가정", '가정보육시설', '노인요양공동시설가정', '가정형노인공동시설', '공동가정생활', '가정복지시설', '가정탁아시설', '창고\\(가정용\\)', '가정용창고') 

RECALC= TRUE

if (RECALC) { 
  
  
  mart_floorsummary_df$MAIN_YN = ifelse(mart_floorsummary_df$주_부속_구분_코드 == "0", "Y", "N")
  # mart_floorsummary_df$OVERGROUND_YN_1 = ifelse(mart_floorsummary_df$새주소_지상지하_코드 == "0", "Y", "N")
  # table( mart_floorsummary_df$OVERGROUND_YN_1 )
  # table(is.na(mart_floorsummary_df$OVERGROUND_YN_2 ))
  
  # table( mart_floorsummary_df$OVERGROUND_YN_1, mart_floorsummary_df$OVERGROUND_YN_2 )
  mart_floorsummary_df$OVERGROUND_YN = ifelse(mart_floorsummary_df$층_구분_코드 == "10", "N", "Y")
  

  
  # PK 별로 주용도와 기타용도 주부속과 지상지하 정리

  mart_floorsummary_use_byPK <- mart_floorsummary_df[ , c("관리_건축물대장_PK", "주_용도_코드_명_cleaned", "기타_용도_cleaned","MAIN_YN", "OVERGROUND_YN", "AREA_M2")] %>%
    # mutate(original_row_number = row_number()) %>%
    group_by(관리_건축물대장_PK) %>%
    summarize(MAIN_USE = list(주_용도_코드_명_cleaned), OTHER_USE = list(기타_용도_cleaned), MAIN_YN = list(MAIN_YN), OVERGROUND_YN = list(OVERGROUND_YN), AREA_M2 = list(AREA_M2))
  
 
  
  
  # nrow(mart_floorsummary_use_byPK)
  # 7944767
  
  # 층별개요 용도 정리한 자료와 표제부 매칭하여 표제부 용도와 병합
  mart_floorsummary_use_byPK = left_join(mart_title_df[, c('관리_건축물대장_PK', '주_용도_코드_명')], mart_floorsummary_use_byPK, by ="관리_건축물대장_PK")
  head(mart_floorsummary_use_byPK)
  
 
  otheruse_unique_v = otheruse_unique_v[!is.na(otheruse_unique_v)]
  otheruse_unique_v = otheruse_unique_v[otheruse_unique_v!=""]
  
  
  # titleuse_v[str_detect(titleuse_v, paste0(residential_keywords, collapse="|"))]
  # titleuse_v[!str_detect(titleuse_v, paste0(residential_keywords, collapse="|"))]
  
  # resiedntial이 나타나지 않은 모든 키워드 
  otheruse_nonresidential_keywords = otheruse_unique_v[!str_detect(otheruse_unique_v, paste0(residential_keywords, collapse="|"))]
  otheruse_nonresidential_keywords = otheruse_nonresidential_keywords[!is.na(otheruse_nonresidential_keywords)]
  # sample(otheruse_nonresidential_keywords, 30)
  
  
  otheruse_residential_keywords =  setdiff(otheruse_unique_v, otheruse_nonresidential_keywords)
  # otheruse_residential_keywords[str_detect(otheruse_residential_keywords, "가구")]
  # otheruse_residential_keywords[str_detect(otheruse_residential_keywords, "가정")]
  # otheruse_residential_keywords[str_detect(otheruse_residential_keywords, "창고")]
  
  # 주거 키워드가 있지만 혼란스러운 경우 
  confusingKw = otheruse_residential_keywords[str_detect(otheruse_residential_keywords, c("물탱크|계단실|관리실|보일러실|ELEV|엘레베|Elev|기계실|우사주택창고|농기구창고|업무시설|공장|관리|판매시설|공장|주유소|재활용"))]
  
  otheruse_residential_keywords = setdiff(otheruse_residential_keywords, confusingKw)
  otheruse_nonresidential_keywords = c(otheruse_nonresidential_keywords, confusingKw)
  
  # otheruse_nonresidential_keywords[str_detect(otheruse_nonresidential_keywords, "가구")]
  # 
  # otheruse_nonresidential_keywords[str_detect(otheruse_nonresidential_keywords, "가구")]
  # otheruse_nonresidential_keywords[str_detect(otheruse_nonresidential_keywords, "가정")]
  
  mainuse_unique_v = mainuse_unique_v[!is.na(mainuse_unique_v)]
  
  mainuse_nonresidential_keywords = mainuse_unique_v[!str_detect(mainuse_unique_v, paste0(residential_keywords, collapse="|"))]
  mainuse_residential_keywords = setdiff(mainuse_unique_v, mainuse_nonresidential_keywords)
  
  confusingKw = mainuse_residential_keywords[str_detect(mainuse_residential_keywords, c("물탱크|계단실|관리실|보일러실|ELEV|엘레베|Elev|기계실|우사주택창고|농기구창고|업무시설|공장|관리|판매시설|공장|주유소|재활용"))]
  
  mainuse_residential_keywords = setdiff(mainuse_residential_keywords, confusingKw)
  mainuse_nonresidential_keywords = c(mainuse_nonresidential_keywords, confusingKw)
  
  
  # count residential floors 
  # main use
  # mart_floorsummary_mainuse_count_byPK = sapply(mart_floorsummary_use_byPK[, ]$MAIN_USE, FUN = function(x) c(length(x), sum(x %in%mainuse_residential_keywords))) %>% t #  
  
  
  # 면적 기준으로 해야 함
  
  # Split data into chunks
  chunk_size <- 1E4  # Adjust based on your data size
  
  

  # Ignoring Over/Under 
  #  chunks <- split(mart_floorsummary_use_byPK[, c("MAIN_USE", "OTHER_USE", "AREA_M2")], ceiling(seq_along(mart_floorsummary_use_byPK$OTHER_USE) / chunk_size))
  # 
  # # Process data in parallel using foreach on chunks
  # mart_floorsummary_use_area_frac_byPK <- foreach(x1 = chunks[  ], .combine = cbind, .packages = c("stringi","dplyr")) %dopar% {
  #   cat(">")
  #   # print(dim(x1))
  #   # foreach(x2 = x1, .combine = rbind, .packages = "dplyr") %do% {
  #   apply(x1, MARGIN = 1, FUN = function(x2) {
  #     # print( dim(x2))
  #     mu_idx = which(x2$MAIN_USE %in% mainuse_residential_keywords) 
  #     out1 =  x2$AREA_M2[mu_idx] %>% sum(na.rm=T)
  #     ou_idx = which(x2$OTHER_USE %in% otheruse_residential_keywords) 
  #     out2 =  x2$AREA_M2[ou_idx] %>% sum(na.rm=T)
  #     
  #     # out2 =   x2$AREA_M2[which(stri_detect_fixed(x2$OTHER_USE, otheruse_residential_keywords))] %>% sum(na.rm=T)
  #     c(out1, length(mu_idx), out2, length(ou_idx))
  #   }) 
  # } %>% t
  # 
  # dim(mart_floorsummary_use_area_frac_byPK)
  # 
  # mart_floorsummary_use_area_frac_byPK = data.table(mart_floorsummary_use_area_frac_byPK)
  # colnames(mart_floorsummary_use_area_frac_byPK) = c("MainUse_Residential_m2", "MainUse_Residential_cnt", "OtherUse_Residential_m2", "OtherUse_Residential_cnt")
  # 
  # 
  

  # 주부속, 지상지하
  chunks <- split(mart_floorsummary_use_byPK[, c("MAIN_YN", "OVERGROUND_YN", "MAIN_USE", "OTHER_USE", "AREA_M2")], ceiling(seq_along(mart_floorsummary_use_byPK$MAIN_YN) / chunk_size))
  
  cl = makeCluster(detectCores())
  registerDoSNOW(cl)
  
  
  
  # Process data in parallel using foreach on chunks
  # mart_floorsummary_use_area_frac_byPK <- foreach(x1 = chunks[  ], .combine = cbind, .packages = c("stringi","dplyr")) %do% {
  #   cat(">")
  #   # print(dim(x1))
  #   apply(x1, MARGIN = 1, FUN = function(x2) {
  #     # print( dim(x2))
  #     mu_over_idx = which( (x2$MAIN_USE %in% mainuse_residential_keywords) & (x2$OVERGROUND_YN == "Y"))
  #     out_over_mu =  x2$AREA_M2[mu_over_idx] %>% sum(na.rm=T)
  # 
  # 
  #     ou_over_idx = which((x2$OTHER_USE %in% otheruse_residential_keywords) & (x2$OVERGROUND_YN == "Y"))
  #     out_over_ou =  x2$AREA_M2[ou_over_idx] %>% sum(na.rm=T)
  # 
  #     mu_idx = which(x2$MAIN_USE %in% mainuse_residential_keywords)
  #     out_mu =  x2$AREA_M2[mu_idx] %>% sum(na.rm=T)
  #     ou_idx = which(x2$OTHER_USE %in% otheruse_residential_keywords)
  #     out_ou =  x2$AREA_M2[ou_idx] %>% sum(na.rm=T)
  # 
  # 
  #     # out2 =   x2$AREA_M2[which(stri_detect_fixed(x2$OTHER_USE, otheruse_residential_keywords))] %>% sum(na.rm=T)
  #     c(out_mu, length(mu_idx), out_ou, length(ou_idx), out_over_mu, length(mu_over_idx), out_over_ou, length(ou_over_idx))
  #   })
  # 
  # 
  #   } %>% t

  # optimized
  mart_floorsummary_use_area_frac_byPK <- foreach(
    x1 = chunks, 
    .combine = cbind, 
    .packages = c("stringi", "dplyr")
  ) %dopar% {
    cat(">")
    
    apply(x1, MARGIN = 1, FUN = function(x2) {

      
      mu_cond       <- x2$MAIN_USE %in% mainuse_residential_keywords
      ou_cond       <- x2$OTHER_USE %in% otheruse_residential_keywords
      og_cond       <- x2$OVERGROUND_YN == "Y"
      og_len = sum(og_cond, na.rm=T)
      og_cond[is.na(og_cond)] = TRUE # if not, overground
 
      
      mu_idx        <- mu_cond
      ou_idx        <- ou_cond
      mu_over_idx   <- mu_cond & og_cond
      ou_over_idx   <- ou_cond & og_cond
      
      out_mu        <- sum(x2$AREA_M2[mu_idx], na.rm = TRUE)
      out_ou        <- sum(x2$AREA_M2[ou_idx], na.rm = TRUE)
      out_over_mu   <- sum(x2$AREA_M2[mu_over_idx], na.rm = TRUE)
      out_over_ou   <- sum(x2$AREA_M2[ou_over_idx], na.rm = TRUE)
      
      out_over   <- sum(x2$AREA_M2[og_cond], na.rm = TRUE)
      
      c(out_mu, sum(mu_idx, na.rm=T), out_ou, sum(ou_idx, na.rm=T), out_over_mu, sum(mu_over_idx, na.rm=T), out_over_ou, sum(ou_over_idx, na.rm=T), og_len, length(x2[[1]]), out_over)
    })
      } %>% t
  
  
  dim(mart_floorsummary_use_area_frac_byPK)
  
  mart_floorsummary_use_area_frac_byPK_dt = data.table(mart_floorsummary_use_area_frac_byPK)
  colnames(mart_floorsummary_use_area_frac_byPK_dt) = c("MainUse_Residential_m2", "MainUse_Residential_cnt", "OtherUse_Residential_m2", "OtherUse_Residential_cnt", "MainUse_Residential_Overground_m2", "MainUse_Residential_Overground_cnt", "OtherUse_Residential_Overground_m2", "OtherUse_Residential_Overground_cnt", "Overground_cnt", "Total_cnt", "Overground_MART_m2")
  
  
  
  saveRDS(mart_floorsummary_use_area_frac_byPK_dt, "../Output/mart_floorsummary_use_area_frac_byPK_dt.Rds")
  
  
  mart_floorsummary_use_area_frac_byPK_org = mart_floorsummary_use_area_frac_byPK
  mart_floorsummary_use_area_frac_byPK = mart_floorsummary_use_area_frac_byPK_dt
   
  # Stop the cluster
  stopCluster(cl)
  
   
  
  mart_floorsummary_use_area_frac_byPK$MainUse_Residential_m2[mart_floorsummary_use_area_frac_byPK$MainUse_Residential_m2==0] = NA
  mart_floorsummary_use_area_frac_byPK$MainUse_Residential_cnt[mart_floorsummary_use_area_frac_byPK$MainUse_Residential_cnt==0] = NA
  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_m2[mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_m2==0] = NA
  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_cnt[mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_cnt==0] = NA
  
  
  # 더 큰 사이즈로 
  mart_floorsummary_use_area_frac_byPK$Total_m2 = pmax_robust(mart_floorsummary_use_area_frac_byPK$MainUse_Residential_m2,  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_m2)
  
  mart_floorsummary_use_area_frac_byPK$Total_m2[ mart_floorsummary_use_area_frac_byPK$Total_m2==0] = NA
  table(is.na(mart_floorsummary_use_area_frac_byPK$Total_m2))
  mart_floorsummary_use_area_frac_byPK$Total_m2[is.na(mart_floorsummary_use_area_frac_byPK$Total_m2)] = as.numeric(mart_title_df$`연면적(㎡)`)[is.na(mart_floorsummary_use_area_frac_byPK$Total_m2)]
  
 
  
  table(is.na(mart_floorsummary_use_area_frac_byPK$Total_m2))
  table( (mart_floorsummary_use_area_frac_byPK$Total_m2) == 0 )
  
  
  mart_floorsummary_use_area_frac_byPK$Total_cnt = mart_floorsummary_use_area_frac_byPK$MainUse_Residential_cnt + mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_cnt
  
  
  
  
  mart_floorsummary_use_area_frac_byPK$MainUse_Residential_AreaPerc = mart_floorsummary_use_area_frac_byPK$MainUse_Residential_m2 / mart_floorsummary_use_area_frac_byPK$Total_m2
  
  
  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_AreaPerc = mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_m2 / mart_floorsummary_use_area_frac_byPK$Total_m2
  
   
  
  # boxplot(mart_floorsummary_use_area_frac_byPK$MainUse_Residential_AreaPerc) # why 0.5? -> resolved
   # pfive_idx = (mart_floorsummary_use_area_frac_byPK$MainUse_Residential_AreaPerc == 0.5)
   # mart_floorsummary_use_area_frac_byPK[which(pfive_idx)[1:5], ]
  
    
  mart_floorsummary_use_area_frac_byPK$MainUse_Residential_AreaPerc[!is.finite(mart_floorsummary_use_area_frac_byPK$MainUse_Residential_AreaPerc==0)] = NA
  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_AreaPerc[!is.finite(mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_AreaPerc==0)] = NA
  
  
  
  mart_floorsummary_use_area_frac_byPK$MainUse_Residential_CntPerc = mart_floorsummary_use_area_frac_byPK$MainUse_Residential_cnt / mart_floorsummary_use_area_frac_byPK$Total_cnt
  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_CntPerc = mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_cnt / mart_floorsummary_use_area_frac_byPK$Total_cnt
  
  mart_floorsummary_use_area_frac_byPK$MainUse_Residential_CntPerc[!is.finite(mart_floorsummary_use_area_frac_byPK$MainUse_Residential_CntPerc==0)] = NA
  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_CntPerc[!is.finite(mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_CntPerc==0)] = NA
  
  
  ### overground only 
  
   
  table(is.na(mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_Overground_m2))
  table(is.na(mart_floorsummary_use_area_frac_byPK$MainUse_Residential_Overground_m2))
  table( (mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_Overground_m2) == 0)
  table( (mart_floorsummary_use_area_frac_byPK$MainUse_Residential_Overground_m2) == 0 )
  
  mart_floorsummary_use_area_frac_byPK$Over_Total_m2 = pmax_robust(mart_floorsummary_use_area_frac_byPK$MainUse_Residential_Overground_m2,  mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_Overground_m2)
  # if not, total m2 
  mart_floorsummary_use_area_frac_byPK$Over_Total_m2[is.na(mart_floorsummary_use_area_frac_byPK$Over_Total_m2)] = mart_floorsummary_use_area_frac_byPK$Total_m2[is.na(mart_floorsummary_use_area_frac_byPK$Over_Total_m2)]
  
  mart_floorsummary_use_area_frac_byPK$Over_Total_m2[ (mart_floorsummary_use_area_frac_byPK$Over_Total_m2) == 0  ] = mart_floorsummary_use_area_frac_byPK$Total_m2[ (mart_floorsummary_use_area_frac_byPK$Over_Total_m2) ==0 ]
  
  table( (mart_floorsummary_use_area_frac_byPK$Over_Total_m2) == 0 )
  table( is.na(mart_floorsummary_use_area_frac_byPK$Over_Total_m2)  )
  table( (mart_floorsummary_use_area_frac_byPK$Over_Total_m2 == 0)  )
  table( (mart_floorsummary_use_area_frac_byPK$Total_m2 == 0)  )
  table( is.na(mart_floorsummary_use_area_frac_byPK$Total_m2 )  )
  
  
  
  mart_floorsummary_use_area_frac_byPK$Over_Total_cnt = mart_floorsummary_use_area_frac_byPK$MainUse_Residential_Overground_cnt + mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_Overground_cnt
  
  mart_floorsummary_use_area_frac_byPK$Over_MainUse_Residential_AreaPerc = mart_floorsummary_use_area_frac_byPK$MainUse_Residential_Overground_m2 / mart_floorsummary_use_area_frac_byPK$Over_Total_m2
  
  mart_floorsummary_use_area_frac_byPK$Over_OtherUse_Residential_AreaPerc = mart_floorsummary_use_area_frac_byPK$OtherUse_Residential_Overground_m2 / mart_floorsummary_use_area_frac_byPK$Over_Total_m2
  
  table( (mart_floorsummary_use_area_frac_byPK$Over_OtherUse_Residential_AreaPerc) == 0 )
  
  
  table( (mart_floorsummary_use_area_frac_byPK$Over_MainUse_Residential_AreaPerc) == 0 )
  table( is.finite(mart_floorsummary_use_area_frac_byPK$Over_OtherUse_Residential_AreaPerc)  )
  table( is.finite(mart_floorsummary_use_area_frac_byPK$Over_MainUse_Residential_AreaPerc)  )
  
  
  # plot(mart_floorsummary_use_area_frac_byPK$Total_m2,  mart_floorsummary_use_area_frac_byPK$Over_Total_m2)
  
  
  
  
  
  
  mart_floorsummary_use_area_frac_byPK$Over_MainUse_Residential_AreaPerc[!is.finite(mart_floorsummary_use_area_frac_byPK$Over_MainUse_Residential_AreaPerc)] = NA
  mart_floorsummary_use_area_frac_byPK$Over_OtherUse_Residential_AreaPerc[!is.finite(mart_floorsummary_use_area_frac_byPK$Over_OtherUse_Residential_AreaPerc)] = NA
  
  mart_floorsummary_use_area_frac_byPK$Over_Total_m2[ mart_floorsummary_use_area_frac_byPK$Over_Total_m2==0] = NA
  
  
  colnames(mart_floorsummary_use_area_frac_byPK)
  nrow(mart_floorsummary_use_area_frac_byPK)
  
  
  
  mart_floorsummary_use_frac_byPK = cbind(mart_floorsummary_use_byPK[, 1:2], mart_floorsummary_use_area_frac_byPK)
  
  colnames(mart_floorsummary_use_frac_byPK)[1:2] = c("Building_PK", "TitleUse")
  
  # saveRDS(mart_floorsummary_use_frac_byPK, file = "mart_floorsummary_use_frac_byPK_Nov2024.Rds")
  write_parquet(mart_floorsummary_use_frac_byPK, sink = paste0(path_MART_GIS, "mart_floorsummary_use_frac_byPK_Nov2025.parquet"))
  
   
 
  # Summarize zoning data
  
  mart_zoning_byPK <- mart_zoning_df %>%
    group_by(관리_건축물대장_PK) %>%
    summarise(
      ZONING_CODE = list(지역지구구역_코드_명),
      OTHER_ZONING_INFO = list(기타_지역지구구역),
      .groups = 'drop'  # Avoid carrying forward grouping structure
    )
  
  # length(unique(mart_zoning_df$관리_건축물대장_PK)) 
  #4785855
  
  # nrow(mart_zoning_byPK)
  
   
  # table(is.na(mart_zoning_byPK$관리_건축물대장_PK))
  # nrow(mart_zoning_df)
  # table( (mart_zoning_byPK$관리_건축물대장_PK) %in% PK_title_v)
  # table( (mart_zoning_byPK$관리_건축물대장_PK) %in% PK_floor_v)
  #  
  # table( (mart_zoning_df$관리_건축물대장_PK) %in% mart_title_df$관리_건축물대장_PK)
  # table( (mart_zoning_byPK$관리_건축물대장_PK) %in% mart_title_df$관리_건축물대장_PK)
  
  
  # Generate sorted zoning and other zoning info strings
  mart_zoning_byPK2 <- mart_zoning_byPK %>%
    mutate(
      ZONING_CODE_CONCAT = sapply(ZONING_CODE, function(x) paste(sort(unique(str_squish(x))), collapse = " ")),
      OTHER_ZONING_INFO_CONCAT = sapply(OTHER_ZONING_INFO, function(x) paste(sort(unique(str_squish(x))), collapse = " "))
    )
  
  mart_zoning_byPK3 <- left_join(mart_title_df[, '관리_건축물대장_PK'], mart_zoning_byPK2, by = '관리_건축물대장_PK')
  str(mart_zoning_byPK3)
  
   
  # Display the head of the final result
  head(mart_zoning_byPK3)
  write_parquet(mart_zoning_byPK3, sink =  paste0(path_MART_GIS,  "mart_zoning_byPK_Nov2025.parquet"))
  
   
} else {
  # mart_floorsummary_otheruse_count_byPK = readRDS(file = "mart_floorsummary_otheruse_count_byPK_Okt2024.Rds")
  # mart_floorsummary_mainuse_count_byPK = readRDS(file = "mart_floorsummary_mainuse_count_byPK_Okt2024.Rds")
  mart_floorsummary_use_frac_byPK = read_parquet(file = paste0(path_MART_GIS, "mart_floorsummary_use_frac_byPK_Nov2025.parquet"))
  mart_zoning_byPK3 = read_parquet(file = paste0(path_MART_GIS,  "mart_zoning_byPK_Nov2025.parquet"))
  
}





mart_floorsummary_use_frac_byPK$TitleUse_fac = stringi::stri_trans_general(id = "Hangul-Latin", str =  mart_floorsummary_use_frac_byPK$TitleUse)
# str(mart_floorsummary_use_frac_byPK)

cor(mart_floorsummary_use_frac_byPK$OtherUse_Residential_m2, mart_floorsummary_use_frac_byPK$OtherUse_Residential_cnt, use = "complete.obs")

ggplot(data = mart_floorsummary_use_frac_byPK, aes(x = MainUse_Residential_CntPerc, y = MainUse_Residential_AreaPerc, fill = TitleUse_fac)) +
  geom_hex(bins = 300) +
  labs(title = "Residential Uses (Main Use)",
       x = "Count of Residential Uses (% floors)",
       y = "Residential Uses (% area)") +
  scale_fill_discrete() + # Use discrete colors for categories
  theme_minimal()



ggplot(data = mart_floorsummary_use_frac_byPK, aes(x = OtherUse_Residential_CntPerc, y = OtherUse_Residential_AreaPerc, fill = TitleUse_fac)) +
  geom_hex(bins = 300) +
  labs(title = "Residential Uses (Other Use)",
       x = "Count of Residential Uses (% floors)",
       y = "Residential Uses (% area)") +
  scale_fill_discrete() + # Use discrete colors for categories
  theme_minimal()

ggplot(data = mart_floorsummary_use_frac_byPK, aes(x = OtherUse_Residential_CntPerc, y = OtherUse_Residential_AreaPerc, fill = TitleUse_fac)) +
  geom_hex(bins = 300) +
  labs(title = "Residential Uses (Other Use)",
       x = "Count of Residential Uses (% floors)",
       y = "Residential Uses (% area)") +
  scale_fill_discrete() + # Use discrete colors for categories
  theme_minimal()

ggplot(data = mart_floorsummary_use_frac_byPK, aes(x = OtherUse_Residential_CntPerc, y = OtherUse_Residential_AreaPerc, fill = stringi::stri_trans_general(mart_title_df$'구조_코드_명', "Hangul-Latin"))) +
  geom_hex(bins = 300) +
  labs(title = "Residential Uses (Other Use)",
       x = "Count of Residential Uses (% floors)",
       y = "Residential Uses (% area)") +
  scale_fill_discrete() + # Use discrete colors for categories
  theme_minimal()



### 층 정보 

# str_remove_all("a a b. ", pattern = "\\ ")

mart_floorsummary_df$'층_번호_명' = str_squish(str_remove_all(mart_floorsummary_df$'층_번호_명', "\\ "))

# mart_floorsummary_df[is.na(mart_floorsummary_df$'층_구분_코드'),]
table(mart_floorsummary_df$'층_번호_명') %>% sort %>% tail(100)
# table(mart_floorsummary_df$'층_구분_코드_명') %>% data.table
# V1        N
# <char>    <int>
#   1:         각층      216
# 2: 복수층(상층)        6
# 3: 복수층(하층)        6
# 4:         옥탑   415078
# 5:         지상 18832767
# 6:         지하  1512361


# 층 구분 코드 없는 경우 
# mart_floorsummary_df_empty = mart_floorsummary_df[is.na(mart_floorsummary_df$'층_구분_코드'),]
# table(mart_floorsummary_df_empty$'층_번호_명')
# table(mart_floorsummary_df_empty$'층_번호_명' %>% is.na)
# table(mart_floorsummary_df_empty$'층_번호') #  %>% is.na)
# table(mart_floorsummary_df_empty$'층_번호', mart_floorsummary_df_empty$'층_번호_명') #  %>% is.na)

# 우선 층번호로 처리 
# floorno_unique_v = sort(unique(mart_floorsummary_df$'층_번호'))
# length(floorno_unique_v)

under_idx = mart_floorsummary_df$'층_번호_명' == "지하"
# floorno_v[under_idx] %>% table


# 
floorno_v = as.numeric(mart_floorsummary_df$'층_번호')
table(is.na(floorno_v))
table(floorno_v == "")
table(floorno_v == 0)

floorno_v[floorno_v == 123] 
floorno_v[floorno_v == 101] 

FLOOR_MAX = 123 # 롯데타워 
floorno_v[floorno_v > FLOOR_MAX] = NA

# table(floorno_v)
# table(is.na(floorno_v))
#    FALSE     TRUE 
# 20760873      114 

 

# 0층하고 NA 층 처리 


# 층 번호 이름 처리 
# floornames_v = names(table(mart_floorsummary_df$'층_번호_명'))
# 
# floornames_v[str_detect(floornames_v, "하 1층")]
# floornames_v[str_detect(floornames_v, "지하 1층")]
# floornames_v[str_detect(floornames_v, "하  1층")]
# 
# floornames_v[str_detect(floornames_v, "1층")]
# floornames_v[str_detect(floornames_v, "1 층")]
# floornames_v[str_detect(floornames_v, "1  층")]

floor_missing_idx = (!is.na(floorno_v) | (floorno_v==0))

missing_floor_names_v = names(table(mart_floorsummary_df$'층_번호_명'[floor_missing_idx]))
missing_floor_names_v = str_squish(missing_floor_names_v)
# unique(missing_floor_names_v)

table(mart_floorsummary_df$'층_번호_명'[floor_missing_idx]) %>% sort %>% tail(50)

# 지하1층 
u1_idx = which(str_detect(missing_floor_names_v, "지하1|지1|하1층|하일층|B1층"))
u1_v = missing_floor_names_v[u1_idx]


missing_floor_names_tmp = setdiff(missing_floor_names_v, u1_v)

# 지상1층 
o1_idx = c(grep(missing_floor_names_tmp, pattern = "^1층"), grep(missing_floor_names_tmp, pattern = "^지상1층"), grep(missing_floor_names_tmp, pattern = "동1층|장1층|자상1층|일층|지층"),  grep(missing_floor_names_tmp, pattern = "\\)1층"),  grep(missing_floor_names_tmp, pattern = "호1층"))
o1_idx = unique(o1_idx)
o1_v = missing_floor_names_tmp[o1_idx]

missing_floor_names_tmp = setdiff(missing_floor_names_tmp, o1_v)
sample(missing_floor_names_tmp)

# 지상2층 
o2_idx = c(grep(missing_floor_names_tmp, pattern = "^2층"), grep(missing_floor_names_tmp, pattern = "^지상2층"), grep(missing_floor_names_tmp, pattern = "동2층"))
o2_v = missing_floor_names_tmp[o2_idx]

missing_floor_names_tmp = setdiff(missing_floor_names_tmp, o2_v)


sample(missing_floor_names_tmp)
 

missing_floor_names_v[u1_v]
u2_v = str_detect(missing_floor_names_v, "지하2|지2")
table(u2_v)



floorno_v[floorno_v==0] = NA
floorno_v_ou = floorno_v
under_idx[is.na(under_idx)] = FALSE
floorno_v_ou[under_idx] = - (floorno_v_ou[under_idx] )

mart_floorsummary_df$FLOOR_NO = floorno_v_ou # 지하 구분 


mart_floorsummary_floor_byPK <- mart_floorsummary_df[, c("관리_건축물대장_PK", "FLOOR_NO")] %>%
  group_by(관리_건축물대장_PK) %>%
  summarise(
    FLOOR_NO = list(FLOOR_NO),
    .groups = 'drop'  # Avoid carrying forward grouping structure
  )

 
mart_floorsummary_floor_byPK = left_join(mart_title_df[, c('관리_건축물대장_PK' )], mart_floorsummary_floor_byPK, by ="관리_건축물대장_PK")


# Generate sorted zoning and other zoning info strings
mart_floorsummary_floor_byPK2 <- mart_floorsummary_floor_byPK %>%
  mutate(
    FLOOR_NO_MIN = sapply(FLOOR_NO, function(x) min(x, na.rm=T)), 
    FLOOR_NO_MAX = sapply(FLOOR_NO, function(x) max(x, na.rm=T))
  )


range(mart_floorsummary_floor_byPK2$FLOOR_NO_MIN)
table(mart_floorsummary_floor_byPK2$FLOOR_NO_MIN > 1)
range(mart_floorsummary_floor_byPK2$FLOOR_NO_MAX)
table(mart_floorsummary_floor_byPK2$FLOOR_NO_MAX  < 0 )

mart_floor_v  = as.numeric(mart_title_df$'지상_층_수') + as.numeric(mart_title_df$'지하_층_수')
mart_floor_v[mart_floor_v>FLOOR_MAX] = NA


hist(mart_floorsummary_floor_byPK2$FLOOR_NO_MAX - mart_floorsummary_floor_byPK2$FLOOR_NO_MIN, breaks = 123, xlim = c(0, 30))
hist(mart_floor_v,  breaks = 123, xlim = c(0, 30))

mart_fullinfo_df = cbind(mart_title_df, mart_zoning_byPK3[,-1], mart_floorsummary_use_frac_byPK[,-1],  mart_floorsummary_floor_byPK2[,-1])
colnames(mart_fullinfo_df)
colnames(mart_fullinfo_df)[1] = "Building_PK"
mart_fullinfo_df$TitleUse = NULL # 중복 



# 주용도가 주택 
# RESIDENTIAL_TITLE_USE_IDX =  str_detect(mart_fullinfo_df$'주_용도_코드_명', paste0(residential_keywords, collapse="|"))



write_parquet(mart_fullinfo_df, sink =paste0(path_info, "MART_June2023_Attributes_ByTitlePK_18Nov2025.parquet"))











stop("ends here")





















# @todo 오탈자 수정
mainuse_concat_v = sapply(mart_floorsummary_use_byPK$MAIN_USE, FUN = function(x) paste0(sort(unique(str_trim(x))), collapse = " "))
otheruse_concat_v = sapply(mart_floorsummary_use_byPK$OTHER_USE, FUN = function(x) paste0(sort(unique(str_trim(x))), collapse = " "))

length(unique(mainuse_concat_v))
length(unique(otheruse_concat_v))

# table(mainuse_v) %>% sort %>% tail

# 층별개요 주용도


mainuse_concat_v[mainuse_concat_v==""] = NA
otheruse_concat_v[otheruse_concat_v==""] = NA

# table(is.na(otheruse_v))
# table(otheruse_v == "")



RESIDENTIAL_MAIN_USE_IDX = str_detect(mainuse_v, paste0(residential_keywords, collapse="|"))
RESIDENTIAL_OTHER_USE_IDX = str_detect(otheruse_v, paste0(residential_keywords, collapse="|"))


RESIDENTIAL_BOTH_USE_IDX = RESIDENTIAL_MAIN_USE_IDX & RESIDENTIAL_OTHER_USE_IDX
RESIDENTIAL_USE_IDX = RESIDENTIAL_BOTH_USE_IDX | RESIDENTIAL_OTHER_USE_IDX

# 기타용도가 상업 등 있는 경우 


table(RESIDENTIAL_MAIN_USE_IDX)
table(RESIDENTIAL_OTHER_USE_IDX)
table(RESIDENTIAL_BOTH_USE_IDX)
table(RESIDENTIAL_USE_IDX) 

table(RESIDENTIAL_USE_IDX == RESIDENTIAL_OTHER_USE_IDX)


RESIDENTIAL_MIXEDUSE_TYPE1_IDX = (!RESIDENTIAL_TITLE_USE_IDX) & RESIDENTIAL_USE_IDX
table(RESIDENTIAL_MIXEDUSE_TYPE1_IDX) # 표제부 용도는 아닌데 주거 포함


# 주용도가 주거인 경우
# RESIDENTIAL_MIXEDUSE_TYPE2_IDX = (RESIDENTIAL_TITLE_USE_IDX) & (!RESIDENTIAL_USE_IDX)
# table(RESIDENTIAL_MIXEDUSE_TYPE2_IDX) # 표제부 용도는 맞는데 상가 등 포함


# 주거 
RESIDENTIAL_PK = mart_floorsummary_use_byPK$'관리_건축물대장_PK'[RESIDENTIAL_TITLE_USE_IDX]

# 주상복합 레이블을 표제부에 추가

MIXED_USE_PK = mart_floorsummary_use_byPK$'관리_건축물대장_PK'[RESIDENTIAL_MIXEDUSE_TYPE1_IDX]


# mart_title_MIXED_df = mart_title_df[mart_title_df$'관리_건축물대장_PK' %in% MIXED_USE_PK,] 
# mart_floorsummary_MIXED_df = mart_floorsummary_df  [mart_floorsummary_df$'관리_건축물대장_PK' %in% MIXED_USE_PK,] 
# 
# nrow(mart_title_MIXED_df)
# nrow(mart_floorsummary_MIXED_df)


# write_parquet(mart_title_MIXED_df, paste0("mart_title_MIXED_df_n", nrow(mart_title_MIXED_df), ".parquet"))
# write_parquet(mart_floorsummary_MIXED_df, paste0("mart_floorsummary_MIXED_df_n", nrow(mart_floorsummary_MIXED_df), ".parquet"))









# 예전에 오피스텔 분석했던 것 
### 
table(mart_floorsummary_df$'주_용도_코드_명' %>% is.na)
table(mart_floorsummary_df$'주_용도_코드' %>% is.na)
table((is.na(mart_floorsummary_df$'주_용도_코드') & is.na(mart_floorsummary_df$'주_용도_코드')))
# code > name

table(mart_floorsummary_df$'주_용도_코드_명')
table(mart_floorsummary_df$'주_용도_코드')

use_tb1 = table(mart_floorsummary_df$'주_용도_코드_명', mart_floorsummary_df$'주_용도_코드')

use_code_v = colnames(use_tb1)
use_name_v = rownames(use_tb1)

use_code_v[use_code_v %in% use_name_v]
# 공장, 학교

## 타워팰리스
tp_floorsummary_df = mart_floorsummary_df[mart_floorsummary_df$'관리_건축물대장_PK' == "11680-2211", ]
cbind(tp_floorsummary_df$'주_용도_코드_명', tp_floorsummary_df$'기타_용도')

## 기타용도
use_detail_tb = table(mart_floorsummary_df$'기타_용도')
sort(use_detail_tb, T) %>% head
use_detail_names_v = names(use_detail_tb)
ofi_v = use_detail_names_v[str_detect(use_detail_names_v, pattern = c("오피|주상복합"))]
ofi_v2 = ofi_v[! (str_detect(ofi_v, pattern = c("주차")))]
ofi_v3 = ofi_v2[! (str_detect(ofi_v2, pattern = c("주차|관리실|계단|주민공동시설|통신실|공공업무시설|휀룸|MDF|소매점|휘트니스|기계실|관리사무소|근린생활시설|직원휴게실|창고|엘레|필로티|전기실|설비실|부속시설|화장실|보일러|물탱크|독서실|관리사무실|제어반실|펌프|수조|세탁|파킹|부대시설|엘리베이터|피로티|학원|병원|경비실|체력단련|한의원|승강기|쓰레기|카페|판매시설|어린이집|공유오피스|체육|안전구역|방재센터|비즈니스|휴게공간|수련시설|소화|폐기물|소호오피스|후론트오피스|회의실|홀|프리미엄오피스|팬룸|휀룸|열교환기|리프트|중앙감시실|복도|ELEV|Elev|비지니스센터|접견실|기계|전기|교육연구시설|공동시설|휴게|방풍|프론트|편의시설|SKY|수차장|옥탑|집회소|주방|방재실|라운지|키즈|M\\.D\\.|판매|영업|커뮤니티|재활용|공용부|골프|로비|LIFT|용원|복리시설|엠디에프실|경로당|헬스|계 단|쉬핑|공조|근린새활시설|2종근생|소방|TPS|치과|취미실|음식|의원|택배|게임제공|금융")))]
sample(ofi_v3)


use_detail_tb[ofi_v3] %>% sort %>% tail%>% rev


### 오피의 주용도
mart_ofi_floorsummary_df = mart_floorsummary_df[mart_floorsummary_df$기타_용도 %in% ofi_v3, ]
table(mart_ofi_floorsummary_df$주_용도_코드_명) %>% sort 



# 층별개요 있는 PK 
PK_floor_v_v = mart_floorsummary_df$관리_건축물대장_PK %>% unique
title_PK_floor_v = mart_title_df$관리_건축물대장_PK[(mart_title_df$관리_건축물대장_PK %in% PK_floor_v_v)]

### 기타용도에 오피스텔이 하나라도 있는 곳

mart_residential_df = mart_floorsummary_df[mart_floorsummary_df$'주_용도_코드_명' %in% c("오피스텔", "다가구주택","아파트", "다세대주택"), ]
mart_residential_pk_v = unique(mart_residential_df$관리_건축물대장_PK)
mart_nonresidential_pk_v = setdiff(PK_floor_v_v, mart_residential_pk_v)


mart_ofi2_df = mart_floorsummary_df[mart_floorsummary_df$기타_용도 %in% ofi_v3, ]
mart_ofi2_pk_v = unique(mart_ofi_df$관리_건축물대장_PK)


table(mart_nonresidential_pk_v %in% mart_ofi2_pk_v)
nonresidential_ofi_v = mart_nonresidential_pk_v[mart_nonresidential_pk_v %in% mart_ofi2_pk_v]
nonresidential_ofi_df = mart_floorsummary_df[mart_floorsummary_df$관리_건축물대장_PK %in% nonresidential_ofi_v, ]

nonresidential_ofi_df



# write.xlsx(use_tb1, file = "주용도코드_용도명.xlsx")

code_tb = readxl::read_xls("건물용도코드.xls", sheet = 1)
code_extra_tb = readxl::read_xls("건물용도코드.xls", sheet = 2)


# not matching quite..
cbind(code_tb$코드값의미[code_tb$코드값 %in% code_extra_tb$코드값], code_extra_tb$코드값의미[code_extra_tb$코드값 %in% code_tb$코드값])


# code_tb
code_notavail = use_code_v[!(use_code_v %in% code_tb$코드값)]





code_notavail[! (as.integer(code_notavail) %in% as.integer( code_tb$코드값))]

code_notavail[code_notavail=="주차"] = "주차장"
code_notavail[code_notavail=="주택"] = "공동주택"

code_notavail[code_notavail=="식당"] = "일반음식점"
code_notavail[code_notavail=="주방"] = "부대시설"
code_notavail[code_notavail=="부엌"] = "부대시설"
code_notavail[code_notavail=="홀"] = "일반음식점"

code_notavail[code_notavail=="숙박"] = "숙박시설"
code_notavail[code_notavail=="모텔"] = "여관"
code_notavail[code_notavail=="사택"] = "기숙사"
code_notavail[code_notavail=="숙소"] = "기숙사"
code_notavail[code_notavail=="객실"] = "호텔"
code_notavail[code_notavail=="관사"] = "기숙사"
code_notavail[code_notavail=="복도"] = "관광호텔"

code_notavail[code_notavail=="옥탑"] = "관광호텔"



code_notavail[code_notavail=="칭고"] = "창고"
code_notavail[code_notavail=="창 고"] = "창고"
code_notavail[code_notavail=="창ㄱ"] = "창고"
code_notavail[code_notavail=="창"] = "창고"
code_notavail[code_notavail=="층"] = "창고"
code_notavail[code_notavail=="지하"] = "창고시설"

code_notavail[code_notavail=="영업"] = "판매 및 영업시설"

code_notavail[code_notavail=="강당"] = "문화 및 집회시설"
code_notavail[code_notavail=="협회"] = "문화 및 집회시설" 

code_notavail[code_notavail=="점포"] = "소매점"
code_notavail[code_notavail=="점"] = "소매점"
code_notavail[code_notavail=="다방"] = "일반음식점"
code_notavail[code_notavail=="난실"] = "부대시설"
code_notavail[code_notavail=="변소"] = "공중화장실"
code_notavail[code_notavail=="욕실"] = "목욕장"


code_notavail[code_notavail=="암자"] = "사찰"
code_notavail[code_notavail=="실험"] = "교육연구시설"
code_notavail[code_notavail=="사원"] = "사찰"

code_notavail[code_notavail=="펌프"] = "부대시설" 
code_notavail[code_notavail=="기계"] = "부대시설" 
code_notavail[code_notavail=="옥탑"] = "부대시설" 
code_notavail[code_notavail=="기계"] = "부대시설" 
code_notavail[code_notavail=="작업"] = "부대시설" 
code_notavail[code_notavail=="기타"] = "부대시설"  # 다용도실 등
code_notavail[code_notavail=="계단"] = "부대시설"
code_notavail[code_notavail=="오양"] = "단독주택" # 제주 구옥



# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "욕실"),] %>% data.frame
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "사원"),] %>% data.frame # 제주 원명사 사찰, 유치원
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "오양"),] %>% data.frame #  제주특별자치도 제주시 한림읍 귀덕리 1006번지 목구조
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "창"),] %>% data.frame # 전부 창고
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "홀"),] %>% data.frame # 식당
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "실험"),] %>% data.frame
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "기타"),] %>% data.frame
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "펌프"),] %>% data.frame # 제주 펌프실
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "복도"),] %>% data.frame # 리베로관광호텔
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "점포"),] %>% data.frame # 자전거포 등
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "다방"),] %>% data.frame
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "객실"),] %>% data.frame # 에메랄드 호텔
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "계단"),] %>% data.frame # 계단실, 옥탑층, 지하
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "층"),] %>% data.frame #  창고 
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "기계"),] %>% data.frame # 기계실, 펌프실 

# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "옥탑"),] %>% data.frame # 계단실, 옥탑실
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "난실"),] %>% data.frame # 세탁소?
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "점"),] %>% data.frame # 점포 
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "지하"),] %>% data.frame #  지하실
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "협회"),] %>% data.frame #  문화및집회시설
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "작업"),] %>% data.frame #  작업실
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "계단"),] %>% data.frame #  계단실
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "변소"),] %>% data.frame #  화장실
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "작업"),] %>% data.frame #  지하실
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "기타"),] %>% data.frame #  대부분 제주도 여러 용도
# mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 == "욕실"),] %>% data.frame #  계단실


code_notavail[code_notavail == "17301"] = "17300" #  
code_notavail[code_notavail == "Z3999"] = "3999" #  
code_notavail[code_notavail == "04406"] = "04404" #  
code_notavail[code_notavail == "03202"] = "4402" # 사무소
code_notavail[code_notavail == "10004"] = "10300"# 연구소
code_notavail[code_notavail == "10001"] = "10000"# 교육연구시설
code_notavail[code_notavail == "15104"] = "15000"# 일반숙박시설
code_notavail[code_notavail == "30003"] = ""# 폐기물재활용시설
code_notavail[code_notavail == "04043"] = ""# 제2종근린생활시설(다중생활시설) 

code_notavail[code_notavail == "04044"] = ""# 제2종근린생활시설(인터넷컴퓨터게임시설제공업) 
code_notavail[code_notavail == "Z8999"] = ""# 기타교육연구및복지시설 (교육연구및복지시설) 
code_notavail[code_notavail == "04040"] = ""# 제2종근린생활시설(교습소) 
code_notavail[code_notavail == "15206"] = ""# 호스텔 
code_notavail[code_notavail == "17302"] = ""# 물품 가공공장   
code_notavail[code_notavail == "Z3000"] = ""# 1, 2종 근린생활시설 
code_notavail[code_notavail == "30001"] = ""# 자원순환관련시설(하수등처리시설
code_notavail[code_notavail == "04025"] = ""#  제2종근린생활시설(인터넷컴퓨터게임시설제공업소)   
code_notavail[code_notavail == "23002"] = "" # 교정및군사시설(군사시설) 군사시설
code_notavail[code_notavail == "30999"] = "" # 자원순환관련시설
code_notavail[code_notavail == "21108"] = "" # 동.식물관련시설(곤충사육사) 
code_notavail[code_notavail == "12101"] = "" # 청소년수련시설 
code_notavail[code_notavail == "31002"] = "" # 야영장시설(화장실)   
code_notavail[code_notavail == "31999"] = "" # 기타야영장시설
code_notavail[code_notavail == "b0299"] = "" # 사무실
code_notavail[code_notavail == "30004"] = "" # 자원순환관련시설(폐기물처분시설)
code_notavail[code_notavail == "30002"] = "" # 자원순환관련시설(고물상) 

code_notavail[code_notavail == "Z6999"] = "" # 판매및영업시설
code_notavail[code_notavail == "22003"] = "" # 분뇨.쓰레기처리시설(폐기물재활용시설) 
code_notavail[code_notavail == "21106"] = "" # 동물및식물관련시설(돈사)  
code_notavail[code_notavail == "31001"] = "" # 야영장시설(관리동) 


code_notavail[code_notavail == "04045"] = "" # 제2종근린생활시설(청소년게임제공업소) 
code_notavail[code_notavail == "Z3001"] = "" # 근린생활시설(소매점) 
code_notavail[code_notavail == "Z3602"] = "" # 근린생활시설(사무소) 
code_notavail[code_notavail == "13002"] = "" # 운동장시설
code_notavail[code_notavail == "21107"] = "" # 동.식물관련시설(양계사)
code_notavail[code_notavail == "12201"] = "" # 청소년수련원
code_notavail[code_notavail == "07001"] = "" # 판매시설(도매시장)
code_notavail[code_notavail == "17308"] = "" # 물품 인쇄공장
code_notavail[code_notavail == "Z3600"] = "" # 근린생활시설(사무실)  
code_notavail[code_notavail == "Z8000"] = "" # 교육연구및복지시설
code_notavail[code_notavail == "09301"] = "" # 의료시설(장례식장)
code_notavail[code_notavail == "27006"] = "" # 관광휴게시설
code_notavail[code_notavail == "Z3699"] = "" # 근린생활시설(사무실) 
code_notavail[code_notavail == "04013"] = "" # 어린이집
code_notavail[code_notavail == "Z7001"] = "" # 축사
code_notavail[code_notavail == "09108"] = "" # 의료시설(요양소) 
code_notavail[code_notavail == "03035"] = "" # 제1종근린생활시설(통신용 시설)
code_notavail[code_notavail == "12102"] = "" # 유스호스텔
code_notavail[code_notavail == "03299"] = "" # 사무소
code_notavail[code_notavail == "03032"] = "" # 제1종근린생활시설(산후조리원)

code_notavail[code_notavail == "04109"] = "" # 제2종근린생활시설(놀이형시설) 
code_notavail[code_notavail == "04041"] = "" # 제2종근린생활시설(동물미용실) 
code_notavail[code_notavail == "30005"] = "" # 자원순환관련시설(폐기물감량화시설)
code_notavail[code_notavail == "24001"] = "" # 방송국
code_notavail[code_notavail == "03203"] = "" # 제1종근린생활시설(부동산중개사무소)
code_notavail[code_notavail == "07202"] = "" # 판매및영업시설(게임제공업소)
code_notavail[code_notavail == "03031"] = "" # 제1종근린생활시설(안마원)
code_notavail[code_notavail == "31003"] = "" # 야영장시설(샤워실(화장실)) 
code_notavail[code_notavail == "15207"] = "" # 관광숙박시설(소형호텔)
code_notavail[code_notavail == "17304"] = "" # 물품 도장공장 
code_notavail[code_notavail == "04026"] = "" # 제2종근린생활시설(청소년게임제공업소)
code_notavail[code_notavail == "13014"] = "" # 운동시설(놀이형시설)
code_notavail[code_notavail == "Z3100"] = "" # 사무실 기계실 물탱크실
code_notavail[code_notavail == "04046"] = "" # 제2종근린생활시설(복합유통게임제공업소)
code_notavail[code_notavail == "07203"] = "" # 판매시설(멀티미디어문화컨텐츠설비제공업소) pc방
code_notavail[code_notavail == "26002"] = "" # 묘지관련시설(납골당)
code_notavail[code_notavail == "31005"] = "" # 야영장시설(취사시설)
code_notavail[code_notavail == "03030"] = "" # 제1종근린생활시설(수퍼마켓) 
code_notavail[code_notavail == "33001"] = "" # 국방군사시설
code_notavail[code_notavail == "10401"] = "" # 교육연구시설 제2종근린생활시설(학원)
code_notavail[code_notavail == "03034"] = "" # 제1종근린생활시설(도시가스배관시설) 
code_notavail[code_notavail == "12399"] = "" # 기타야영장시설 수련시설
code_notavail[code_notavail == "Z3400"] = "" # 종교시설
code_notavail[code_notavail == "Z3012"] = "" # 근린생활시설(공중화장실) 
code_notavail[code_notavail == "17309"] = "" # 공장(물품 수리공장)
code_notavail[code_notavail == "Z9999"] = "" # 기계실공공업무시설주민공동이용시설
code_notavail[code_notavail == "17306"] = "" # 물품 재봉공장 공장(봉제업) 
code_notavail[code_notavail == "Z3205"] = "" # 근린생활시설(제조장)
code_notavail[code_notavail == "Z3201"] = "" # 근린생활시설(일반음식점) 
code_notavail[code_notavail == "08006"] = "" # 판매및영업시설(종합여객시설) 
code_notavail[code_notavail == "Z3199"] = "" # 근린공공시설 근린생활시설
code_notavail[code_notavail == "04027"] = "" # 제2종근린생활시설(복합유통게임제공업소)
code_notavail[code_notavail == "b0001"] = "" # 단독주택
code_notavail[code_notavail == "17307"] = "" # 물품 건조공장 
code_notavail[code_notavail == "Z3011"] = "" # 근린생활시설(대피소) 
code_notavail[code_notavail == "07205"] = "" # 판매시설(인터넷컴퓨터게임시설제공업소) 
code_notavail[code_notavail == "26001"] = "" # 묘지관련시설(화장장)
code_notavail[code_notavail == "17303"] = "" # 물품 염색공장
code_notavail[code_notavail == "Z3005"] = "" # 근린생활시설(의원)
code_notavail[code_notavail == "12302"] = "" # 야영장시설(화장실,샤워실)
code_notavail[code_notavail == "03300"] = "" # 제1종근린생활시설(전기자동차충전소)
code_notavail[code_notavail == "Z3210"] = "" # 근린생활시설(학원)
code_notavail[code_notavail == "Z3210"] = "" # 근린생활시설(학원)
code_notavail[code_notavail == "Z5000"] = "" # 문화및집회시설

code_notavail[code_notavail == "24005"] = "" # 데이터센터
code_notavail[code_notavail == "04047"] = "" # 기타게임시설
code_notavail[code_notavail == "26101"] = "" # 동물화장시설
code_notavail[code_notavail == "Z7002"] = "" # 가축시설
code_notavail[code_notavail == "12301"] = "" # 관리동
code_notavail[code_notavail == "Z3300"] = "" # 운동시설

code_notavail[code_notavail == "Z3019"] = "" # 운동시설
code_notavail[code_notavail == "Z3300"] = "" # 근린생활시설(탁구장)  
code_notavail[code_notavail == "Z3004"] = "" # 일반목욕장
code_notavail[code_notavail == "03201"] = "" # 근린생활시설(금융업소
code_notavail[code_notavail == "Z3002"] = "" # 근린생활시설(휴게음식점)
code_notavail[code_notavail == "Z6000"] = "" # 판매및영업시설
code_notavail[code_notavail == "31004"] = "" # 대피소
code_notavail[code_notavail == "Z3305"] = "" # 제2종근린생활시설(당구장) 
code_notavail[code_notavail == "03033"] = "" # 제1종근린생활시설(가스배관시설) 

code_notavail[code_notavail == "Z3020"] = "" # 근린생활시설(태권도장) 
code_notavail[code_notavail == "Z3003"] = "" # 소매점및미용실 
code_notavail[code_notavail == "02101"] = "" # 공동주택(기숙사)
code_notavail[code_notavail == "Z3206"] = "" # 근린생활시설(수리점)
code_notavail[code_notavail == "Z3202"] = "" # 근린생활시설(휴게음식점)  
code_notavail[code_notavail == "Z3101"] = "" # 근린공공시설(동사무소-기존) 
code_notavail[code_notavail == "04048"] = "" # 제2종근린생활시설(가상현실체험제공업소)
code_notavail[code_notavail == "Z3603"] = "" # 부동산중개업소
code_notavail[code_notavail == "26103"] = "" # 동물전용의납골시설
code_notavail[code_notavail == "20011"] = "" # 전기자동차충전소
code_notavail[code_notavail == "15208"] = "" #   숙박시설(의료관광호텔) 


code_notavail[code_notavail == "03115"] = "" # 건강보험공단사무소
code_notavail[code_notavail == "Z3499"] = "" # 종교집회장
code_notavail[code_notavail == "23101"] = "" # 교정시설
code_notavail[code_notavail == "32102"] = "" # 교정시설
code_notavail[code_notavail == "Z3601"] = "" # 근린생활(금융업소)
code_notavail[code_notavail == "Z3221"] = "" # 제1종근린생활시설(세탁소)
code_notavail[code_notavail == "k3099"] = "" # 소매점
code_notavail[code_notavail == "Z3214"] = "" # 제2종근린생활시설(독서실) 






code_problematic = code_notavail[ !( (code_notavail) %in%  ( code_tb$코드값의미)), ]

code_problematic2 = code_problematic[which(!(as.integer(code_problematic) %in% as.integer( code_tb$코드값)))]


# table(mart_floorsummary_df$기타_용도)
# table(mart_floorsummary_df$기타_용도)

data_problematic = mart_floorsummary_df[which(mart_floorsummary_df$주_용도_코드 %in% code_problematic2),] 

table(data_problematic$주_용도_코드) %>% sort

data_problematic[data_problematic$주_용도_코드 == "17301",] %>% data.frame # 17300 
data_problematic[data_problematic$주_용도_코드 == "Z3999",] %>% data.frame # 3999 기타제1종근생 
data_problematic[data_problematic$주_용도_코드 == "04406",] %>% data.frame # 04404 부동산
data_problematic[data_problematic$주_용도_코드 == "03202",] %>% data.frame # 4402 사무소
data_problematic[data_problematic$주_용도_코드 == "10004",] %>% data.frame # 연구소
data_problematic[data_problematic$주_용도_코드 == "10001",] %>% data.frame # 교육연구시설
data_problematic[data_problematic$주_용도_코드 == "15104",] %>% data.frame # 일반숙박시설
data_problematic[data_problematic$주_용도_코드 == "30003",] %>% data.frame # 폐기물재활용시설
data_problematic[data_problematic$주_용도_코드 == "04043",] %>% data.frame # 제2종근린생활시설(다중생활시설) 

data_problematic[data_problematic$주_용도_코드 == "04044",] %>% data.frame # 제2종근린생활시설(인터넷컴퓨터게임시설제공업) 
data_problematic[data_problematic$주_용도_코드 == "Z8999",] %>% data.frame # 기타교육연구및복지시설 (교육연구및복지시설) 
data_problematic[data_problematic$주_용도_코드 == "04040",] %>% data.frame # 제2종근린생활시설(교습소) 
data_problematic[data_problematic$주_용도_코드 == "15206",] %>% data.frame # 호스텔 
data_problematic[data_problematic$주_용도_코드 == "17302",] %>% data.frame # 물품 가공공장   
data_problematic[data_problematic$주_용도_코드 == "Z3000","기타_용도"] %>% data.frame %>% table# 1, 2종 근린생활시설 
data_problematic[data_problematic$주_용도_코드 == "30001","기타_용도"] %>% data.frame %>% table# 자원순환관련시설(하수등처리시설
data_problematic[data_problematic$주_용도_코드 == "04025","기타_용도"] %>% data.frame %>% table %>% sort#  제2종근린생활시설(인터넷컴퓨터게임시설제공업소)   
data_problematic[data_problematic$주_용도_코드 == "23002","기타_용도"] %>% data.frame %>% table %>% sort # 교정및군사시설(군사시설) 군사시설
data_problematic[data_problematic$주_용도_코드 == "30999","기타_용도"] %>% data.frame %>% table %>% sort # 자원순환관련시설
data_problematic[data_problematic$주_용도_코드 == "21108","기타_용도"] %>% data.frame %>% table %>% sort # 동.식물관련시설(곤충사육사) 
data_problematic[data_problematic$주_용도_코드 == "12101","기타_용도"] %>% data.frame %>% table %>% sort # 청소년수련시설 
data_problematic[data_problematic$주_용도_코드 == "31002","기타_용도"] %>% data.frame %>% table %>% sort # 야영장시설(화장실)   
data_problematic[data_problematic$주_용도_코드 == "31999","기타_용도"] %>% data.frame %>% table %>% sort # 기타야영장시설
data_problematic[data_problematic$주_용도_코드 == "b0299","기타_용도"] %>% data.frame %>% table %>% sort # 사무실
data_problematic[data_problematic$주_용도_코드 == "30004","기타_용도"] %>% data.frame %>% table %>% sort # 자원순환관련시설(폐기물처분시설)
data_problematic[data_problematic$주_용도_코드 == "30002","기타_용도"] %>% data.frame %>% table %>% sort # 자원순환관련시설(고물상) 

data_problematic[data_problematic$주_용도_코드 == "Z6999","기타_용도"] %>% data.frame %>% table %>% sort # 판매및영업시설
data_problematic[data_problematic$주_용도_코드 == "22003","기타_용도"] %>% data.frame %>% table %>% sort # 분뇨.쓰레기처리시설(폐기물재활용시설) 
data_problematic[data_problematic$주_용도_코드 == "21106","기타_용도"] %>% data.frame %>% table %>% sort # 동물및식물관련시설(돈사)  
data_problematic[data_problematic$주_용도_코드 == "31001","기타_용도"] %>% data.frame %>% table %>% sort # 야영장시설(관리동) 


data_problematic[data_problematic$주_용도_코드 == "04045","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(청소년게임제공업소) 
data_problematic[data_problematic$주_용도_코드 == "Z3001","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(소매점) 
data_problematic[data_problematic$주_용도_코드 == "Z3602","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(사무소) 
data_problematic[data_problematic$주_용도_코드 == "13002","기타_용도"] %>% data.frame %>% table %>% sort # 운동장시설
data_problematic[data_problematic$주_용도_코드 == "21107","기타_용도"] %>% data.frame %>% table %>% sort # 동.식물관련시설(양계사)
data_problematic[data_problematic$주_용도_코드 == "12201","기타_용도"] %>% data.frame %>% table %>% sort # 청소년수련원
data_problematic[data_problematic$주_용도_코드 == "07001","기타_용도"] %>% data.frame %>% table %>% sort # 판매시설(도매시장)
data_problematic[data_problematic$주_용도_코드 == "17308","기타_용도"] %>% data.frame %>% table %>% sort # 물품 인쇄공장
data_problematic[data_problematic$주_용도_코드 == "Z3600","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(사무실)  
data_problematic[data_problematic$주_용도_코드 == "Z8000","기타_용도"] %>% data.frame %>% table %>% sort # 교육연구및복지시설
data_problematic[data_problematic$주_용도_코드 == "09301","기타_용도"] %>% data.frame %>% table %>% sort # 의료시설(장례식장)
data_problematic[data_problematic$주_용도_코드 == "27006","기타_용도"] %>% data.frame %>% table %>% sort # 관광휴게시설
data_problematic[data_problematic$주_용도_코드 == "Z3699","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(사무실) 
data_problematic[data_problematic$주_용도_코드 == "04013","기타_용도"] %>% data.frame %>% table %>% sort # 어린이집
data_problematic[data_problematic$주_용도_코드 == "Z7001","기타_용도"] %>% data.frame %>% table %>% sort # 축사
data_problematic[data_problematic$주_용도_코드 == "09108","기타_용도"] %>% data.frame %>% table %>% sort # 의료시설(요양소) 
data_problematic[data_problematic$주_용도_코드 == "03035","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(통신용 시설)
data_problematic[data_problematic$주_용도_코드 == "12102","기타_용도"] %>% data.frame %>% table %>% sort # 유스호스텔
data_problematic[data_problematic$주_용도_코드 == "03299","기타_용도"] %>% data.frame %>% table %>% sort # 사무소
data_problematic[data_problematic$주_용도_코드 == "03032","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(산후조리원)

data_problematic[data_problematic$주_용도_코드 == "04109","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(놀이형시설) 
data_problematic[data_problematic$주_용도_코드 == "04041","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(동물미용실) 
data_problematic[data_problematic$주_용도_코드 == "30005","기타_용도"] %>% data.frame %>% table %>% sort # 자원순환관련시설(폐기물감량화시설)
data_problematic[data_problematic$주_용도_코드 == "24001","기타_용도"] %>% data.frame %>% table %>% sort # 방송국
data_problematic[data_problematic$주_용도_코드 == "03203","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(부동산중개사무소)
data_problematic[data_problematic$주_용도_코드 == "07202","기타_용도"] %>% data.frame %>% table %>% sort # 판매및영업시설(게임제공업소)
data_problematic[data_problematic$주_용도_코드 == "03031","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(안마원)
data_problematic[data_problematic$주_용도_코드 == "31003","기타_용도"] %>% data.frame %>% table %>% sort # 야영장시설(샤워실(화장실)) 
data_problematic[data_problematic$주_용도_코드 == "15207","기타_용도"] %>% data.frame %>% table %>% sort # 관광숙박시설(소형호텔)
data_problematic[data_problematic$주_용도_코드 == "17304","기타_용도"] %>% data.frame %>% table %>% sort # 물품 도장공장 
data_problematic[data_problematic$주_용도_코드 == "04026","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(청소년게임제공업소)
data_problematic[data_problematic$주_용도_코드 == "13014","기타_용도"] %>% data.frame %>% table %>% sort # 운동시설(놀이형시설)
data_problematic[data_problematic$주_용도_코드 == "Z3100","기타_용도"] %>% data.frame %>% table %>% sort # 사무실 기계실 물탱크실
data_problematic[data_problematic$주_용도_코드 == "04046","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(복합유통게임제공업소)
data_problematic[data_problematic$주_용도_코드 == "07203","기타_용도"] %>% data.frame %>% table %>% sort # 판매시설(멀티미디어문화컨텐츠설비제공업소) pc방
data_problematic[data_problematic$주_용도_코드 == "26002","기타_용도"] %>% data.frame %>% table %>% sort # 묘지관련시설(납골당)
data_problematic[data_problematic$주_용도_코드 == "31005","기타_용도"] %>% data.frame %>% table %>% sort # 야영장시설(취사시설)
data_problematic[data_problematic$주_용도_코드 == "03030","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(수퍼마켓) 
data_problematic[data_problematic$주_용도_코드 == "33001","기타_용도"] %>% data.frame %>% table %>% sort # 국방군사시설
data_problematic[data_problematic$주_용도_코드 == "10401","기타_용도"] %>% data.frame %>% table %>% sort # 교육연구시설 제2종근린생활시설(학원)
data_problematic[data_problematic$주_용도_코드 == "03034","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(도시가스배관시설) 
data_problematic[data_problematic$주_용도_코드 == "12399","기타_용도"] %>% data.frame %>% table %>% sort # 기타야영장시설 수련시설
data_problematic[data_problematic$주_용도_코드 == "Z3400","기타_용도"] %>% data.frame %>% table %>% sort # 종교시설
data_problematic[data_problematic$주_용도_코드 == "Z3012","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(공중화장실) 
data_problematic[data_problematic$주_용도_코드 == "17309","기타_용도"] %>% data.frame %>% table %>% sort # 공장(물품 수리공장)
data_problematic[data_problematic$주_용도_코드 == "Z9999","기타_용도"] %>% data.frame %>% table %>% sort # 기계실공공업무시설주민공동이용시설
data_problematic[data_problematic$주_용도_코드 == "17306","기타_용도"] %>% data.frame %>% table %>% sort # 물품 재봉공장 공장(봉제업) 
data_problematic[data_problematic$주_용도_코드 == "Z3205","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(제조장)
data_problematic[data_problematic$주_용도_코드 == "Z3201","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(일반음식점) 
data_problematic[data_problematic$주_용도_코드 == "08006","기타_용도"] %>% data.frame %>% table %>% sort # 판매및영업시설(종합여객시설) 
data_problematic[data_problematic$주_용도_코드 == "Z3199","기타_용도"] %>% data.frame %>% table %>% sort # 근린공공시설 근린생활시설
data_problematic[data_problematic$주_용도_코드 == "04027","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(복합유통게임제공업소)
data_problematic[data_problematic$주_용도_코드 == "b0001","기타_용도"] %>% data.frame %>% table %>% sort # 단독주택
data_problematic[data_problematic$주_용도_코드 == "17307","기타_용도"] %>% data.frame %>% table %>% sort # 물품 건조공장 
data_problematic[data_problematic$주_용도_코드 == "Z3011","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(대피소) 
data_problematic[data_problematic$주_용도_코드 == "07205","기타_용도"] %>% data.frame %>% table %>% sort # 판매시설(인터넷컴퓨터게임시설제공업소) 
data_problematic[data_problematic$주_용도_코드 == "26001","기타_용도"] %>% data.frame %>% table %>% sort # 묘지관련시설(화장장)
data_problematic[data_problematic$주_용도_코드 == "17303","기타_용도"] %>% data.frame %>% table %>% sort # 물품 염색공장
data_problematic[data_problematic$주_용도_코드 == "Z3005","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(의원)
data_problematic[data_problematic$주_용도_코드 == "12302","기타_용도"] %>% data.frame %>% table %>% sort # 야영장시설(화장실,샤워실)
data_problematic[data_problematic$주_용도_코드 == "03300","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(전기자동차충전소)
data_problematic[data_problematic$주_용도_코드 == "Z3210","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(학원)
data_problematic[data_problematic$주_용도_코드 == "Z3210","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(학원)
data_problematic[data_problematic$주_용도_코드 == "Z5000","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 문화및집회시설

data_problematic[data_problematic$주_용도_코드 == "24005","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 데이터센터
data_problematic[data_problematic$주_용도_코드 == "04047","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 기타게임시설
data_problematic[data_problematic$주_용도_코드 == "26101","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 동물화장시설
data_problematic[data_problematic$주_용도_코드 == "Z7002","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 가축시설
data_problematic[data_problematic$주_용도_코드 == "12301","기타_용도"] %>% data.frame %>% table %>% sort # 관리동
data_problematic[data_problematic$주_용도_코드 == "Z3300","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 운동시설

data_problematic[data_problematic$주_용도_코드 == "Z3019","기타_용도"] %>% data.frame %>% table %>% sort # 운동시설
data_problematic[data_problematic$주_용도_코드 == "Z3300","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 근린생활시설(탁구장)  
data_problematic[data_problematic$주_용도_코드 == "Z3004","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 일반목욕장
data_problematic[data_problematic$주_용도_코드 == "03201","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(금융업소
data_problematic[data_problematic$주_용도_코드 == "Z3002","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(휴게음식점)
data_problematic[data_problematic$주_용도_코드 == "Z6000","기타_용도"] %>% data.frame %>% table %>% sort # 판매및영업시설
data_problematic[data_problematic$주_용도_코드 == "31004","기타_용도"] %>% data.frame %>% table %>% sort # 대피소
data_problematic[data_problematic$주_용도_코드 == "Z3305","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(당구장) 
data_problematic[data_problematic$주_용도_코드 == "03033","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(가스배관시설) 

data_problematic[data_problematic$주_용도_코드 == "Z3020","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(태권도장) 
data_problematic[data_problematic$주_용도_코드 == "Z3003","기타_용도"] %>% data.frame %>% table %>% sort # 소매점및미용실 
data_problematic[data_problematic$주_용도_코드 == "02101","기타_용도"] %>% data.frame %>% table %>% sort # 공동주택(기숙사)
data_problematic[data_problematic$주_용도_코드 == "Z3206","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(수리점)
data_problematic[data_problematic$주_용도_코드 == "Z3202","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활시설(휴게음식점)  
data_problematic[data_problematic$주_용도_코드 == "Z3101","기타_용도"] %>% data.frame %>% table %>% sort # 근린공공시설(동사무소-기존) 
data_problematic[data_problematic$주_용도_코드 == "04048","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(가상현실체험제공업소)
data_problematic[data_problematic$주_용도_코드 == "Z3603","기타_용도"] %>% data.frame %>% table %>% sort # 부동산중개업소
data_problematic[data_problematic$주_용도_코드 == "26103","기타_용도"] %>% data.frame %>% table %>% sort # 동물전용의납골시설
data_problematic[data_problematic$주_용도_코드 == "20011","기타_용도"] %>% data.frame %>% table %>% sort # 전기자동차충전소
data_problematic[data_problematic$주_용도_코드 == "15208","주_용도_코드_명"] %>% data.frame %>% table %>% sort #   숙박시설(의료관광호텔) 


data_problematic[data_problematic$주_용도_코드 == "03115","주_용도_코드_명"] %>% data.frame %>% table %>% sort # 건강보험공단사무소
data_problematic[data_problematic$주_용도_코드 == "Z3499","기타_용도"] %>% data.frame %>% table %>% sort # 종교집회장
data_problematic[data_problematic$주_용도_코드 == "23101","기타_용도"] %>% data.frame %>% table %>% sort # 교정시설
data_problematic[data_problematic$주_용도_코드 == "32102","기타_용도"] %>% data.frame %>% table %>% sort # 교정시설
data_problematic[data_problematic$주_용도_코드 == "Z3601","기타_용도"] %>% data.frame %>% table %>% sort # 근린생활(금융업소)
data_problematic[data_problematic$주_용도_코드 == "Z3221","기타_용도"] %>% data.frame %>% table %>% sort # 제1종근린생활시설(세탁소)
data_problematic[data_problematic$주_용도_코드 == "k3099","기타_용도"] %>% data.frame %>% table %>% sort # 소매점
data_problematic[data_problematic$주_용도_코드 == "Z3214","기타_용도"] %>% data.frame %>% table %>% sort # 제2종근린생활시설(독서실) 



# [1] "03301" "0399"  "98318" "a1999" "Z3006" "Z3018" "Z3212" "Z3604" "01101"
# [10] "76.38" "b7010" "Z3304" "26102" "Z3017" "Z3106" "Z3219" "Z3500" "Z9001"
# [19] "03204" "19022" "Z3009" "Z3403" "23102" "Z3008" "Z3209" "Z3307" "12304"
# [28] "23100" "a5017" "Z3023" "Z3207" "Z3208" "Z3501" "n1001" "n1300" "Z3104"
# [37] "Z3203" "Z3022" "Z3216" "03205" "Z3014" "Z3108" "07204" "07208" "14206"
# [46] "Z3021" "Z3217" "Z3399" "Z3402" "07206" "07207" "10402" "04042" "Z3010"
# [55] "Z3103" "Z3105" "29002" "Z3302" "33999" "Z3220" "Z3401" "12305" "Z3107"
# [64] "12303" "Z3015" "17305" "Z3007" "09106" "" "" "" ""


# write.xlsx(data_problematic, file = "주용도코드_문제_층별개요.xlsx")


data_missing = mart_floorsummary_df[is.na(mart_floorsummary_df$주_용도_코드),]
table(data_missing$기타_용도) %>% sort %>% tail
table(data_missing$구조_코드_명) %>% sort %>% tail
table(data_missing$층_구분_코드) %>% sort #  00 : , 10 : 지하, 20 : 지상, 21 : 복수층(하층), 22 : 복수층(상층), 30 : 옥탑, 40 











# exploration 
if (FALSE) {
  
  
  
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
  
  
  
  
  
  
  table(mart_basicsummary_df$'외필지_수')
  # 0          
  # 22553689 (83%)
  
  
  # 건축물대장 표제부의 '관리_건축물대장_PK' = GIS건물통합정보(월간)의 '시군구코드' + '건축물 ID'
  mart_basicsummary_df$`관리_건축물대장_PK` %>% unique %>% length == mart_basicsummary_df$`관리_건축물대장_PK` %>% length
  mart_basicsummary_df$`관리_건축물대장_PK` %>% unique %>% length
  mart_basicsummary_df$`관리_상위_건축물대장_PK` %>% unique %>% length
  
  
  mart_reptitle_df$`관리_건축물대장_PK` %>% unique %>% length
  #table((mart_reptitle_df$`관리_건축물대장_PK` %>% unique) %in% mart_basicsummary_df$`관리_건축물대장_PK` )
  mart_title_df$`관리_건축물대장_PK` %>% unique %>% length
  # table((mart_title_df$`관리_건축물대장_PK` %>% unique) %in% mart_basicsummary_df$`관리_건축물대장_PK` )
  mart_floorsummary_df$`관리_건축물대장_PK` %>% unique %>% length
  table((mart_floorsummary_df$`관리_건축물대장_PK` %>% unique) %in% mart_basicsummary_df$`관리_건축물대장_PK` )
  table((mart_floorsummary_df$`관리_건축물대장_PK` %>% unique) %in% ((mart_title_df$`관리_건축물대장_PK` %>% unique)))
  # 대부분 있음
  
  which(!((mart_floorsummary_df$`관리_건축물대장_PK` %>% unique) %in% (mart_title_df$`관리_건축물대장_PK` %>% unique)))
  
  # 한림풀에버7단지
  mart_basicsummary_df[1431579, ] %>% data.frame
  
  
  mart_zoning_df$`관리_건축물대장_PK` %>% unique %>% length
  
  pktb1 = table(mart_floorsummary_df$관리_건축물대장_PK)
  # max(pktb1) # 588
  # boxplot(as.numeric(names(table(pktb1) )))
  # summary(as.numeric(names(table(pktb1) )))
  # # Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
  # # 1.0    40.0    79.0    95.4   119.0   588.0 
  # tail(sort(pktb1))
  
  # 51110-100324193     48250-28286 11710-100497085     50130-13114     47190-17137 
  # 326             340             343             366             412 
  # 11530-100195619 
  # 588 
  # 3625080/ nrow(mart_floorsummary_df)
  # 17.5%
  # 디큐브시티
  which(mart_basicsummary_df$`관리_건축물대장_PK` == "11530-100195619")
  mart_basicsummary_df[7572572, ] %>% data.frame
  
  mart_floorsummary_df[1:5,]
  
  
  
  # see what's in basic summary
  mart_reptitle_df[1,] %>% data.frame # 전유부 정보임 
  mart_basicsummary_df[match(mart_reptitle_df[1,]$관리_건축물대장_PK, mart_basicsummary_df$관리_건축물대장_PK),] %>% data.frame
  
  
  
  
  # 표제부에 없는 기본개요의 PK 
  
  # PK_notfound_v = PK_all_v[!(PK_all_v %in% PK_title_v)]
  
  # notfound_sample_df = mart_basicsummary_df[mart_basicsummary_df$관리_건축물대장_PK %in% PK_notfound_v[1:100], ]
  # 왜 등재 되어 있지 않은 지 원인 판단이 어려움.. 
  # 확인함 총괄표제부 PK가 들어 있는 것 위에서 확인함. 전유부 PK도 있음 
  # notfound_sample_df$대지_위치
  # notfound_sample_df$건물_명
  # notfound_sample_df$생성_일자
  # notfound_sample_df$도로명_대지_위치
  
  which(mart_reptitle_df$건물_명  == '보라매삼성쉐르빌') # 이렇게는 안 나옴
  mart_basicsummary_df[which(mart_basicsummary_df$건물_명  == '보라매삼성쉐르빌'),] %>% data.frame # 전유부 관련 정보 
  
  
  
  brm_idx = which(mart_title_df$건물_명 == '보라매삼성쉐르빌') # 6208858
  mart_title_df[brm_idx, "주_용도_코드_명"] %>% data.table
  mart_title_df[brm_idx, "관리_건축물대장_PK"] %>% data.table
  mart_title_df[brm_idx, ] %>% data.frame
  # 쉐르빌 PK 
  mart_floorsummary_df[which(mart_floorsummary_df$관리_건축물대장_PK  =="11590-25074"), ]  %>% data.table# c("주_용도_코드_명", "기타_용도")]
  
  mart_zoning_df[which(mart_zoning_df$관리_건축물대장_PK  =="11590-25074"), ]  %>% data.frame # c("주_용도_코드_명", "기타_용도")]
  
  
  
  which(mart_title_df$건물_명  == '칸타빌레7차')
  mart_title_df[7364796, "주_용도_코드_명"] %>% data.table
  mart_title_df[7364796, "관리_건축물대장_PK"] %>% data.table
  
  mart_title_df[7364796,] %>% data.table  %>% unlist 
  
  mart_floorsummary_df[which(mart_floorsummary_df$관리_건축물대장_PK  =="11620-100280288"), ]  %>% data.table# c("주_용도_코드_명", "기타_용도")]
  
  
  # 사무소         기타창고시설           다세대주택 
  # 11                   13                   15 
  # 관광숙박시설               소매점                 제실 
  # 17                   17                   37 
  # 축사        국방·군사시설           공공용시설 
  # 114                  203                  212 
  # 판매및영업시설             장례시설         묘지관련시설 
  # 225                  314                 1493 
  # 위락시설         방송통신시설   교육연구및복지시설 
  # 2453                 2732                 2885 
  # 운수시설             의료시설             수련시설 
  # 3373                 3727                 4403 
  # 야영장시설             발전시설         근린생활시설 
  # 4562                 4749                 5918 
  # 판매시설         관광휴게시설             운동시설 
  # 8646                 8657                10947 
  # 자원순환관련시설  분뇨.쓰레기처리시설       문화및집회시설 
  # 11336                12428                14162 
  # 업무시설       교정및군사시설       자동차관련시설 
  # 17237                25689                30582 
  # 숙박시설 위험물저장및처리시설             종교시설 
  # 32210                33560                34824 
  # 노유자시설         교육연구시설                 공장 
  # 41701                75908               382776 
  # 창고시설   동물및식물관련시설    제1종근린생활시설 
  # 401067               430621               503751 
  # 공동주택    제2종근린생활시설             단독주택 
  # 538988               570674              4304788 
  
  
  # (tb_use_small2["제1종근린생활시설",]) %>% sort %>% tail(50)
  # (tb_use_small2["제2종근린생활시설",]) %>% sort %>% tail(100)
  #   
  # 
  # tb_small2_names = dimnames(tb_use_small2)[[2]]
  # table(str_detect(tb_small2_names, "주택"))
  # table(str_detect(tb_small2_names, "주택"))
  # 
  # (tb_use_small2["제2종근린생활시설",])
  #  
  
  
}

