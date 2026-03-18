# https://journals.sagepub.com/doi/10.1177/23998083241262545


library(tidyverse)
library(sf)
library(terra)
library(dplyr)     # 데이터 처리

# pop_kor = rast("../../Data/Population/202204/TIFFs/Population_Seoul_2022_EPSG5179.tif")
# pop_kor = rast("../../Data/Population/202204/TIFFs/Population_Chungnam_2022_EPSG5179.tif")
# pop_kor = rast("../../Data/Population/202204/TIFFs/Population_Gangwon_2022_EPSG5179.tif")
# 


pop_kor_list = list.files("../../Data/Population/202204/TIFFs/", full.names = T)
pop_kor_sprc <- sprc(pop_kor_list)     # SpatRasterCollection
pop_kor  <- mosaic(pop_kor_sprc)   # Mosaic into one SpatRaster

plot(pop_kor)


# 도시화지역 [Urban Area]
# 
# * 'UN 도시분류' 기준
# 유럽연합, 유엔 인간거주계획, 세계은행 등 6개 국제기구가 도시 기준을 표준화하기 위해 만든 도시 개념으로 '20년 UN 통계위원회에서 공식 채택하였으며, 행정구역과 별도로 1㎢ 격자의 상주인구를 집계한 후, 인구규모를 기준으로 도시, 준도시 지역으로 구분함
# - 설정기준: 도시는 인구가 1,500명 이상인 격자 추출 후, 인접한 격자끼리 병합한 격자 그룹 생성, 격자 그룹별 인구 총합이 5만명 이상인 경우, 준도시는 인구가 300명 이상인 격자 추출 후, 인접한 격자끼리 병합한 격자 그룹 생성, 격자 그룹별 인구 총합이 5천명 이상인 경우 해당함
# Degree of Urbanisation
# The DEGURBA methodology consists of two consecutive stages: (1) a grid cell classification and (2) a spatial units classification. In the first stage, the cells of a 1 km² population grid are classified into three different categories based on the following rules, detailed in the GHSL Data Package 2023:
#   
#   Urban Centres are clusters of cells (rooks continuity) with a minimum population density of 1500 inhabitants per km² of permanent land or a minimum ‘optimal’ built-up area threshold. In addition, the total population in these clusters should be at least 50000. Gaps in the urban centres are filled and edges are smoothed.
# Urban Clusters are clusters of cells (queens continuity) with a minimum population density of 300 inhabitants per km² of permanent land and a minimum total population of 5000 inhabitants. Cells that belong to urban centres are removed from urban clusters.
# Rural grid cells do not belong to an urban centre or cluster.
# In the second stage, small administrative or statistical spatial units are classified into (1) cities, (2) towns and semi-dense areas, (3) and rural areas based on the proportion of population in the three grid classes:
#   
# Cities: local units that have at least 50% of their population in urban centres.
# Towns and semi-dense areas: local units that have less than 50% of their population in an urban centre and no more than 50% of their population in rural grid cells.
# Rural areas: local units that have more than 50% of their population in rural grid cells.
# For more information about the methodology, readers can consult Dijkstra et al. 2021, Eurostat 2021 and Global Human Settlement Layer website (GHSL).


pop = aggregate(pop_kor, 10, fun = "sum")


# 도시(>=1500) 마스크 → 패치 ID 계산
city_mask    <- ifel(pop >= 1500, 1, NA)          # 1(유효), NA(비유효)  
city_patches <- patches(city_mask, directions = 8)  # clump 대신 patches



# 패치별 총인구
city_zonal <- zonal(pop, city_patches, fun = "sum", na.rm = TRUE) %>% as.data.frame()
names(city_zonal) <- c("patch_id","pop_sum")
city_ids <- city_zonal$patch_id[city_zonal$pop_sum >= 50000]

# 도시 패치만 남기기
city_groups      <- mask(city_patches, city_patches %in% city_ids, maskvalues = FALSE)
city_final_mask  <- !is.na(city_groups)

# 준도시(>=300)에서 도시 제외 → 패치
semi_mask <- ifel(pop >= 300, 1, NA)
semi_mask[city_final_mask == 1] <- NA  # knock out city pixels

semi_patches <- patches(semi_mask, directions = 8)
semi_zonal   <- zonal(pop, semi_patches, fun = "sum", na.rm = TRUE) %>% as.data.frame()
names(semi_zonal) <- c("patch_id","pop_sum")

semi_ids <- semi_zonal$patch_id[semi_zonal$pop_sum >= 5000]
semi_groups     <- mask(semi_patches, semi_patches %in% semi_ids, maskvalues = FALSE)
semi_final_mask <- !is.na(semi_groups)

# 최종 분류 래스터 (1=농촌, 2=준도시, 3=도시)
degurba <- rast(pop); values(degurba) <- 1
degurba[semi_final_mask] <- 2
degurba[city_final_mask] <- 3

degurba = mask(degurba, pop)

plot(degurba)

writeRaster(degurba, "../Output/KR_admin_2022_DEGURBA.tif")

### 
sgg_sf = read_sf("../../Data/GRDP/GRDP_2021.gpkg")


# 전체 인구합
tot_df <- terra::extract(pop, sgg_sf, fun = "sum", na.rm = TRUE, exact = TRUE) 

# Urban centre 마스크 (3만 남기기)
uc_mask <- degurba == 3
uc_pop  <- mask(pop, uc_mask, maskvalues = FALSE)
uc_pop[!is.finite(uc_pop)] = 0
uc_df <- terra::extract(uc_pop, sgg_sf, fun = "sum", na.rm = TRUE, exact = TRUE) 

# Rural 마스크 (1만 남기기)
rural_mask <- degurba == 1
rural_pop <- mask(pop, rural_mask, maskvalues = FALSE)
rural_pop[!is.finite(rural_pop)] = 0

rural_df <- terra::extract(rural_pop, sgg_sf, fun = "sum", na.rm = TRUE, exact = TRUE)

deg_sgg_df = cbind(TT = tot_df[,2], UC= uc_df[,2], RR = rural_df[,2]) %>% data.frame
deg_sgg_df$SHARE_URBAN = deg_sgg_df$UC / deg_sgg_df$TT
deg_sgg_df$SHARE_RURAL = deg_sgg_df$RR / deg_sgg_df$TT


summary(deg_sgg_df$share_uc)
summary(deg_sgg_df$share_rural)

deg_sgg_df$DEGURBA = case_when(
  deg_sgg_df$SHARE_URBAN >= 0.5               ~ "City",
  deg_sgg_df$SHARE_RURAL > 0.5             ~ "Rural area",
  TRUE                          ~ "Town & semi-dense"
)


sgg_sf$DEGURBA = deg_sgg_df$DEGURBA

openxlsx::write.xlsx(deg_sgg_df, "../Output/DEGURBA_sgg_df.xlsx", rowNames=T)

# plot(sgg_sf["degurba"])  # or: plot(vect(sgg_sf), "degurba")
st_write(sgg_sf, "../Output/KR_admin_2022_DEGURBA.gpkg", delete_dsn = TRUE, quiet = TRUE)






stop("ends here")


library(flexurba)

 
# load the example data for Belgium
data_belgium <- DoU_load_grid_data_belgium()

# run the DEGURBA algorithm with custom parameter settings
classification2 <- DoU_classify_grid(
  data = data_belgium,
  parameters = list(
    UC_density_threshold = 1250,
    UC_size_threshold = 60000,
    UC_gap_fill = FALSE,
    UC_smooth_edge = FALSE
  )
)

# plot the resulting grid
DoU_plot_grid(classification2)



# by unit
download_GHSLdata(output_directory = "data/global", products = "POP", filenames = "global.tif")


# crop the global grid to a custom extent (here: Belgium) and save it
# in the directory "data/belgium"
# the coordinates of the extent should be provided in the Mollweide projection
crop_GHSLdata(
  extent = terra::ext(192000, 485000, 5821000, 6030000),
  global_directory = "data/global", output_filenames = "belgium.tif", 
  output_directory = "data/belgium", global_filenames = "global.tif"
)

# preprocess the data
data1 <- DoU_preprocess_units(
  units = flexurba::units_belgium,
  classification = classification1,
  pop = "data/belgium/belgium.tif"
)

# run the algorithm for the units classification
units_classification <- DoU_classify_units(data1, 
                                           id = "UID",
                                           level1 = TRUE,
                                           values = NULL,
                                           official_workflow = TRUE,
                                           rules_from_2021 = FALSE,
                                           filename = NULL
)

# visualise the results
plot_units(flexurba::units_belgium, classification = units_classification)




# load the grid data
data_belgium <- flexurba::DoU_load_grid_data_belgium()
# load the units and filter for West-Flanders
units_data <- flexurba::units_belgium %>%
  dplyr::filter(GID_2 == "30000")
# classify the grid
classification <- DoU_classify_grid(data = data_belgium)


# official workflow
data1 <- DoU_preprocess_units(
  units = units_data,
  classification = classification,
  pop = data_belgium$pop,
  resample_resolution = 50
)
units_classification1 <- DoU_classify_units(data1)

plot_units(flexurba::units_belgium, classification = units_classification1)

# alternative workflow
data2 <- DoU_preprocess_units(
  units = units_data,
  classification = classification,
  pop = data_belgium$pop
)
units_classification2 <- DoU_classify_units(data2, official_workflow = FALSE)

plot_units(flexurba::units_belgium, classification = units_classification2)



# spatial units classification, dissolved at level 3 (Belgian districts)
data3 <- DoU_preprocess_units(
  units = units_data,
  classification = classification,
  pop = data_belgium$pop,
  dissolve_units_by = "GID_3"
)
units_classification3 <- DoU_classify_units(data3, id = "GID_3")

plot_units(flexurba::units_belgium, classification = units_classification3)




 
