
library(openxlsx)
library(sf)
library(data.table)
library(dplyr)
library(foreach)
library(stringr)
library(arrow)
library(ggplot2)
library(units)
library(abind)


path_info = "~/Dropbox/Sustainable AI/Data/MART/"


# getwd()

path_data = "~/DATA_SHARED/" %>% path.expand
# setwd(path_data) # set working directory (to the folder where data files stored)

# path_MART = paste0(path_data, "MART/")
# path_MART_GIS = paste0(path_data, "MART_GIS/NewMARTGIS_v4_June2025/") %>% path.expand
path_MART_GIS =  paste0("~/Dropbox/Sustainable AI/Analysis/BuildingMI/") %>% path.expand

PROVINCE_CODE = c(11, 26, 27, 28, 29, 30, 31, 36, 41, 43, 44, 45, 46, 47, 48, 50, 51)
PROVINCE_NAME = c("Seoul", "Busan", "Daegu", "Incheon", "Gwangju", "Daejeon", "Ulsan", "Sejong", 
                  "Gyeonggi", "Chungbuk", "Chungnam", "Jeonbuk", "Jeonnam", "Gyeongbuk", "Gyeongnam", 
                  "Jeju", "Gangwon")
proj4_LL <- "+proj=longlat +datum=WGS84"
proj4_TM <- "+proj=tmerc +lat_0=38 +lon_0=127 +k=1 +x_0=200000 +y_0=600000 +ellps=GRS80 +units=m +no_defs" # epsg:5186

path_GEDI = "~/Dropbox/Sustainable AI/Analysis/Output/" # to DATA_SHARED

GEDI_REF_LL = read_sf(paste0(path_GEDI, "GEDI_2A_Korea_REF_LL.gpkg"))
GEDI_years = 2019:2023


for(r_idx in rev(seq_along(PROVINCE_CODE))) {
    
  
  print(PROVINCE_NAME[r_idx])
  province_code_tmp = (PROVINCE_CODE[r_idx])
  province_name_tmp = (PROVINCE_NAME[r_idx])
  
  
  buildingSHP = read_sf(paste0(path_MART_GIS, province_name_tmp, "_buildingSHP_MARTinfo_v4.gpkg"))
  # fix topology
  # buildingSHP <- st_make_valid(buildingSHP)
  
  # plot_sf(buildingSHP[, "BDTYP_CD"])
  
  
  # table(is.na(buildingSHP$`높이(m)`))
  buildingSHP$HEIGHT_TOP = as.numeric(buildingSHP$`높이(m)`)
  # summary(buildingSHP$HEIGHT_TOP)
  # boxplot(buildingSHP$HEIGHT_TOP)
  buildingSHP$HEIGHT_TOP[buildingSHP$HEIGHT_TOP > 555] = NA
  
  # 서울은 캐릭터 값은 없었음
  # na_idx = is.na(as.numeric(buildingSHP$`높이(m)`))
  # na_val = buildingSHP$'높이(m)'[na_idx]
  # na_val[!is.na(na_val)]
  
  buildingSHP$AREA_POLY = st_area(buildingSHP) %>% as.numeric
  
  buildingSHP$AREA_MART_FOOTPRINT = as.numeric(buildingSHP$`건축_면적(㎡)`)
  buildingSHP$AREA_MART_LAND = as.numeric(buildingSHP$`대지_면적(㎡)`)
  buildingSHP$AREA_MART_BUILDING = as.numeric(buildingSHP$`연면적(㎡)`)
  buildingSHP$AREA_MART_ALLBUILDINGS = as.numeric(buildingSHP$`총_동_연면적(㎡)`)
  
  
  
  # GEDI 
  
  # Create a bounding box using st_bbox
  bbox_province <- st_bbox(buildingSHP)
  bbox_province_LL = st_transform(bbox_province, crs = proj4_LL)
  GEDI_provnice_LL <- st_crop(GEDI_REF_LL, y = bbox_province_LL) # 
  
  GEDI_TM = st_transform(GEDI_provnice_LL, crs = st_crs(buildingSHP))
  GEDI_TM = st_make_valid(GEDI_TM)
  buildingSHP = st_make_valid(buildingSHP)
  GEDI_MART = st_covered_by(GEDI_TM[,], buildingSHP, prepared = F, sparse = T)
  
  
  # use only shots hit one building
  GEDI_MART_hit_v = sapply(GEDI_MART, FUN = function(x) length(x))
  #  table(GEDI_MART_hit_v)
  # unique(GEDI_MART_hit_v) %>% length
  # 
  # stopifnot(length(unique(GEDI_MART_hit_v))>= 2)
  
  # only single hit 
  GEDI_MART_overlap = GEDI_TM[GEDI_MART_hit_v == 1,]
  nrow(GEDI_MART_overlap)
  
  ### use 12.5 m buffer (25 m in diameter)
  GEDI_FOOTPRINT_RADIUS = 12.5
  GEDI_MART_12.5m = st_buffer(GEDI_MART_overlap, dist = GEDI_FOOTPRINT_RADIUS)[,"shot_number"]
  GEDI_MART_12.5m
  
  
  
  # calculate intersected area
  GEDI_MART_12.5m_clip = st_intersection(GEDI_MART_12.5m, buildingSHP[,], prepared = F, sparse = T)
  GEDI_MART_12.5m_clip_area = st_area(GEDI_MART_12.5m_clip) %>% as.numeric
  summary(GEDI_MART_12.5m_clip_area)
  GEDI_MART_12.5m_clip$OverlappedArea = GEDI_MART_12.5m_clip_area
  
  # use 10~90% overlapped polygons # 근데 center가 hit 했으니까 한 40%는 될 것임
  GEDI_MART_12.5m_clip_selected = GEDI_MART_12.5m_clip[(GEDI_MART_12.5m_clip_area < 0.9* max(GEDI_MART_12.5m_clip_area)) & (GEDI_MART_12.5m_clip_area >= 0.1 * max(GEDI_MART_12.5m_clip_area)), ]
  
  # multiple hits exist 
  length(unique(GEDI_MART_12.5m_clip_selected$shot_number))
  GEDI_valid_shotnumber = unique(GEDI_MART_12.5m_clip_selected$shot_number)
  
  
  
  GEDI_MART_Final_sf = GEDI_TM[GEDI_TM$shot_number %in% GEDI_valid_shotnumber,]
  nrow(GEDI_MART_Final_sf)
  GEDI_MART_Final = GEDI_MART_Final_sf
  GEDI_MART_Final$geom = NULL
  
  # join MART and GEDI data
  GEDI_MART_covered = st_covered_by(GEDI_MART_Final_sf[,], buildingSHP, prepared = F, sparse = T)
  GEDI_MART_covered_v = sapply(GEDI_MART_covered, FUN = function(x) ifelse((length(x)!=1), NA, no = x))
  # 
  # GEDI_MART_IDX = GEDI_MART_covered_v[!is.na(GEDI_MART_covered_v)]
  # GEDI_MART_dt = data.table(MART_A1 = GEDI_MART_IDX, RH95 = GEDI_MART_Final_sf[!is.na(GEDI_MART_IDX),])
  
  N_YEAR = unique(GEDI_MART_Final$Year) %>% length
  
  # multiple hits from different years exist (e.g. 2019 and 2022)
  # # average when multple GEDI points for each year
  
  GEDI_MART_RH95_byYear = by(GEDI_MART_Final[ , c("Year", "rh90", "rh95", "rh100")], simplify = F, INDICES = list( GEDI_MART_Final$Year[ ], GEDI_MART_covered_v[ ]), FUN = function(x) {
    return(colMeans(x, na.rm=T))
  }
  
  )
  
  
  
  # 
  
  
  GEDI_MART_RH95_byYear_2 =   foreach(i = 1:ncol(GEDI_MART_RH95_byYear)) %do% {    
    x = GEDI_MART_RH95_byYear[,i] # slow, could be improved
    sapply(x, FUN = function(x2) if (is.null(x2)) {return(rep(NA, 3))} else {return(x2[-1])})
  }
  
  GEDI_MART_RH95_byYear_3= abind(GEDI_MART_RH95_byYear_2, along = 0.5)
  GEDI_MART_RH95_byYear_m <- matrix(GEDI_MART_RH95_byYear_3, nrow = dim(GEDI_MART_RH95_byYear_3)[1], ncol = dim(GEDI_MART_RH95_byYear_3)[2] * dim(GEDI_MART_RH95_byYear_3)[3])
  
  rownames(GEDI_MART_RH95_byYear_m) = colnames(GEDI_MART_RH95_byYear)
  GEDI_colnames = paste0("GEDI_RH", c(90, 95, 100))
  
  # Issue in Daejeon 
  GEDI_colnames_long = sapply(unique(GEDI_MART_Final$Year), FUN = function(x) paste0(GEDI_colnames, "_", x))  %>% as.vector
  colnames(GEDI_MART_RH95_byYear_m) = GEDI_colnames_long
  
  # str(GEDI_MART_RH95_byYear_3)
  
  
  GEDI_MART_RH95_final = do.call(rbind, GEDI_MART_RH95_byYear)
  
  GEDI_MART_RH95_final_dt = data.table(GEDI_MART_RH95_byYear_m)
  GEDI_MART_RH95_final_dt = cbind(MART_A1 = rownames(GEDI_MART_RH95_byYear_m), GEDI_MART_RH95_final_dt)
  
  # str(GEDI_MART_RH95_final_dt)
  
  
  # buildingSHP$GEDI_RH95 = buildingSHP$GEDI_RH90 = buildingSHP$GEDI_RH100 = buildingSHP$GEDI_Year= NA
  # buildingSHP[GEDI_MART_RH95_final_dt$MART_A1,]$GEDI_RH90 = GEDI_MART_RH95_final_dt$rh90
  # buildingSHP[GEDI_MART_RH95_final_dt$MART_A1,]$GEDI_RH95 = GEDI_MART_RH95_final_dt$rh95
  # buildingSHP[GEDI_MART_RH95_final_dt$MART_A1,]$GEDI_RH100 = GEDI_MART_RH95_final_dt$rh100
  # buildingSHP[GEDI_MART_RH95_final_dt$MART_A1,]$GEDI_Year = GEDI_MART_RH95_final_dt$Year
  
  
  buildingSHP$MART_A1 = NA
  buildingSHP[ rownames(GEDI_MART_RH95_byYear_m), ]$MART_A1 = rownames(GEDI_MART_RH95_byYear_m)
  
  buildingSHP = left_join(buildingSHP, GEDI_MART_RH95_final_dt, by = "MART_A1")
  buildingSHP$MART_A1 = NULL
  
  # SMAP (서울만)
  
  
  if (province_name_tmp == "Seoul") {
    
    s_map_index_dimension = read_sf("~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208)_dimensions_v3valid.gpkg")
    
    s_map_index_dimension = st_transform(s_map_index_dimension, st_crs(buildingSHP))
    
    s_map_index_dimension = st_make_valid(s_map_index_dimension)
    
    poly1 = buildingSHP[,"HEIGHT_TOP"]
    poly2 = s_map_index_dimension[, "SMAP_H"]
    
    # should use largest = T
    buildingSHP_smap = st_join(poly1,  poly2, left = T, largest = T) # slow 
    
    # plot(buildingSHP_smap$HEIGHT_TOP, buildingSHP_smap$SMAP_H, xlim=c(0, 500))
    # abline(a=0, b=1)
    # 
    # cor(buildingSHP_smap$HEIGHT_TOP, buildingSHP_smap$SMAP_H, use = "complete.obs")
    
    
    
    buildingSHP$SMAP_H = buildingSHP_smap$SMAP_H
    
    
    
    
    # Read DSM data 
 
     
    DSM_height_img = terra::rast( paste0(path_data, "S-MAP/Height_DSM_Seoul.tif"))
    dummy_shp = buildingSHP[, "HEIGHT_TOP"]
    
    DSM_height_img_5179 = terra::project(DSM_height_img, terra::crs(dummy_shp) )
  
    
    n_chunks = 30
    idxs_l = parallel::splitIndices(nrow(dummy_shp), n_chunks)
    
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
        terra::extract(DSM_height_img_5179, dummy_shp[idxs_l[[i]],1], fun = function(x) as.numeric(quantile(x, probs = 0.95, na.rm=T)), method= "simple", ID= F )
        
         
        
      }})
    
    
    # valid_geom_idx = !sapply(dummy_shp$geom, FUN = st_is_empty)
    # dummy_shp2 = dummy_shp[valid_geom_idx,] # necessary
    
    # extracted <- exactextractr::exact_extract(DSM_height_img_5179, dummy_shp2, include_cell = TRUE)
    # # extracted_bh = sapply(extracted, FUN = function(x) sum(x$value * x$coverage_fraction, na.rm=T) / sum(x$coverage_fraction, na.rm=T ))
    #  
    # 
    # extracted_bh2 = sapply(extracted, FUN = function(x) weighted_quantile(x$value, x$coverage_fraction,probs = 0.95))
    # extracted_bh2[is.nan(extracted_bh2)] = NA
    # 
    
    
    
    # stopCluster(cl)
    
    DSM_v = do.call(rbind, DSM_l)$DSM_Seoul
    str(DSM_v)
    
    buildingSHP$Height_DSM =  DSM_v
    
      
    
    
  }
  
  
  
  
  
  # The new Lotte tower is 555 m high.
  buildingSHP[which(buildingSHP$HEIGHT_TOP> 600),]$HEIGHT_TOP = NA
  buildingSHP[which(buildingSHP$HEIGHT_TOP==0),]$HEIGHT_TOP = NA
  
  gedi_cols = c("GEDI_RH95_2023", "GEDI_RH95_2022", "GEDI_RH95_2021","GEDI_RH95_2020",  "GEDI_RH95_2019")
  height_cols = c("HEIGHT_TOP", gedi_cols)
  
  if (province_name_tmp == "Seoul") {
    height_cols = c(height_cols, "SMAP_H", "Height_DSM")
  }
  
  height_cols = height_cols[height_cols %in% colnames(buildingSHP)]
  
  
  buildingSHP_HEIGHT = buildingSHP[, height_cols]
  
  buildingSHP_HEIGHT$geom = NULL
  
  height_med = apply(buildingSHP_HEIGHT, MARGIN = 1, FUN = function(x) median(x, na.rm=T))
  
  
  buildingSHP$HEIGHT_GAPFILLED = height_med
  
  
  
  
  
  USE_MAJOR_V = table(buildingSHP$주_용도_코드) %>% sort %>% tail(10) %>% names
  
  p1 = ggplot(data = buildingSHP %>% filter(주_용도_코드 %in% USE_MAJOR_V), aes(x = AREA_POLY, y = AREA_MART_FOOTPRINT, size = 0.1, fill = stringi::stri_trans_general(주_용도_코드_명, "Hangul-Latin"))) +
    geom_hex(bins = 300) +
    labs(title = "MART area data against Polygon data",
         x = "AREA POLYGON (m2)",
         y = "AREA MART BUILDING FOOTPRINT (m2)")  +
    
    scale_fill_discrete() + # Use discrete colors for categories
    xlim(0, 3000) +
    ylim(0, 3000) +
    theme_minimal()
  
  
  
  p2 = ggplot(data = buildingSHP %>% filter(주_용도_코드 %in% USE_MAJOR_V), aes(x = AREA_POLY, y = AREA_MART_LAND, size = 0.1, fill = stringi::stri_trans_general(주_용도_코드_명, "Hangul-Latin"))) +
    geom_hex(bins = 300) +
    labs(title = "MART area data against Polygon data",
         x = "AREA POLYGON (m2)",
         y = "AREA MART LAND (m2)")  +
    
    scale_fill_discrete() + # Use discrete colors for categories
    xlim(0, 3000) +
    ylim(0, 3000) +
    theme_minimal()
  
  
  p3 = ggplot(data = buildingSHP %>% filter(주_용도_코드 %in% USE_MAJOR_V), aes(x = AREA_MART_BUILDING, y = AREA_MART_ALLBUILDINGS, size = 0.1, fill = stringi::stri_trans_general(주_용도_코드_명, "Hangul-Latin"))) +
    geom_hex(bins = 300) +
    labs(title = "MART Builing and All Buildings area size (TITLE DB)",
         x = "AREA MART BUILDING (m2)",
         y = "AREA MART ALLBUILDINGS (m2)")  +
    
    scale_fill_discrete() + # Use discrete colors for categories
    xlim(0, 10000) +
    ylim(0, 10000) +
    theme_minimal()
  
  
  
  # 주거 높이 
  # summary(buildingSHP$HEIGHT_TOP )
  # summary(buildingSHP$MainUse_Residential_AreaPerc )
  # summary(buildingSHP$OtherUse_Residential_AreaPerc )
  
  buildingSHP$HEIGHT_RESIDENTIAL_MU = buildingSHP$HEIGHT_TOP * buildingSHP$MainUse_Residential_AreaPerc
  
  boxplot( buildingSHP$MainUse_Residential_AreaPerc)
  
  buildingSHP$HEIGHT_RESIDENTIAL_MU[is.na( buildingSHP$HEIGHT_RESIDENTIAL_MU)] =  buildingSHP$HEIGHT_TOP[is.na( buildingSHP$HEIGHT_RESIDENTIAL_MU)]
  
  buildingSHP$HEIGHT_RESIDENTIAL_OU = buildingSHP$HEIGHT_TOP * buildingSHP$OtherUse_Residential_AreaPerc
  buildingSHP$HEIGHT_RESIDENTIAL_OU[is.na( buildingSHP$HEIGHT_RESIDENTIAL_OU)] =  buildingSHP$HEIGHT_TOP[is.na( buildingSHP$HEIGHT_RESIDENTIAL_OU)]
  
  buildingSHP$BUILDING_VOLUME =  buildingSHP$HEIGHT_TOP * buildingSHP$AREA_MART_FOOTPRINT
  
  buildingSHP$RESIDENTIAL_VOLUME_MU =  buildingSHP$HEIGHT_RESIDENTIAL_MU * buildingSHP$AREA_MART_FOOTPRINT  
  buildingSHP$RESIDENTIAL_VOLUME_OU =  buildingSHP$HEIGHT_RESIDENTIAL_OU * buildingSHP$AREA_MART_FOOTPRINT
  
  buildingSHP$RESIDENTIAL_VOLUME_MU_POLY =  buildingSHP$HEIGHT_RESIDENTIAL_MU * buildingSHP$AREA_POLY  
  buildingSHP$RESIDENTIAL_VOLUME_OU_POLY =  buildingSHP$HEIGHT_RESIDENTIAL_OU * buildingSHP$AREA_POLY  
  
  
  
  p4 =
    ggplot(data = buildingSHP %>% filter(주_용도_코드 %in% USE_MAJOR_V), aes(x = BUILDING_VOLUME, y = RESIDENTIAL_VOLUME_MU, size = 0.5, fill = stringi::stri_trans_general(주_용도_코드_명, "Hangul-Latin"))) +
    geom_hex(bins = 300) +
    labs(title = "MART Total and Residential Volume (TITLE DB)",
         x = "VOLUME MART BUILDING (m3)",
         y = "VOLUME MART RESIDENTIAL (main use) (m3)")  +
    
    scale_fill_discrete() + # Use discrete colors for categories
    xlim(0, 1E5) +
    ylim(0, 1E5) +
    theme_minimal()
  
  
  p5 = ggplot(data = buildingSHP %>% filter(주_용도_코드 %in% USE_MAJOR_V), aes(x = BUILDING_VOLUME, y = RESIDENTIAL_VOLUME_OU, size = 0.5, fill = stringi::stri_trans_general(주_용도_코드_명, "Hangul-Latin"))) +
    geom_hex(bins = 300) +
    labs(title = "MART Total and Residential Volume (TITLE DB)",
         x = "VOLUME MART BUILDING (m3)",
         y = "VOLUME MART RESIDENTIAL (other use) (m3)")  +
    
    scale_fill_discrete() + # Use discrete colors for categories
    xlim(0, 1E5) +
    ylim(0, 1E5) +
    theme_minimal()
  
  
  p6 = ggplot(data = buildingSHP %>% filter(주_용도_코드 %in% USE_MAJOR_V), aes(x = Total_m2, y = MainUse_Residential_m2, size = 0.5, fill = stringi::stri_trans_general(주_용도_코드_명, "Hangul-Latin"))) +
    geom_hex(bins = 300) +
    labs(title = "MART Total and Residential Area (TITLE DB)",
         x = "AREA MART BUILDING (m2)",
         y = "AREA MART RESIDENTIAL (based on main use) (m2)")  +
    
    scale_fill_discrete() + # Use discrete colors for categories
    xlim(0, 1E5) +
    ylim(0, 1E5) +
    theme_minimal()
  
  
  p7 = ggplot(data = buildingSHP %>% filter(주_용도_코드 %in% USE_MAJOR_V), aes(x = Total_m2, y = OtherUse_Residential_m2, size = 0.5, fill = stringi::stri_trans_general(주_용도_코드_명, "Hangul-Latin"))) +
    geom_hex(bins = 300) +
    labs(title = "MART Total and Residential Area (TITLE DB)",
         x = "AREA MART BUILDING (m2)",
         y = "AREA MART RESIDENTIAL (based on other use) (m2)")  +
    
    scale_fill_discrete() + # Use discrete colors for categories
    xlim(0, 1E5) +
    ylim(0, 1E5) +
    theme_minimal()
  
  
  p8 <- ggplot(data = buildingSHP, aes(x = HEIGHT_TOP, y = GEDI_RH100_2019, colour = "blue", size = 0.1)) +
    # geom_hex(bins = 300) +
    geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH100_2020), color = "blue", size = 0.1) +  # Another series as points
    geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH100_2021), color = "blue", size = 0.1) +  # Another series as points
    geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH100_2022), color = "blue", size = 0.1) +  # Another series as points
    # geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH100_2023), color = "blue", size = 0.1) +  # Another series as points
    geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") +  # Add 1:1 line    
    labs(title = "MART Height and GEDI Height",
         x = "BUILDING HEIGHT TOP (m)",
         y = "GEDI RH 100 (m)") +
    theme_minimal()
  
  
  p9 <- ggplot(data = buildingSHP, aes(x = HEIGHT_TOP, y = GEDI_RH95_2019, colour = "blue", size = 0.1)) +
    # geom_hex(bins = 300) +
    geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH95_2020), color = "blue", size = 0.1) +  # Another series as points
    geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH95_2021), color = "blue", size = 0.1) +  # Another series as points
    geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH95_2022), color = "blue", size = 0.1) +  # Another series as points
    # geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH95_2023), color = "blue", size = 0.1) +  # Another series as points
    geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") +  # Add 1:1 line    
    labs(title = "MART Height and GEDI Height",
         x = "BUILDING HEIGHT TOP (m)",
         y = "GEDI RH 95 (m)") +
    theme_minimal()
  
  
  if (province_name_tmp == "Seoul") {
    
    p10 <- ggplot(data = buildingSHP, aes(x = HEIGHT_TOP, y = SMAP_H, colour = "blue", size = 0.1)) +
      # geom_hex(bins = 300) +
      geom_point(aes(x = HEIGHT_TOP, y = SMAP_H), color = "blue", size = 0.1) +  # Another series as points
      geom_point(aes(x = HEIGHT_TOP, y = Height_DSM), color = "red", size = 0.1) +  # Another series as points
      geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") +  # Add 1:1 line    
      labs(title = "MART Height and GEDI Height",
           x = "BUILDING HEIGHT TOP (m)",
           y = "SMAP (blue) and DSM_95 (red) (m)") +
      theme_minimal()
  }
  
  figname = paste0(path_MART_GIS, province_name_tmp, "_buildingSHP_MARTinfo_v4_2.pdf")
  # Open a PDF device to save the plots
  pdf(figname, width = 8, height = 6)  # Adjust width and height as needed
  
  # Print each plot to the PDF file
  print(p1)
  print(p2)
  print(p3)
  print(p4)
  print(p5)
  print(p6)
  print(p7)
  print(p8)
  print(p9)
  
  if (province_name_tmp == "Seoul") {
    print(p10)
  }
  
  
  # # Arrange plots in a grid (2 plots per row in a 1-row layout)
  # grid.arrange(p2, p3, ncol = 2)
  
  # Close the PDF device to finalize the file
  dev.off()
  
  
  
  write_sf(buildingSHP, paste0(path_MART_GIS, province_name_tmp, "_buildingSHP_MARTinfo_v4_2.gpkg"), options = "ENCODING=UTF-8")
  
}


stop()

# Read SMAP 

# Read DSM data (polygon)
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

