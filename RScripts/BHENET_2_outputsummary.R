# reproject the DSM based height
library(sf)
library(terra)
library(exactextractr)

library(doSNOW)
library(dplyr)
library(foreach)
library(parallel)
library(data.table)

library(stringr)


library(ggplot2)
library(corrplot)



### directories/ file paths ----------------------------------------------------

if (Sys.info()["nodename"] %in% c("alanbuntuX570", "MacBook-Pro.fritz.box", "MacBook-Pro-2.fritz.box","MacBook-Pro-4.fritz.box", "Mac-mini.local", "imk-ifu-l2581-3")) { 
  
  
  # 
} else {
  wd = "~/Dropbox/Sustainable AI/Analysis/"
  path_out = "~/Dropbox/Sustainable AI/Analysis/Output/"
  
  # The input file geodatabase
  path_data = paste0("~/Dropbox/Sustainable AI/Data/")
  path_shareddata = paste0("~/DATA_SHARED/")
  
  path_images = "~/DATA_SHARED/" 
}


# Lon-Lat projection 
proj4_LL <- "+proj=longlat +datum=WGS84"
proj4_UTM52N = "+proj=utm +zone=52 +datum=WGS84 +units=m +no_defs"
proj4_EPSG5179 = "+proj=tmerc +lat_0=38 +lon_0=127.5 +k=0.9996 +x_0=1000000 +y_0=2000000 +ellps=GRS80 +towgs84=0,0,0,0,0,0,0 +units=m +no_defs +type=crs"



### BHE-net
RES = 10 # m
patch_size = 256 # pix
patch_size_m = patch_size * RES

BUFFER_WIDTH = floor(patch_size / 2 * sqrt(2)) # 181 m radius

# Required for avoiding a python error 
MIN_FLOAT = -3.4028235*10^38

path_bhenet_out = "~/Dropbox/Sustainable AI/Analysis/BHE-net/data/"
# path_bhenet_out = "~/DATA_BHE-net/data/"

site_prefix = "seoul"

sentinel_names = c("B2", "B3", "B4", "B8", "VV", "VH")
footprint_name = "footprint" # footprint (0 or 1)



# Define the RMSE function
RMSE <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm=T))
}


# boundary_filename = paste0("~/Dropbox/GIS Data/Korea/Admin/BND_SIDO_PG/BND_SIDO_PG.shp")
# boundary = read_sf(boundary_filename, options = "ENCODING=EUC-KR")
# boundary$SIDO_NM_ENG = PROVINCE_NAME[c(1:2, 4, 3, 5:7,  9, 17, 10:16, 8)]
# boundary_TM = st_transform(boundary, st_crs(buildingSHP))
# write_sf(boundary_TM,"~/Dropbox/GIS Data/Korea/Admin/BND_SIDO_PG/BND_SIDO_PG_TM.shp", layer_options = "ENCODING=EUC-KR")

boundary_filename = paste0("~/Dropbox/GIS Data/Korea/Admin/BND_SIDO_PG/BND_SIDO_PG_TM.shp")
boundary_TM = read_sf(boundary_filename)



path_info = "~/Dropbox/Sustainable AI/Data/MART/"


## Use the new MART GIS data
source("RScripts/MART_Common.R")

# getwd()
REGION_NAME = "Seoul"

path_SHARED = paste0("~/DATA_SHARED/")%>% path.expand 


path_MART_GIS = paste0(path_SHARED, "MART_GIS/NewMARTGIS_v4_June2025/") %>% path.expand



# GRDP 
grdp_df = readxl::read_xlsx("../../Data/GRDP/GRDP_2021년_시군구_20250812155216.xlsx")
colnames(grdp_df)[4] = "SIG_CD_GRDP"


if (FALSE) { 
  sig_sf = read_sf("~/Dropbox/GIS Data/Korea/Admin/SIG_202302/sig.shp", options = "ENCODING=EUC-KR")
  
  # The new Lotte tower is 555 m high.
  # sig_sf2 = read_sf("~/Dropbox/KIT/CES_SEOUL/NIE Data/생태계서비스팀 공간정보/01. 각종 경계모음/통계청_행정구역(2022)/시군구행정경계_전국.shp")
  
  sig_sf$SIG_CD2023 = sig_sf$SIG_CD %>% as.numeric
  st_crs(sig_sf) = proj4_EPSG5179
  
  # Gangwon (42 to 51)
  sig_sf$SIG_KOR_NM[str_starts(sig_sf$SIG_CD, pattern = "42")]
  sig_sf$SIG_CD2023[str_starts(sig_sf$SIG_CD, pattern = "42")] = sig_sf$SIG_CD2023[str_starts(sig_sf$SIG_CD, pattern = "42")] + (51 - 42) * 1E3
  # 군위 (경북에서 대구로)
  sig_sf$SIG_CD2023[str_starts(sig_sf$SIG_CD, pattern = "47720")] = 27720 
  
  
  # For GRDP 
  sig_sf$SIG_CD_GRDP = sig_sf$SIG_CD2023
  
  # Suwon (merging)
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4111")] = 41110
  
  # 성남
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4113")] = 41130
  
  # 안양
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4117")] = 41170
  
  # 안산
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4127")] = 41270
  
  # 고양
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4128")] = 41280
  # 용인
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4146")] = 41460
  # 청주
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4311")] = 43110
  # 천안
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4413")] = 44130
  # 전주
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4511")] = 45110
  # 포항
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4711")] = 47110
  # 창원
  sig_sf$SIG_CD_GRDP[str_starts(sig_sf$SIG_CD, pattern = "4812")] = 48120
  
  write_sf(sig_sf, "~/Dropbox/GIS Data/Kor300 000ea/Admin/SIG_202302/sig_2023.gpkg")
  
  grdp_sf <- sig_sf %>%
    group_by(SIG_CD_GRDP) %>%
    summarise()
  
   
  # Join using NAME column
  grdp_sf2 <- left_join(grdp_sf, grdp_df, by = "SIG_CD_GRDP")
  grdp_sf2$Note = NULL
  table(is.na(grdp_sf2$GRDP_2021))
  table(is.na(grdp_sf2$Population_2021))
  
  grdp_sf2$GRDP_2021_WON =  grdp_sf2$GRDP_2021 * 1E6
  grdp_sf2$GRDP_2021_CAPITA_WON = grdp_sf2$GRDP_2021_WON / grdp_sf2$Population_2021 
  
  
  write_sf(grdp_sf2, "../../Data/GRDP/GRDP_2021.gpkg")
  
}

sig_sf = read_sf("~/Dropbox/GIS Data/Korea/Admin/SIG_202302/sig_2023.gpkg")
grdp_sf = read_sf("../../Data/GRDP/GRDP_2021.gpkg")

# table(grdp$SigunguCode %in% grdp_sf$SIG_CD_GRDP)
# grdp$Sigungu[!(grdp$SigunguCode %in% grdp_sf$SIG_CD_GRDP)]
 




 


path_BHENET_OUT = paste0("../../Manuscripts/Building Stock paper/infer_13May2025_unet_pinn_v5/")

SUMMARY_PROVINCES = PROVINCE_NAME # c("Seoul", "Busan", "Jeju", "Daegu", "Ulsan", "Sejong", "Gwangju", "Incheon", "Gyeongbuk", "Daejeon")
r_summary_idxs= match(SUMMARY_PROVINCES, PROVINCE_NAME)

YEAR = 2023
YEAR_POP = 2022
PROCESS_BHENET = FALSE









if (PROCESS_BHENET) {
  
  for(r_idx in (r_summary_idxs)) {
    
    
    REGION_NAME = PROVINCE_NAME[r_idx]
    print(REGION_NAME)
    
    buildingSHP = read_sf(paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v4_2.gpkg"))
    
    BH_pred_name = paste0(path_BHENET_OUT, "bh/", REGION_NAME, "_", YEAR, ".tif")
    BH_pred = rast(BH_pred_name)  
    
    
    dummy_shp = buildingSHP[, "HEIGHT_TOP"]
    
    
    BH_pred_5179 = terra::project(BH_pred, terra::crs(dummy_shp) )
    
    # n_chunks = 30
    # idxs_l = parallel::splitIndices(nrow(dummy_shp), n_chunks)
    
    # 
    # system.time({
    #   BHE_l = foreach(i = seq_along(idxs_l)) %do% {
    #     print(i)
    #     terra::extract(BH_pred_5179, dummy_shp[idxs_l[[i]],1], fun = function(x) as.numeric(quantile(x, probs = 0.95, na.rm=T)), method= "bilinear", ID= F)
    # 
    #   }})
    # BHE_v = do.call(rbind, BHE_l)[,1]
    
    valid_geom_idx = !sapply(dummy_shp$geom, FUN = st_is_empty)
    dummy_shp2 = dummy_shp[valid_geom_idx,] # necessary
    
    options(exactextractr.nthreads = 6)  
    
    extracted <- exactextractr::exact_extract(BH_pred_5179, dummy_shp2, include_cell = TRUE)
    # extracted_bh = sapply(extracted, FUN = function(x) sum(x$value * x$coverage_fraction, na.rm=T) / sum(x$coverage_fraction, na.rm=T ))
    
    
    extracted_bh2 = sapply(extracted, FUN = function(x) weighted_quantile(x$value, x$coverage_fraction,probs = 0.95))
    extracted_bh2[is.nan(extracted_bh2)] = NA
    
    
    
    # Population (100 m) - weighted mean
    pop_rast_name = paste0(path_data , "Population/202204/TIFFs/Population_", REGION_NAME, "_", YEAR_POP, "_EPSG5179.tif")
    pop_rast_5179 = rast(pop_rast_name)  
    
    extracted_pop <- exactextractr::exact_extract(pop_rast_5179, dummy_shp2, include_cell = TRUE)
    extracted_pop2 = sapply(extracted_pop, FUN = function(x) weighted.mean(x$value, w= x$coverage_fraction))
    
    
    
    
    pop_100m_v = rep(NA, nrow(dummy_shp))
    pop_100m_v[valid_geom_idx] = extracted_pop2
    
    
    # # quantile(x$value, probs = 0.9)
    # # wtd.quantile(x$value, x$coverage_fraction,probs = 0.9, na.rm = T)
    # # sum(x$value * x$coverage_fraction, na.rm=T) / sum(x$coverage_fraction, na.rm=T )
    # # 
    # 
    # plot(extracted_bh, extracted_bh2)
    
    
    BHE_v = rep(NA, nrow(dummy_shp))
    BHE_v[valid_geom_idx] = extracted_bh2
    
    # plot(BHE_v, BHE_v2)
    # 
    cor(buildingSHP$HEIGHT_TOP, BHE_v, use="complete.obs")
    #cor(buildingSHP$HEIGHT_GAPFILLED, BHE_v2, use="complete.obs")
    plot(buildingSHP$HEIGHT_TOP, BHE_v)
    # plot(buildingSHP$HEIGHT_GAPFILLED, BHE_v2)
    mean(buildingSHP$HEIGHT_GAPFILLED - BHE_v, na.rm=T)
    # mean(buildingSHP$HEIGHT_GAPFILLED - BHE_v2, na.rm=T)
    
    # summary(BHE_v)
    # table(is.na(BHE_v))
    # cor(buildingSHP$HEIGHT_GAPFILLED, BHE_v, use="complete.obs")
    # # 서울 0.66
    # plot(buildingSHP$HEIGHT_GAPFILLED, BHE_v, asp=1, ylim=c(0, 60), xlim=c(0, 60), cex=0.1, pch=15)
    # 
    
    # system.time({
    #   BHE_l2 = foreach(i = seq_along(idxs_l), .packages = "terra") %do% {
    #     print(i)
    #    terra::extract(BH_pred_5179, dummy_shp[idxs_l[[i]],1], fun = function(x) max(x, na.rm=T), method= "bilinear", ID= F )
    # 
    #   }
    # })
    # 
    # 
    # 
    # BHE_v2 = do.call(rbind, BHE_l2)[,1]
    # BHE_v2[!is.finite(BHE_v2)] = NA
    # summary(BHE_v2)
    # table(is.na(BHE_v2))
    # cor(buildingSHP$HEIGHT_GAPFILLED, BHE_v2, use="complete.obs") # 서울 0.6587905
    # plot(buildingSHP$HEIGHT_GAPFILLED, BHE_v2)
    # plot(BHE_v, BHE_v2)
    # # plot(buildingSHP$HEIGHT_TOP, BHE_v2)
    # # RMSE(buildingSHP$HEIGHT_GAPFILLED, BHE_v2)
    
    buildingSHP$Height_BHE =  BHE_v
    buildingSHP$Pop100mAvg =  pop_100m_v
    
    
    
    
    write_sf(buildingSHP, paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v4_4.gpkg"))
    
    
  }
} 













path_MART_GIS = "/Users/seo-b/Library/CloudStorage/Dropbox/Sustainable AI/Manuscripts/Building Stock paper/GPKG_19June2025_unet_pinn_v6/"


for(r_idx in r_summary_idxs) {
  
  REGION_NAME = PROVINCE_NAME[r_idx]
  print(REGION_NAME)
  
  buildingSHP = read_sf(paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v4_4.gpkg"), options = "ENCODING=UTF-8")
  
  # VOL1 = buildingSHP$HEIGHT_TOP * buildingSHP$AREA_MART_FOOTPRINT
  # VOL2 = buildingSHP$HEIGHT_TOP * buildingSHP$AREA_POLY
  # 
  # plot(buildingSHP$HEIGHT_TOP, buildingSHP$Height_BHE)  
  # plot(VOL1, VOL2)  
  
  table(buildingSHP$HEIGHT_GAPFILLED < 3)
  
  
  boxplot(buildingSHP$Height_BHE[is.na(buildingSHP$HEIGHT_GAPFILLED)])
  
  cor2 = cor(buildingSHP$HEIGHT_TOP, buildingSHP$Height_BHE, use = "complete.obs", method = "spearman")%>% round(digits=2)
  cor1 = cor(buildingSHP$HEIGHT_TOP, buildingSHP$Height_BHE, use = "complete.obs")%>% round(digits=2)
  rmse1 = RMSE(buildingSHP$HEIGHT_TOP, buildingSHP$Height_BHE) %>% round(digits=2)
  
  diff= buildingSHP$HEIGHT_TOP - buildingSHP$Height_BHE
  diff = diff[!is.na(diff)] 
  mean_bias = mean(diff) %>% round(digits=2)
  
  # cor(buildingSHP$HEIGHT_TOP, buildingSHP$Height_BHE, use = "complete.obs")
  # 
  # 
  p1 = ggplot(data = buildingSHP, aes(x = HEIGHT_TOP , y = Height_BHE, colour = "blue", size = 0.1)) +
    geom_hex(bins = 1000) +
    geom_point(aes(x = HEIGHT_TOP, y = Height_BHE), color = "green", size = 0.1) +  # Another series as points
    # geom_point(aes(x = HEIGHT_GAPFILLED, y = HEIGHT_TOP), color = "green", size = 0.1) +  # Another series as points
    # geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH95_2022), color = "blue", size = 0.1) +  # Another series as points
    # geom_point(aes(x = HEIGHT_TOP, y = GEDI_RH95_2023), color = "blue", size = 0.1) +  # Another series as points
    geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") +  # Add 1:1 line
    labs(title = paste0("Reference Height and Estimated Height (RMSE=",rmse1, "; r=", cor1, "; mean error=", mean_bias, ")"),
         x = "BUILDING HEIGHT REF (m)",
         y = "HEIGHT BHE-net  (m)") +
    theme_minimal()
  
  
  
  p2 = ggplot(data = buildingSHP, aes(x = GEDI_RH95_2023 , y = Height_BHE, colour = "blue", size = 0.1)) +
    # geom_hex(bins = 1000) +
    # geom_point(aes(x = GEDI_RH95_2023, y = Height_BHE), color = "green", size = 0.1) +  # Another series as points
    geom_point(aes(x = GEDI_RH95_2022, y = Height_BHE), color = "red", size = 0.1) +  # Another series as points
    geom_point(aes(x = GEDI_RH95_2021, y = Height_BHE), color = "blue", size = 0.1) +  # Another series as points
    geom_point(aes(x = GEDI_RH95_2020, y = Height_BHE), color = "pink", size = 0.1) +  # Another series as points
    geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") +  # Add 1:1 line
    labs(title = paste0("GEDI_RH95 and Estimated Height"),
         x = "GEDI RH95 (m)",
         y = "HEIGHT BHE-net  (m)") +
    theme_minimal()
  
  figname = paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v4_4.pdf")
  # Open a PDF device to save the plots
  pdf(figname, width = 8, height = 6)  # Adjust width and height as needed
  
  # Print each plot to the PDF file
  print(p1)
  print(p2)
  
  
  dev.off()
  
  
}



