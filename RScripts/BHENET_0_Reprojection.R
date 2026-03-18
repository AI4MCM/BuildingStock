# reproject the DSM based height
library(sf)
library(terra)
# library(exactextractr)

library(doSNOW)
library(dplyr)
library(foreach)
library(parallel)
library(data.table)




 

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


 
site_prefix = "seoul"

sentinel_names = c("B2", "B3", "B4", "B8", "VV", "VH")
footprint_name = "footprint" # footprint (0 or 1)


height_name = "height"
# "wsf" # footprint (0, 1, or 255)


 
 

path_info = "~/Dropbox/Sustainable AI/Data/MART/"


## Use the new MART GIS data
source("RScripts/MART_Common.R")

# getwd()
REGION_NAME = "Seoul"

path_SHARED = paste0("~/DATA_SHARED/")%>% path.expand 
path_MART_GIS = paste0(path_SHARED, "MART_GIS/NewMARTGIS_v2_Nov2024/") %>% path.expand

 
# Chungnam S2 extent error - Used QGIS

 
boundary_filename = paste0("~/Dropbox/GIS Data/Korea/Admin/BND_SIDO_PG/BND_SIDO_PG_TM.shp")
boundary_TM = read_sf(boundary_filename)



r_idx = 2 
yr = 2023


# Population grid (100 m)
pop_fname = "../../Data/Population/202204/(격자)100M_총 인구 수(전체)/021001001_202204.shp"
pop_sf = read_sf(pop_fname)
pop_val_sf = pop_sf[, "VAL"]

path_rast = paste0("../../Manuscripts/Building Stock paper/infer_13May2025_unet_pinn_v5/uis/")

r_idx = 1 

yr_pop = 2022

for(r_idx in (seq_along(PROVINCE_CODE))) {
  
  REGION_NAME = PROVINCE_NAME[r_idx]
  print(REGION_NAME)
  
  pop_rast_filename = paste0("Population_", REGION_NAME, "_", yr_pop, "_S2_EPSG5179.tif")
  
  
  dummy_filename = paste0(path_rast, REGION_NAME, "_", yr, ".tif")
  dummy_r = rast(dummy_filename)
  dummy_r_100 = aggregate(dummy_r, 10)
  
  boundary_TM_tmp = boundary_TM[boundary_TM$SIDO_NM_ == REGION_NAME, "SIDO_NM"]
  boundary_TM_buffer_tmp = st_buffer(boundary_TM_tmp, dist = 5000 ) #  5 km buffer to 

  pop_buffer_sf = st_crop(pop_val_sf, boundary_TM_buffer_tmp)
  pop_buffer_rast = exact_rasterize(pop_buffer_sf,dummy_r = dummy_r_100,fun_name = "wmean", col_name = "VAL")[[1]]
  writeRaster(pop_buffer_rast, filename = pop_rast_filename)
  
}



# r_idx = 1 
for(yr in 2019:2024) {
  for(r_idx in (seq_along(PROVINCE_CODE))) {
    
    REGION_NAME = PROVINCE_NAME[r_idx]
     
    
    s1_filename = paste0("~/DATA_RemoteSensing/Sentinel_2015-2023/EPSG5179/", REGION_NAME, "_", yr, "_S1_EPSG5179.tif")
    s2_filename = paste0("~/DATA_RemoteSensing/Sentinel_2015-2023/EPSG5179/", REGION_NAME, "_", yr, "_S2_EPSG5179.tif")
    
    

    
    boundary_TM_tmp = boundary_TM[boundary_TM$SIDO_NM_ == REGION_NAME, "SIDO_NM"]

    

     
    if (!file.exists(s1_filename)) { 
      print(s1_filename)
      # temporally aggregated (following the SHAFT method, 50p)
      sentinel1_r_LL = rast(paste0("/media/seo-b/EXT10TB/SusAI/Sentinel2 2015-2024/LL/", yr, "/", REGION_NAME, "_", yr, "_S1.tif"))
      
      sentinel1_r = project(sentinel1_r_LL, y = proj4_EPSG5179, method = "bilinear", res = 10)

      boundary_TM_buffer_tmp = st_buffer(boundary_TM_tmp, dist = 5000 ) #  5 km buffer to 
      boundary_TM_r = rasterize(boundary_TM_buffer_tmp, sentinel1_r)
      
 
      
      writeRaster(sentinel1_r * boundary_TM_r, filename = s1_filename)
    }
    
    if (!file.exists(s2_filename)) { 
      print(s2_filename)
      # temporally aggregated (following the SHAFT method, 50p)
      sentinel2_r_LL = rast(paste0("/media/seo-b/EXT10TB/SusAI/Sentinel2 2015-2024/LL/", yr, "/", REGION_NAME, "_", yr, "_S2.tif"))
      
      stop()
      sentinel2_r = project(sentinel2_r_LL, y = proj4_EPSG5179, method = "bilinear", res = 10)
      boundary_TM_buffer_tmp = st_buffer(boundary_TM_tmp, dist = 5000 ) #  5 km buffer to 
      boundary_TM_r = rasterize(boundary_TM_buffer_tmp, sentinel2_r)
      
      writeRaster(sentinel2_r * boundary_TM_r, filename = s2_filename)
    }
    

 
  }
}


 