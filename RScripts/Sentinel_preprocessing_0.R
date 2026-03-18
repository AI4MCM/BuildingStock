
library(openxlsx)
library(sf)
library(data.table)
library(dplyr)
library(foreach)
library(stringr)
library(arrow)
library(ggplot2)
library(units)
library(terra)


path_info = "~/Dropbox/Sustainable AI/Data/MART/"


# getwd()

path_data = "/SSD2TBNEW/DATA_RemoteSensing/Sentinel_2015-2023/" %>% path.expand
# setwd(path_data) # set working directory (to the folder where data files stored)

path_MART = paste0(path_data, "MART/")
path_MART_GIS = paste0(path_data, "MART_GIS/NewMARTGIS_v2_Nov2024/") %>% path.expand


PROVINCE_CODE = c(11, 26, 27, 28, 29, 30, 31, 36, 41, 43, 44, 45, 46, 47, 48, 50, 51)
PROVINCE_NAME = c("Seoul", "Busan", "Daegu", "Incheon", "Gwangju", "Daejeon", "Ulsan", "Sejong", 
                  "Gyeonggi", "Chungbuk", "Chungnam", "Jeonbuk", "Jeonnam", "Gyeongbuk", "Gyeongnam", 
                  "Jeju", "Gangwon")

# PROVINCE_MERGE_IDX = c(2, 7, 9:17)
# PROVINCE_NAME[PROVINCE_MERGE_IDX]

r_idx = 17

yrs = 2015:2017

for (yr in yrs) { 
  
  for(r_idx in seq_along(PROVINCE_CODE)) {
    print(PROVINCE_NAME[r_idx])
    
    for (prod in c("S1", "S2")) { 
      print(prod)
      
      province_code_tmp = (PROVINCE_CODE[r_idx])
      province_name_tmp = (PROVINCE_NAME[r_idx])
      
      path_img = paste0(path_data, yr, "/") 
      
      outname = paste0(path_data, yr, "/", PROVINCE_NAME[r_idx], "_", yr, "_", prod, ".tif") 
      if (file.exists(outname)) { 
        next()
      }
      
      fnames_tmp = list.files(path_img, pattern = paste0(PROVINCE_NAME[r_idx], "_", yr, "_", prod))
      fnames_tmp = fnames_tmp[str_detect(fnames_tmp, pattern = "\\.tif$")]
      
      fnames_full = path.expand(paste0(path_img, fnames_tmp))
      
      if (length(fnames_full)> 1 ) { 
        
        print("mosaicking")
        print(fnames_tmp)
        img_l = lapply(fnames_full, FUN = rast)
        ext_l = sapply(img_l, FUN = ext)
        
        img_final = do.call(mosaic, img_l)
        writeRaster(img_final,filename = outname  )
        
      }
    }
  }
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

