# reproject the DSM based height
library(sf)
library(terra)
# library(exactextractr)

library(doSNOW)
library(dplyr)
library(foreach)
library(parallel)
library(data.table)


# library(ggplot2)
# library(viridis)
# library(ggpointdensity)


### directories/ file paths ----------------------------------------------------

if (Sys.info()["nodename"] %in% c("alanbuntuX570", "MacBook-Pro.fritz.box", "MacBook-Pro-2.fritz.box","MacBook-Pro-4.fritz.box", "Mac-mini.local", "imk-ifu-l2581-3")) { 
  
  # wd = "~/Dropbox/KIT_Modelling/CRAFTY/CRAFTY_newEU/"
  # path_out = "~/Dropbox/KIT_Modelling/CRAFTY/CRAFTY_EU_Output/"
  # # The input file geodatabase
  # path_data = "~/Dropbox/Sustainable AI/Data/"
  # 
  # # Baseline EPAs to train the models
  # path_crafty_csv = "~/Dropbox/KIT_Modelling/CRAFTY/CRAFTY_EU_Output/Andrea-Madingley runs/Baseline - EPAs/"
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


height_r = rast("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_height_10m.tif")
# frac_r = rast("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_footprint_10m.tif")

height_r = project(height_r, y = proj4_UTM52N, res=10, method = "bilinear")
# writeRaster(height_r, "~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_height_10m_UTM.tif")
# frac_r = project(frac_r, y = proj4_UTM52N, res=10)

## Sentinel data

year = 2022

# temporally aggregated (following the SHAFT method, 50p)
sentinel1_r_LL = rast(paste0("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_", year, "_sentinel_1.tif"))
sentinel2_r_LL = rast(paste0("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_", year, "_sentinel_2.tif"))

sentinel1_r = project(sentinel1_r_LL, y = height_r, method = "bilinear")
sentinel2_r = project(sentinel2_r_LL, y = height_r, method = "bilinear")

names(sentinel1_r)
names(sentinel2_r)


summary(sentinel1_r)
sd(values(sentinel1_r[[1]]))
sd(values(sentinel1_r[[2]]))

summary(sentinel2_r)
sd(values(sentinel2_r[["B2_p50"]]))
sd(values(sentinel2_r[["B3_p50"]]))
sd(values(sentinel2_r[["B4_p50"]]))
sd(values(sentinel2_r[["B8_p50"]]))


# # old height sample
# cai_height = rast("../BHE-net/data/cai/beijing_height/0_99.tif")
# old_height = rast("../BHE-net/11110-991_old.tif")
# new_height = rast("../BHE-net/11680-9771_new.tif")
# 
# old_height
# new_height
# 
# values(old_height)
# values(new_height)


### BHE-net
resol = 10 
patch_size = 256
patch_size_m = patch_size * resol


min_float = -3.4028235*10^38




buildingSHP_S1and2 = read_sf(paste0(path_out, "Sentinel1and2_Seoul.gpkg"))

# boxplot(buildingSHP_S1and2$X42)
# which(buildingSHP_S1and2$X42> 600) # lotte tower 555 m
buildingSHP_S1and2[which(buildingSHP_S1and2$X42> 600),]$X42 = NA

buildingSHP_S1and2_nona = buildingSHP_S1and2[buildingSHP_S1and2$X42!=0,]
buildingSHP_S1and2_nona = buildingSHP_S1and2_nona[!is.na(buildingSHP_S1and2_nona$X42),]

buildingSHP_S1and2_nona = st_transform(buildingSHP_S1and2_nona, proj4_UTM52N)

nrow(buildingSHP_S1and2_nona)



# path_bhenet_out = "~/Dropbox/Sustainable AI/Analysis/BHE-net/data/"
path_bhenet_out = "~/DATA_BHE-net/data/"

site_prefix = "seoul"

sentinel_names = c("B2", "B3", "B4", "B8", "VV", "VH")
footprint_name = "footprint" # footprint (0 or 1)


height_name = "height"
# "wsf" # footprint (0, 1, or 255)


# buildingSHP_S1and2_nona_LL$X0 # 관리_건축물대장_PK

patch_ids = buildingSHP_S1and2_nona$X0

wrong_samples = c("11305-100238764", "11305-100238784", "11740-100225038", "11650-18977")
 

## save images
input_all = rast(list(height_r, sentinel1_r, sentinel2_r))


ids_all = 1:nrow(buildingSHP_S1and2_nona)
# ids = 1:10
ids_all_l = splitIndices(nrow(buildingSHP_S1and2_nona), 10)

length(ids_all_l) 




ids = (ids_all_l[[id_seq]])
# ids = (sample(ids_all))
# ids =  ( (ids_all))



for (i in ids) # , .packages = c("sf", "terra")) %do% 
{ 
  
  patch_id = patch_ids[i]
  
  if(patch_id %in% wrong_samples) { 
    next()
  }
  
  
  h_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_height/", patch_id, ".tif")
  
  
  # if(file.exists(h_name)) {
  #   # return(NULL)
  #   next()
  # }
  
  f_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_", footprint_name, "/", patch_id, ".tif")
  
  b2_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_b2/", patch_id, ".tif")
  b3_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_b3/", patch_id, ".tif")
  b4_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_b4/", patch_id, ".tif")
  b8_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_b8/", patch_id, ".tif")
  
  VH_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_VH/", patch_id, ".tif")
  VV_name = paste0(path_bhenet_out, site_prefix, "/", site_prefix, "_VV/", patch_id, ".tif")
  
  # names_v = c(h_name, f_name, b2_name, b3_name, b4_name, b8_name, VH_name, VV_name)
  names_v = c(b2_name, b3_name, b4_name, b8_name, VH_name, VV_name)
  
  
  if(all(sapply(names_v, file.exists))) {
    next()
  }
  
  
  print(paste(i, patch_id))
  
  patch = buildingSHP_S1and2_nona[i,]
  
  # centroid
  ctr = st_centroid(patch)
  ctr_ext = ext(ctr)
  patch_ext = ctr_ext
  
  # create a rectangle
  patch_ext[1] = patch_ext[1] - patch_size_m/2
  patch_ext[2] = patch_ext[2] + patch_size_m/2
  patch_ext[3] = patch_ext[3] - patch_size_m/2
  patch_ext[4] = patch_ext[4] + patch_size_m/2
  
  # patch_dummy
  patch_dummy = rast(patch_ext, res= 10)
  crs(patch_dummy) = proj4_UTM52N
  # patch_r[] = 1:256 # colno
  # plot(patch_r )
  # ncell(patch_r)
  # patch_dummy[] = 1
  
  
  # system.time({
  # patch_input_r =  project(input_all, patch_dummy, method = "bilinear")
  # })
  # 
  # much faster
  system.time({
    patch_input_r =  crop(input_all, patch_dummy) %>% project(patch_dummy, method = "bilinear")
  })
  # must overlap
  
  # patch_height_r = patch_input_r[[1]]
  # patch_height_r[patch_height_r<=0] = min_float
  # patch_height_r[!is.finite(patch_height_r)] = min_float
  # # patch_footprint_r = !is.na(patch_height_r)
  # patch_footprint_r =  patch_height_r != min_float
  # 
  # patch_footprint_r[patch_height_r<=0] = 0
  # # 
  # 
  # # write tif files
  # 
  # # seoul_height
  # writeRaster(patch_height_r,h_name, overwrite=T)
  # 
  # # seoul_footprint
  # writeRaster(patch_footprint_r,f_name, overwrite=T)
  # # 
  # seoul_B2
  writeRaster(patch_input_r[["B2_p50"]], b2_name, overwrite=T)
  
  # seoul_B3
  writeRaster(patch_input_r[["B3_p50"]], b3_name, overwrite=T)
  
  # seoul_B4
  writeRaster(patch_input_r[["B4_p50"]], b4_name, overwrite=T)
  
  # seoul_B8
  writeRaster(patch_input_r[["B8_p50"]], b8_name, overwrite=T)
  
  # seoul_VV
  writeRaster(patch_input_r[["VV_p50"]], VV_name, overwrite=T)
  
  
  # seoul_VH
  writeRaster(patch_input_r[["VH_p50"]], VH_name, overwrite=T)
  
  # print("write raster done")
}

