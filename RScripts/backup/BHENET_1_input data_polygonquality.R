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





# path_bhenet_out = "~/Dropbox/Sustainable AI/Analysis/BHE-net/data/"
path_bhenet_out = "~/DATA_BHE-net/data/"

site_prefix = "seoul"

sentinel_names = c("B2", "B3", "B4", "B8", "VV", "VH")
footprint_name = "footprint" # footprint (0 or 1)


height_name = "height"
# "wsf" # footprint (0, 1, or 255)




# Seoul 
# Korea University, NA data patches, overlapping patches etc.
wrong_samples = c("11305-100238764", "11305-100238784", "11740-100225038", "11650-18977", "11290-100256370", "11290-100254947", "11530-100259187", "11530-100233153")







path_info = "~/Dropbox/Sustainable AI/Data/MART/"


## Use the new MART GIS data
source("RScripts/MART_Common.R")

# getwd()
REGION_NAME = "Seoul"

path_SHARED = paste0("~/DATA_SHARED/")%>% path.expand 
path_MART_GIS = paste0(path_SHARED, "MART_GIS/NewMARTGIS_v2_Nov2024/") %>% path.expand

 

buildingSHP = read_sf(paste0(path_MART_GIS, REGION_NAME, "_buildingSHP_MARTinfo_v2_2.gpkg"), options = "ENCODING=UTF-8")

# The new Lotte tower is 555 m high.
buildingSHP[which(buildingSHP$HEIGHT_TOP> 600),]$HEIGHT_TOP = NA

# 
buildingSHP_nonzero = buildingSHP[buildingSHP$HEIGHT_TOP > 0,] # causes too many samples with no true footprint
buildingSHP_nonzero = buildingSHP[!is.na(buildingSHP$HEIGHT_TOP),]

# 여기서 GEDI 높이와 SMAP 높이 더할 것. 일단 GEDI 만? 






if (FALSE) { 
  
  N_THREAD = detectCores() / 2 %>% floor
  
  ST_IDXS = seq(1, nrow(buildingSHP_S1and2_nonzero), by = 1000)
  ED_IDXS = c(ST_IDXS[-1]-1,  nrow(buildingSHP_S1and2_nonzero))
  
  
  IDXS_TODO = 1 # c(15:20)
  print(paste(length(IDXS_TODO), "out of total", length(ST_IDXS), "to go"))
  
  for (IDX_IDX in IDXS_TODO ) { 
    
    
    ST_IDX = ST_IDXS[IDX_IDX]
    ED_IDX = ED_IDXS[IDX_IDX]
    
    IDXS_CURRENT = ST_IDX:ED_IDX
    
    print(ST_IDX)
    print(ED_IDX)
    
    
    cl =makeCluster(N_THREAD)
    registerDoSNOW(cl)
    
    st_time = Sys.time()
    print(st_time)
    
    
    buildingSHP_S1and2_IDX = st_crop(buildingSHP_S1and2, st_buffer(buildingSHP_S1and2_nonzero[IDXS_CURRENT,], BUFFER_WIDTH))
    
    polygon_qality_v = foreach(P_IDX = seq_along(IDXS_CURRENT), .packages = "sf") %dopar% { 
      # cat(P_IDX)
      
      # Calculate buffer
      # p_tmp = buildingSHP_S1and2_nonzero[p_idx,]
      
      # b_tmp = st_buffer(p_tmp, BUFFER_WIDTH)
      # p2_tmp = sf::st_buffer(p_tmp, BUFFER_WIDTH)
      # plot(p2_tmp)
      
      # res1 = st_overlaps(p2_tmp, buildingSHP_S1and2_simple, sparse = F)
      
      # selected_polygons <- buildingSHP_S1and2_simple[st_intersects(buildingSHP_S1and2_simple, p2_tmp), ]
      
      # Identify nearby polygons
      
      system.time({
        # nearby_polygons = st_crop(buildingSHP_S1and2, st_buffer(buildingSHP_S1and2_nonzero[p_idx,], BUFFER_WIDTH))
        nearby_polygons = st_crop(buildingSHP_S1and2, st_buffer(buildingSHP_S1and2_IDX[P_IDX,], BUFFER_WIDTH))
        
      })
      
      idx2 = which(nearby_polygons$X42 != 0 )
      
      # Calculate area for nearby polygons
      ar1 = st_area(nearby_polygons) %>% as.numeric
      # Calculate the area ratio
      res = sum(ar1[idx2], na.rm = TRUE) / sum(ar1, na.rm = TRUE)
      
      
      return(res)
    }
    ed_time = Sys.time()
    print(ed_time)
    print(ed_time - st_time)
    
    polygon_qality_v2 = unlist(polygon_qality_v)
    
    summary(polygon_qality_v2)
    # boxplot(polygon_qality_v2)
    length(polygon_qality_v2)
    
    stopCluster(cl)
    
    # @todo 전체면적 대비로
    
    write.csv(polygon_qality_v2, file = paste0("pq_", ST_IDX, "to", ED_IDX, ".csv"))
    
  }
  
  
  
  csv_names = list.files(pattern = "*.csv")
  
  csv_order = stringr::str_extract(csv_names, "[0-9]+") %>% as.numeric %>% order
  
  csv_all_df = lapply(csv_order, function(x) {
    read.csv(csv_names[x])
  })
  
  csv_all_df2 = do.call(rbind, csv_all_df)
  nrow(csv_all_df2) # must be 286172
  polygon_quality_all_v = csv_all_df2[,2]
  
  boxplot(polygon_quality_all_v)
  
  write.csv(polygon_quality_all_v, file = paste0("polygon_quality_all_v.csv"), row.names = F)
  
}


polygon_quality_all_v = read.csv(file = paste0("polygon_quality_all_v.csv")) %>% unlist %>% as.numeric

buildingSHP_S1and2_nonzero$BH_quality = polygon_quality_all_v

# write_sf(buildingSHP_S1and2_nonzero, paste0(path_out, "Sentinel1and2_Seoul_training_quality.gpkg"), driver = "GPKG")


# buildingSHP_S1and2[match(buildingSHP_S1and2_nonzero$X0, buildingSHP_S1and2$X0),]$BH_quality = polygon_quality_all_v

pdf("figs/polygon_quality_all_v.pdf")
hist(polygon_quality_all_v * 100, xlab = "Area-based BH quality (%)", main = "Distribution of MART BH quality", breaks = 50)
abline(v = selection_threshold* 100, col = "red")
dev.off()


tb1 = table(polygon_quality_all_v > 0.7)
print(tb1)
tb1 / sum(tb1)


table(polygon_quality_all_v > 0.8)


selection_threshold = 0.8 # no more than 20% no data polygons within a buffer



buildingSHP_S1and2_nonzero_qualified = buildingSHP_S1and2_nonzero[buildingSHP_S1and2_nonzero$BH_quality >= selection_threshold,]

buildingSHP_S1and2_nonzero_qualified = st_transform(buildingSHP_S1and2_nonzero_qualified, proj4_UTM52N)

nrow(buildingSHP_S1and2_nonzero_qualified)
boxplot(buildingSHP_S1and2_nonzero_qualified$BH_quality)


# buildingSHP_S1and2_nonzero_qualified$X42



height_r = rast("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_height_10m.tif")
# frac_r = rast("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_footprint_10m.tif")

height_r = project(height_r, y = proj4_UTM52N, res=10, method = "bilinear")
# writeRaster(height_r, "~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_height_10m_UTM.tif")
# frac_r = project(frac_r, y = proj4_UTM52N, res=10)

## Sentinel data

# temporally aggregated (following the SHAFT method, 50p)
sentinel1_r_LL = rast("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_2023_sentinel_1.tif")
sentinel2_r_LL = rast("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_2023_sentinel_2.tif")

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







# path_bhenet_out = "~/Dropbox/Sustainable AI/Analysis/BHE-net/data/"
path_bhenet_out = "~/DATA_BHE-net/data/"

site_prefix = "seoul"

sentinel_names = c("B2", "B3", "B4", "B8", "VV", "VH")
footprint_name = "footprint" # footprint (0 or 1)


height_name = "height"
# "wsf" # footprint (0, 1, or 255)


# buildingSHP_S1and2_nonzero$X0 # 관리_건축물대장_PK

patch_ids = buildingSHP_S1and2_nonzero_qualified$X0
# patch_ids = buildingSHP_S1and2_nonzero$X0


# Korea University, NA data patches, overlapping patches etc.
wrong_samples = c("11305-100238764", "11305-100238784", "11740-100225038", "11650-18977", "11290-100256370", "11290-100254947", "11530-100259187", "11530-100233153")


if (FALSE) { 
  
  ### train / valid samples
  
  # city_name,tile_id
  # seoul, ID.tif
  
  
  path_bhenet_csv_out = "~/Dropbox/Sustainable AI/Analysis/BHE-net/data_path/"
  
  set.seed(1986)
  
  npatches = length(patch_ids)
  
  n_train = floor(npatches * 1.0)
  train_samples = sample(1:npatches, n_train)
  
  valid_ids = buildingSHP_S1and2_nonzero$X0[(buildingSHP_S1and2_nonzero$BH_quality > 0.9)]
  valid_ids = setdiff(valid_ids, wrong_samples)
  
  nvalid = length(valid_ids)
  
  
  
  # [1] "95160 11305-100238764"
  # [1] "96598 11305-100238784"
  
  # wrong samples 
  
  
  train_ids = patch_ids[train_samples]  
  
  train_ids = setdiff(train_ids, wrong_samples)
  train_ids = setdiff(train_ids, valid_ids)
  
  
  
  
  
  fname_train = paste0("ntraining_data_seoul_",  floor(n_train / 1000), "k_v4.csv")
  fname_valid = paste0("nvalidation_data_seoul_",  floor(nvalid / 1000), "k_v4.csv")
  
  
  
  # probrg1 = rg1
  # probrg2 = rg2
  # 
  # mprg
  # 8673 78674 78675 78676 78677 78678 78679 78680
  # 19669 19670
  
  # perc_range = c(0.9823, 0.9835) # error
  perc_range = c(0, 1)
  
  tr_df = data.frame(city_name = rep("seoul", length(train_ids)), tile_id = paste0(train_ids, ".tif"))
  valid_df = data.frame(city_name = rep("seoul", length(valid_ids)), tile_id = paste0(valid_ids, ".tif"))
  
  rg1 = seq(floor(nrow(tr_df) * perc_range[1]), floor(nrow(tr_df) * perc_range[2]))
  rg2 = seq(floor(nrow(valid_df) * perc_range[1]), floor(nrow(valid_df) * perc_range[2]))
  
  
  # rg1
  # rg2
  # # 
  # rg3 = setdiff(probrg1, rg1)
  # rg4 = setdiff(probrg2, rg2)
  # 
  # rg3
  # rg4 
  # 
  # 
  # tr_df = (tr_df)
  # valid_df = valid_df[c(19669, 19670),]
  # valid_df = valid_d
  
  
  write.csv(tr_df[, ], paste0(path_bhenet_csv_out, fname_train), row.names = F, quote = F)
  write.csv(valid_df[,], paste0(path_bhenet_csv_out, fname_valid), row.names = F,quote = F)
  
  
  # which(patch_ids == "11320-2771")
}

## save images
# input_all = rast(list(height_r, sentinel1_r, sentinel2_r))
input_all = rast(list( sentinel1_r, sentinel2_r))


ids_all = 1:nrow(buildingSHP_S1and2_nonzero)
# ids = 1:10
ids_all_l = splitIndices(nrow(buildingSHP_S1and2_nonzero), 10)

length(ids_all_l) 




# ids = (ids_all_l[[id_seq]])
ids = (sample(ids_all))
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
  
  patch = buildingSHP_S1and2_nonzero[i,]
  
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
  
  patch_height_r = patch_input_r[[1]]
  patch_height_r[patch_height_r<=0] = MIN_FLOAT
  patch_height_r[!is.finite(patch_height_r)] = MIN_FLOAT
  # patch_footprint_r = !is.na(patch_height_r)
  patch_footprint_r =  patch_height_r != MIN_FLOAT
  
  patch_footprint_r[patch_height_r<=0] = 0
  #
  
  # write tif files
  
  # seoul_height
  writeRaster(patch_height_r,h_name, overwrite=T)
  
  # seoul_footprint
  writeRaster(patch_footprint_r,f_name, overwrite=T)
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

