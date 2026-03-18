library(dplyr)
library(foreach)
library(parallel)
library(terra)
# library(geojsonsf)
library(data.table)
library(sf)


### directories/ file paths ----------------------------------------------------

wd = "~/Dropbox/Sustainable AI/Analysis/BuildingMI/"
path_out = "~/Dropbox/Sustainable AI/Analysis/Output/"

# The input file geodatabase
path_data = paste0("~/Dropbox/Sustainable AI/Data/")
path_shareddata = paste0("~/DATA_SHARED/")

path_images = "~/DATA_SHARED/" 

if (!dir.exists(path_out)) { 
  dir.create(path_out)   
  dir.create(paste0(path_out, "/Plots"))
}
if (!dir.exists( paste0(path_out, "/GeoJSON/"))) {
  dir.create( paste0(path_out, "/GeoJSON/"))
}


setwd(wd)

# Set output dir for downloading the files
home = path.expand("~")

outdir=path_out %>% file.path # use a full-path

n_thread = detectCores() - 2 


# Lon-Lat projection 
proj4_LL <- "+proj=longlat +datum=WGS84"


### Boundary 
# dem_r_name = paste0(path_images, "S-MAP/DEM_SEOUL/Seoul_DEM(1m)_230412.img") 
# dem_r = rast(dem_r_name)
dummy_r_name = paste0(path_images, "S-MAP/Height_DSM_Seoul.tif") 
dummy_r = rast(dummy_r_name)
dummy_10m_r = aggregate(dummy_r, 10, fun=mean, na.rm=T)
Height_DSM_10m_r = dummy_10m_r

# 
# fname_tmp = "~/DATA_SHARED/RemoteSensing/Sentinel_201901-202309/S2A_MSIL1C_20230112T022041_N0509_R003_T52SBG_20230112T040144.SAFE/GRANULE/L1C_T52SBG_A039468_20230112T022043/IMG_DATA/T52SBG_20230112T022041_B01.jp2"
# fname2_tmp = "~/DATA_SHARED/RemoteSensing/Sentinel_201901-202309/S2A_MSIL2A_20230112T022041_N0509_R003_T52SCG_20230112T053551.SAFE/GRANULE/L2A_T52SCG_A039468_20230112T022043/IMG_DATA/R10m/T52SCG_20230112T022041_B02_10m.jp2"
# 
# s2_rast1 = rast(fname_tmp)
# s2_rast2 = rast(fname2_tmp)
# 
# plot(s2_rast1)
# plot(s2_rast2, add=T)



### write SENTINEL data to GPKG


# Sentinel 1 GRDH 
fname_tmp = "../Data/Sentinel/20230909/S1A_IW_GRDH_1SDV_20230909T093231_20230909T093256_050249_060C7C_470F.SAFE/measurement/s1a-iw-grd-vh-20230909t093231-20230909t093256-050249-060c7c-002.tiff"
fname2_tmp = "../Data/Sentinel/20230909/S1A_IW_GRDH_1SDV_20230909T093231_20230909T093256_050249_060C7C_470F.SAFE/measurement/s1a-iw-grd-vv-20230909t093231-20230909t093256-050249-060c7c-001.tiff"
# 
s1_vh_rast = rast(fname_tmp) %>%  rectify
s1_vv_rast = rast(fname2_tmp) %>%  rectify

s1_vh_rast_kr = terra::project(s1_vh_rast, y = dummy_10m_r)
s1_vv_rast_kr = terra::project(s1_vv_rast, y = dummy_10m_r)


## a single snapshot for preliminary analysis
# 2023 09 09 
# only 10 m bands (1C and 2A)

path_selected = paste0(path_data, "Sentinel/20230909/Bands_10m/")

tile_names = c("T52SCG", "T52SBG")
product_names = c("1C", "2A")
sat_names = c("S2A", "S2B")

band_names = list(c("B02","B03", "B04", "B08", "TCI"), c("AOT_10m", "B02_10m","B03_10m", "B04_10m", "B08_10m", "TCI_10m", "WVP_10m"))
band_names_plus2 =  list(c("B02","B03", "B04", "B08", "TCI1", "TCI2", "TCI3"), c("AOT_10m", "B02_10m","B03_10m", "B04_10m", "B08_10m", "TCI1_10m", "TCI2_10m", "TCI3_10m", "WVP_10m"))
p_idx = 1 

s2_l = foreach (p_idx = seq_along(product_names)) %do% { 
  # list.files(path_selected, recursive = T, pattern = "jp2")
  pname = product_names[p_idx]
  print(pname)
  imgnames = lapply(tile_names, FUN = function(x) paste0(path_selected, x, "/", pname, "/", x, "_20230909T021541_", band_names[[p_idx]], ".jp2"))
  
  rast_l = lapply(imgnames, function(x) {
    # print(x)
    terra::project(rast(x), y = dummy_10m_r)
  })
  
  msc = do.call(mosaic, rast_l) # hangs
  names(msc) = band_names_plus2[[p_idx]] 
  
  
  return(msc)
}


# 
# s2_dt = values(s2_l[[2]]) %>% data.table
# Only takes the level 2 product (four original bands)
# S1 VV and VH
sentinel_rast_reduced = rast(list(Height_DSM_10m_r, s2_l[[2]][[c(2:5)]], s1_vh_rast_kr, s1_vv_rast_kr))

names(sentinel_rast_reduced)[6:7] = c("VH", "VV")

writeRaster(sentinel_rast_reduced, "sentinel_rast_reduced_20230909.tif")

### 

sentinel_rast_reduced_LL = project(sentinel_rast_reduced, proj4_LL)

plot(sentinel_rast_reduced_LL[[-1]], nc=2)





# Read GIS 건물통합정보

# path_BuildingSHP = paste0(path_shareddata, "Raw data_backup/GIS건물통합정보월간/Seoul/AL_11_D010_20230615/AL_11_D010_20230615_UTF8.shp")
path_BuildingSHP_all = paste0(path_shareddata, "MART/AL_11_D010_20230615_UTF8_cleaned_joined.gpkg")

buildingSHP_all = read_sf(path_BuildingSHP_all)



buildingSHP_all = st_transform(buildingSHP_all,crs = st_crs(s2_rast_reduced))


n_chunks = 20
idxs_l = parallel::splitIndices(nrow(buildingSHP_all), n_chunks)


# 416.689 sec
system.time({
  Sentinel_extract_l = foreach(i = seq_along(idxs_l)) %do% {
    print(i)
    terra::extract(sentinel_rast_reduced, buildingSHP_all[idxs_l[[i]],1], fun = "mean", method= "simple", ID= F )
    
  }})

# stopCluster(cl)

Sentinel_m = do.call(rbind, Sentinel_extract_l)
str(Sentinel_m)

buildingSHP_S1and2 = cbind(buildingSHP_all, Sentinel_m)


# s2_sf_points = terra::as.points(rast(list(DSM_10m_r, s2_rast_reduced))) %>% st_as_sf


write_sf(buildingSHP_S1and2, paste0(path_out, "Sentinel1and2_Seoul.gpkg"))


# table(buildingSHP_S1and2$A0 %>% is.na)
# table(buildingSHP_S1and2$A7)

# buildingSHP_S1and2[1,]


selected_cols = c("Building_PK", paste0("A", c(10, 12:15, 17:18)), "X8", "X43", "X44", "DSM_Seoul", "B02_10m", "B03_10m", "B04_10m", "B08_10m", "VH", "VV", "geom")



# X8 법정동 코드
seoul_idx= which(stringr::str_starts(buildingSHP_S1and2$X8, "11"))

buildingSHP_S12_pts = buildingSHP_S1and2[seoul_idx, selected_cols]
buildingSHP_S12_pts$geom =  sf::st_centroid(buildingSHP_S12_pts$geom) 

buildingSHP_S12_pts = buildingSHP_S12_pts[!is.na(buildingSHP_S12_pts$DSM_Seoul), ] 
nrow(buildingSHP_S12_pts)

# table(buildingSHP_S12_pts$X8) %>% sort # SGG


buildingSHP_S12_pts$A10 = factor(buildingSHP_S12_pts$A10)

# one-hot encoding of LUI
Structure_onehot_tmp <- mltools::one_hot(as.data.table(buildingSHP_S12_pts$A10))
colnames(Structure_onehot_tmp) = paste0("St_", levels(buildingSHP_S12_pts$A10 ))

buildingSHP_S12_pts$A10 = NULL
buildingSHP_S12_pts_final = cbind(buildingSHP_S12_pts, Structure_onehot_tmp )


# write_sf(buildingSHP_S2_pts, paste0(path_out, "Sentinel2_Seoul_Pts.gpkg"))

buildingSHP_S12_pts_final_LL=  sf::st_transform(buildingSHP_S12_pts_final, crs = proj4_LL)
write_sf(buildingSHP_S12_pts_final_LL, paste0(path_out, "Sentinel1and2_Seoul_Pts_LL.gpkg"))

sgg_v = c("11110", "11140", "11410") # JR, JG, SDM (법정동 기준) 

buildingSHP_S12_pts_final_Jongro_LL = buildingSHP_S12_pts_final_LL[buildingSHP_S12_pts_final_LL$X8 %in% sgg_v, ]
nrow(buildingSHP_S12_pts_final_Jongro_LL)


write_sf(buildingSHP_S12_pts_final_Jongro_LL, paste0(path_out, "Sentinel1and2_Seoul_Pts_Center_LL.gpkg"))


# table(buildingSHP_S12_pts_final$St_21 == 1)



# gjson_name_tmp = paste0(path_out, "/GeoJSON/Sentinel2_Seoul_Pts_LL.geojson")
#  
# buildingSHP_S2_pts_LL_geojs <- sf_geojson(buildingSHP_S2_pts_LL, atomise = F, simplify=F, factors_as_string = T)
# writeLines(buildingSHP_S2_pts_LL_geojs, con = gjson_name_tmp)
# 





# 1C 10 m (Band 2, 3, 4, 8, TCI), 20 m (Band 5, 6, 7, 8A, 11, 12) and 60 m (Band 1, 9, 10)
# 2A 10 m (7 bands), 20 m (12 bands), 60 m (14 bands)






