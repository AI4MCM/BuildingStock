# reproject the DSM based height
library(sf)
library(terra)
library(exactextractr)


library(dplyr)
library(foreach)
library(parallel)
library(terra)
library(data.table)
library(sf)


library(ggplot2)
library(viridis)
# library(ggpointdensity)


### directories/ file paths ----------------------------------------------------

if (Sys.info()["nodename"] %in% c("alanbuntuX570", "MacBook-Pro.fritz.box", "MacBook-Pro-2.fritz.box","MacBook-Pro-4.fritz.box", "Mac-mini.local", "imk-ifu-l2581-3")) { 
  
 

} else {
  wd = "~/Dropbox/Sustainable AI/Analysis/"
  path_out = "~/Dropbox/Sustainable AI/Analysis/Output/"
  
  # The input file geodatabase
  path_data = paste0("~/Dropbox/Sustainable AI/Data/")
  path_shareddata = paste0("~/DATA_SHARED/")
  
  path_images = "~/DATA_SHARED/" 
}


buildingSHP_S1and2 = read_sf(paste0(path_out, "Sentinel1and2_Seoul.gpkg"))

boxplot(buildingSHP_S1and2$X42)

which(buildingSHP_S1and2$X42> 600) # lotte tower 555 m
buildingSHP_S1and2[which(buildingSHP_S1and2$X42> 600),]$X42 = NA

buildingSHP_S1and2_nona = buildingSHP_S1and2[buildingSHP_S1and2$X42!=0,]
buildingSHP_S1and2_nona = buildingSHP_S1and2_nona[!is.na(buildingSHP_S1and2_nona$X42),]





path_dsmheight = "~/DATA_SHARED/S-MAP/Height_DSM_Seoul.tif"
dsmh_1m = rast(path_dsmheight)
dsmh_10m = aggregate(dsmh_1m, 10)

resolution = 10

proj4.UTM52N <- "+proj=utm +zone=52 +datum=WGS84"
proj4.LL = "+proj=longlat +datum=WGS84"

dsmh_10m_utm = terra::project(dsmh_10m, y = proj4.UTM52N)

path_dummy_r = paste0("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_", resolution, "m_dummy.tif")

korea_sido_poly <- read_sf("~/Dropbox/GIS Data/Korea/Admin/ctprvn_20230729/ctprvn.shp")
seoul_poly = korea_sido_poly[korea_sido_poly$CTP_ENG_NM == "Seoul", "geometry"]
st_crs(seoul_poly) = st_crs("EPSG:5179")
seoul_poly$ID = 1
seoul_poly_utm = st_transform(seoul_poly, crs = st_crs(proj4.UTM52N))

seoul_10m_r = rasterize(seoul_poly_utm, dsmh_10m_utm, field = "ID")
seoul_10m_r[seoul_10m_r!=1] = NA

# seoul_1m_r = disagg(seoul_10m_r, 10)
# writeRaster(seoul_1m_r, paste0("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_", 1, "m_dummy.tif"), overwrite=T)

# plot(seoul_10m_r)



### 
dummy_r = seoul_10m_r



buildingSHP_S1and2_utm = st_transform(buildingSHP_S1and2_nona, crs = proj4.UTM52N)

wrong_samples = c("11305-100238764", "11305-100238784", "11740-100225038", "11650-18977", "11290-100256370", "11290-100254947", "11530-100259187", "11530-100233153")

buildingSHP_S1and2_utm_cleaned = buildingSHP_S1and2_utm[!(buildingSHP_S1and2_utm$X0 %in% wrong_samples),]

# building_r = rasterize(buildingSHP_S1and2_utm, dummy_r)
building_height_r = rasterize(buildingSHP_S1and2_utm_cleaned, dummy_r, field = "X42", fun = max, na.rm=T, touches=T)
building_height_r[building_height_r<0] = 0


writeRaster(building_height_r, paste0("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_height_", resolution, "m_new.tif"), overwrite=T)
 
 


building_height_longlat = project(building_height_r, proj4.LL, method = "average")

writeRaster(building_height_longlat, paste0("~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_height_", resolution, "m_LL.tif"), overwrite=T)



# footprint (0-100%)

# calculate fractional cover of footprint to the dummy grid
 



 
 
# too slow
# frac_r = coverage_fraction(dummy_r, buildingSHP_S1and2_utm) # doesn't work
# frac_r
# chunk_size = 1E3
# st_idx = 1 
# ed_idx = st_idx + chunk_size
# a = coverage_fraction(dummy_r, buildingSHP_S1and2_utm[st_idx:ed_idx,], crop=F)
# b = rast(a)
# plot(b)


# Rasterize the polygon (estimated)
frac_r <- terra::rasterize(buildingSHP_S1and2_utm, dummy_r, field = "X42", cover=T )

frac_r[frac_r>1] = 1
frac_r[frac_r<0] = 0

plot(frac_r%>% is.na)
plot(frac_r)

# 
# dummy_sf = st_as_sf(dummy_poly) %>% st_transform(crs = st_crs(proj4.UTM52N))
# dummy_sf$IDX = 1
# 
# 
# ext(building_r)
# ext(shafts_dummy_sf)
# 
# 
# # val_idxs = 147755:147760
# val_idxs = 1:nrow(dummy_sf)
# 
# footprint_frac_l = exact_extract(building_r, dummy_sf[val_idxs, "IDX"], coverage_area=T, progress=T)
# str(footprint_frac_l)
# 
# 
#  
# # dsmf_frac_v = sapply(dsmf_frac_l, FUN = function(x) sum(x$value, na.rm=T))
# 
# footprint_frac_v = sapply(footprint_frac_l, FUN = function(x) {
#   ifelse(all(is.na(x)), NA, sum(x$value, na.rm=T))
#   })
# 
# 
# length(footprint_frac_v)
# summary(footprint_frac_v)
# # length(unlist(footprint_frac_v))
# boxplot(footprint_frac_v)
# # which(dsmf_frac_v >0) %>% min


# d1 = shafts_dummy_sf[val_idxs, "IDX"]
# d2 = crop(dsmf, d1)
# 
# plot(d1, col = NA)
# plot(d2, add=T)
# 
# table(is.na(footprint_frac_v))
# 
# footprint_frac_v2 = footprint_frac_v / st_area(shafts_dummy_sf)
# summary(footprint_frac_v2)
# footprint_frac_v2 = as.numeric(footprint_frac_v2)
# table(footprint_frac_v2>0)
# 
# footprint_frac_v2[footprint_frac_v2>1] = 1 
# boxplot(footprint_frac_v2)
# 
# table(is.na(footprint_frac_v2))
# 
# shafts_footprint = setValues(shafts_dummy, values = footprint_frac_v2)
# plot(shafts_footprint)

writeRaster(frac_r, "~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_footprint_10m.tif", overwrite=T)

frac_r_LL = project(frac_r, y=proj4.LL, method = "bilinear")
writeRaster(frac_r_LL, "~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/Seoul_MART_footprint_10m_LL.tif", overwrite=T)


# ### Masking S1 and S2 input data 
# 
# s1 = rast("../SHAFTS/Seoul/raw_data/Seoul_2021_sentinel_1.tif")
# s2 = rast("../SHAFTS/Seoul/raw_data/Seoul_2021_sentinel_2.tif")
# srtm = rast("../SHAFTS/Seoul/raw_data/Seoul_srtm.tif")
# 
# srtm =  project(srtm, s1, method = "bilinear")
# 
# dsmh_raw_longlat = project(dsmh_raw, s1, method = "bilinear")
# plot(dsmh_raw_longlat)
# mask_r = !is.na(dsmh_raw_longlat)
# mask_r[!mask_r] = NA
# 
# 
# s1_masked = s1 * mask_r
# s2_masked = s2 * mask_r
# srtm_masked = srtm * mask_r
# 
# writeRaster(s1_masked, "../SHAFTS/Seoul/raw_data/Seoul_2021_sentinel_1_masked.tif")
# writeRaster(s2_masked, "../SHAFTS/Seoul/raw_data/Seoul_2021_sentinel_2_masked.tif")
# writeRaster(srtm_masked, "../SHAFTS/Seoul/raw_data/Seoul_srtm_masked.tif")
# 

