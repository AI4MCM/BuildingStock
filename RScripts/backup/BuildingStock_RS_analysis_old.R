library(dplyr)
library(foreach)
library(parallel)
library(terra)
library(geojsonsf)
library(data.table)
library(sf)


library(ggplot2)
library(viridis)
library(ggpointdensity)


### directories/ file paths ----------------------------------------------------

wd = "~/Dropbox/Sustainable AI/Analysis/"
path_out = "~/Dropbox/Sustainable AI/Analysis/Output/"

# The input file geodatabase
path_data = paste0("~/Dropbox/Sustainable AI/Data/")
path_shareddata = paste0("~/DATA_SHARED/")

path_images = "~/DATA_SHARED/" 


buildingSHP_S1and2 = read_sf(paste0(path_out, "Sentinel1and2_Seoul.gpkg"))
head(buildingSHP_S1and2)
table(buildingSHP_S1and2$X34) %>% sort(T)

table(buildingSHP_S1and2$X39) %>% sort(T)
table(buildingSHP_S1and2$X35) %>% sort(F)
table(buildingSHP_S1and2$X36) %>% sort(T)

# 총연면적
quantile(buildingSHP_S1and2$X29, na.rm=T)

# Purpose
# buildingSHP_S12_pts_final_Center_LL = read_sf(paste0(path_out, "Sentinel1and2_Seoul_Pts_Center_LL.gpkg"))
jongro_idx = which((buildingSHP_S1and2$X8 == 11110) & (buildingSHP_S1and2$X43 > 0))

buildingSHP_S1and2_Jongro = buildingSHP_S1and2[jongro_idx,]
nrow(buildingSHP_S1and2_Jongro)

t1 = table(buildingSHP_S1and2_Jongro$X34, buildingSHP_S1and2_Jongro$X35) %>% colSums()
pie(t1 / sum(t1) )


# Year
const_year = (as.numeric(substr(buildingSHP_S1and2$X60, 1,4)))
const_year = const_year[const_year<2024]
const_year = const_year[const_year>1800]

const_year = const_year[!is.na(const_year)]
summary(const_year)
par(mfrow=c(1,1))
hist(const_year, n=1000, main = "Year of construction")





buildingSHP_pred_pts_final_Jongro_LL = read_sf(paste0(path_out, "Model_with floor/GWGCN_X43_pred_Final2.gpkg"))
buildingSHP_pred_pts_final_Jongro = st_transform(buildingSHP_pred_pts_final_Jongro_LL, crs = st_crs(buildingSHP_S1and2_Jongro))


buildingSHP_pred_pts_final_nofloor_Jongro_LL = read_sf(paste0(path_out, "Model_without floor/GWGCN_X43_pred.gpkg"))
buildingSHP_pred_pts_final_nofloor_Jongro = st_transform(buildingSHP_pred_pts_final_nofloor_Jongro_LL, crs = st_crs(buildingSHP_S1and2_Jongro))

# Only sentinel data
buildingSHP_pred_pts_final_onlySentinel_Jongro_LL = read_sf(paste0(path_out, "Model_S2only/GWGCN_X43_pred.gpkg"))
buildingSHP_pred_pts_final_onlySentinel_Jongro = st_transform(buildingSHP_pred_pts_final_onlySentinel_Jongro_LL, crs = st_crs(buildingSHP_S1and2_Jongro))

# Only MART data
buildingSHP_pred_pts_final_onlyMART_Jongro_LL = read_sf(paste0(path_out, "Model without Satellite/GWGCN_X43_pred.gpkg"))
buildingSHP_pred_pts_final_onlyMART_Jongro = st_transform(buildingSHP_pred_pts_final_onlyMART_Jongro_LL, crs = st_crs(buildingSHP_S1and2_Jongro))




buildingSHP_S1and2_Jongro_joined = sf::st_join(buildingSHP_S1and2_Jongro,buildingSHP_pred_pts_final_Jongro, join = st_intersects )

summary(buildingSHP_S1and2_Jongro_joined$error)


write_sf(buildingSHP_S1and2_Jongro_joined, paste0(path_out, "Sentinel1and2_Jongro_Pred_Error.gpkg"))


xy = data.table(buildingSHP_S1and2_Jongro_joined)
xy$geom = NULL
summary(xy$error)



buildingSHP_S1and2_Jongro_nofloor_joined = sf::st_join(buildingSHP_S1and2_Jongro,buildingSHP_pred_pts_final_nofloor_Jongro, join = st_intersects )

xy_nofloor = data.table(buildingSHP_S1and2_Jongro_nofloor_joined)
xy_nofloor$geom = NULL


buildingSHP_S1and2_Jongro_onlySentinel_joined = sf::st_join(buildingSHP_S1and2_Jongro,buildingSHP_pred_pts_final_onlySentinel_Jongro, join = st_intersects )

xy_sentinel = data.table(buildingSHP_S1and2_Jongro_onlySentinel_joined)
xy_sentinel$geom = NULL


buildingSHP_S1and2_Jongro_onlyMART_joined = sf::st_join(buildingSHP_S1and2_Jongro,buildingSHP_pred_pts_final_onlyMART_Jongro, join = st_intersects )

xy_mart = data.table(buildingSHP_S1and2_Jongro_onlyMART_joined)
xy_mart$geom = NULL



height_img = rast(paste0(path_shareddata, "/S-MAP/Height_DSM_Seoul.tif"))
height_10m_img = aggregate(height_img, 10, mean)

### Bowen's data
path_bhenet = paste0(path_shareddata, "SEOUL BH mapping by BHE-net/")
bhenet_files = list.files(path_bhenet, full.names = T, pattern = "tif")
bhenet_rast_l = lapply(bhenet_files, rast)
bhenet_rast = do.call(mosaic, bhenet_rast_l)

writeRaster(bhenet_rast, paste0(path_out, "BHE-net_height.tif"))

bhenet_height = project(bhenet_rast, height_10m_img)

writeRaster(bhenet_height, paste0(path_out, "BHE-net_height_Seoul.tif"), overwrite=T)


### SHAFTS
path_shafts100m = paste0("../SHAFTS/DL_run/Infer_test/Seoul/100m/Seoul_height_senet_MTL.tif")
shafts100_rast = rast(path_shafts100m)
shafts100_height = project(shafts100_rast, height_10m_img)


## Join MART and BHENET data

BHE_Height_dt = terra::extract(bhenet_height, buildingSHP_S1and2_Jongro_onlyMART_joined, fun = mean)
SHFT_Height_dt = terra::extract(shafts100_height, buildingSHP_S1and2_Jongro_onlyMART_joined, fun = mean)


xy_mart$BHE_HEIGHT = BHE_Height_dt$korea_0
xy_mart$BHE_HEIGHT[xy_mart$BHE_HEIGHT<0] = 0 

xy_mart$SHFT_HEIGHT = SHFT_Height_dt$Seoul_height_senet_MTL
xy_mart$SHFT_HEIGHT[xy_mart$SHFT_HEIGHT<0] = 0 

# png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_pairplot_withfloor_Final2.png"), width = 1200, height = 800)
plot(xy$observation, xy$pred, asp=1, pch=15, cex=0.3, col="red")
abline(a=0, b=1)
# dev.off()

plot(xy_mart$observation, xy_mart$BHE_HEIGHT, asp=1, pch=15, cex=0.3, col="red")
abline(a=0, b=1)

plot(xy_mart$observation, xy_mart$SHFT_HEIGHT, asp=1, pch=15, cex=0.3, col="red")
abline(a=0, b=1)


png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_densityplot_withfloor_Final2_.png"), width = 1800, height = 1400, pointsize = 40, res = 300)

ggplot(data = xy, mapping = aes(x = observation, y = pred)) +
  # geom_pointdensity() +
  #  scale_colour_hue() + 
  coord_cartesian(xlim = c(0, 38), ylim = c(0, 38)) +
  
  geom_bin2d(bins = 30) +
  scale_fill_viridis_c()

dev.off()

png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_densityplot_withoutfloor_Final.png"), width = 1800, height = 1400, pointsize = 40, res = 300)

ggplot(data = xy_nofloor, mapping = aes(x = observation, y = pred)) +
  # geom_pointdensity() +
  #  scale_colour_hue() +
  coord_cartesian(xlim = c(0, 38), ylim = c(0, 38)) +
  
  geom_bin2d(bins = 30) +
  scale_fill_viridis_c()
dev.off()

png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_densityplot_OnlySentinel.png"), width = 1800, height = 1400, pointsize = 40, res = 300)

ggplot(data = xy_sentinel, mapping = aes(x = observation, y = pred)) +
  # geom_pointdensity() +
  #  scale_colour_hue() + 
  coord_cartesian(xlim = c(0, 38), ylim = c(0, 38)) +
  
  geom_bin2d(bins = 30) +
  scale_fill_viridis_c()

dev.off()


png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_densityplot_OnlyMART.png"), width = 1800, height = 1400, pointsize = 40, res = 300)

ggplot(data = xy_mart, mapping = aes(x = observation, y = pred)) +
  # geom_pointdensity() +
  #  scale_colour_hue() + 
  coord_cartesian(xlim = c(0, 38), ylim = c(0, 38)) +
  
  geom_bin2d(bins = 30) +
  scale_fill_viridis_c()

dev.off()


png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_densityplot_OnlyBHENET.png"), width = 1800, height = 1400, pointsize = 40, res = 300)

ggplot(data = xy_mart, mapping = aes(x = observation, y = BHE_HEIGHT)) +
  # geom_pointdensity() +
  #  scale_colour_hue() + 
  coord_cartesian(xlim = c(0, 38), ylim = c(0, 38)) +
  
  geom_bin2d(bins = 30) +
  scale_fill_viridis_c()

dev.off()

png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_densityplot_OnlySHAFTS.png"), width = 1800, height = 1400, pointsize = 40, res = 300)

ggplot(data = xy_mart, mapping = aes(x = observation, y = SHFT_HEIGHT)) +
  # geom_pointdensity() +
  #  scale_colour_hue() + 
  coord_cartesian(xlim = c(0, 38), ylim = c(0, 38)) +
  
  geom_bin2d(bins = 30) +
  scale_fill_viridis_c()

dev.off()



RMSE <- function(x, y) { 
  (x-y)^2 %>% mean(na.rm=T) %>% sqrt
}


summary(xy$observation )

RMSE(xy$observation, xy$pred)
RMSE(xy_nofloor$observation, xy_nofloor$pred)
RMSE(xy_sentinel$observation, xy_sentinel$pred)
RMSE(xy_mart$observation, xy_mart$pred)
RMSE(xy_mart$observation, xy_mart$BHE_HEIGHT)
RMSE(xy_mart$observation, xy_mart$SHFT_HEIGHT)

RMSE(xy$DSM_Seoul, xy$pred)
RMSE(xy_nofloor$DSM_Seoul, xy_nofloor$pred)
RMSE(xy_sentinel$DSM_Seoul, xy_sentinel$pred)
RMSE(xy_mart$DSM_Seoul, xy_mart$pred)
RMSE(xy_mart$DSM_Seoul, xy_mart$pred)


# 
# plot(xy$observation, xy$pred, asp=1, pch=15, cex=0.1, col=xy$A10)
# 
# 
# points(xy$DSM_Seoul, xy$pred, asp=1, pch=15, cex=0.1, col=xy$A10)



plot(xy$observation, xy$DSM_Seoul, asp=1, pch=15, cex=0.2, col="red", xlim=c(0, 60), ylim=c(0, 60))
points(xy$observation, xy$pred, asp=1, pch=15, cex=0.2, col="blue")
abline(a=0, b=1, lty=1)


strt_v = levels(factor(xy$A10))
table(xy$A10)

png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_pairplot_DSMandModel_BHE.png"), width = 1600, height = 1400, pointsize = 10, res = 300)

par(mfrow=c(1,1))
plot(xy$observation, xy$DSM_Seoul, pch=15, cex=0.3, col="red", xlab = "Observation (m)", ylab = "Height (m)", xlim=c(0, 60), ylim=c(0, 60))
points(xy$observation, xy$pred, asp=1, pch=15, cex=0.3, col="blue")
points(xy$observation, xy_mart$BHE_HEIGHT, asp=1, pch=4, cex=0.7, col="green")
points(xy$observation, xy_mart$SHFT_HEIGHT, asp=1, pch=3, cex=0.7, col="purple")

abline(a=0, b=1, lty=2)



legend("bottomright", legend = c("Pred", "DSM based", "BHE-NET", "SHAFTS (100m)"), col = c(4,2,3,6), pch=c(15,15, 4,3), bty="n")
dev.off()

strt_v = c(11, 12, 21, 31, 42, 51)
strt_names = c("Brick", "Block", "Reinforced concrete", "Steel", "Steel-Reinforced concrete", "Wood")


tb_buildingarea = tapply(xy$X27, xy$A10, FUN = mean, na.rm=T)
# names(tb_buildingarea)
tb_ba_small = tb_buildingarea[as.character(strt_v)]
names(tb_ba_small) = strt_v

tb_name_small = table(xy$A10)[as.character(strt_v)]
names(tb_name_small) = strt_v


png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_pairplot_ByStructure.png"), width = 1600, height = 1200, pointsize = 10, res = 300)


par(mfrow=c(2,3))
for (i in seq_along(strt_v)) { 
  strt = strt_v[i]
  strt_name = strt_names[i]
  xy_tmp = xy[xy$A10 == strt, ]
  plot(xy_tmp$observation, xy_tmp$pred, asp=1, pch=15, cex=0.5, col=i, main = paste0(strt_name, " (n=", tb_name_small[i], ")"), sub = paste0("Avg. area = ", round(tb_ba_small[i],1), " m2"), xlab = "Obs", ylab = "Pred")
}

dev.off()

png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_pairplot_OnlyMART_ByStructure.png"), width = 1600, height = 1200, pointsize = 10, res = 300)


par(mfrow=c(2,3))
for (i in seq_along(strt_v)) { 
  strt = strt_v[i]
  strt_name = strt_names[i]
  xy_tmp = xy_mart[xy$A10 == strt, ]
  plot(xy_tmp$observation, xy_tmp$pred, asp=1, pch=15, cex=0.5, col=i, main = paste0(strt_name, " (n=", tb_name_small[i], ")"), sub = paste0("Avg. area = ", round(tb_ba_small[i],1), " m2"), xlab = "Obs", ylab = "Pred")
}

dev.off()


png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_pairplot_OnlySentinel_ByStructure.png"), width = 1600, height = 1200, pointsize = 10, res = 300)


par(mfrow=c(2,3))
for (i in seq_along(strt_v)) { 
  strt = strt_v[i]
  strt_name = strt_names[i]
  xy_tmp = xy_sentinel[xy$A10 == strt, ]
  plot(xy_tmp$observation, xy_tmp$pred, asp=1, pch=15, cex=0.5, col=i, main = paste0(strt_name, " (n=", tb_name_small[i], ")"), sub = paste0("Avg. area = ", round(tb_ba_small[i],1), " m2"), xlab = "Obs", ylab = "Pred")
}

dev.off()

png( paste0(path_out,"Plots/GWGCN_MART_Height_SEN1and2_pairplot_nofloor_ByStructure.png"), width = 1600, height = 1200, pointsize = 10, res = 300)

par(mfrow=c(2,3))
for (i in seq_along(strt_v)) { 
  strt = strt_v[i]
  strt_name = strt_names[i]
  xy_tmp = xy_nofloor[xy$A10 == strt, ]
  plot(xy_tmp$observation, xy_tmp$pred, asp=1, pch=15, cex=0.5, col=i, main = strt_name, xlab = "Obs", ylab = "Pred")
}

dev.off()



