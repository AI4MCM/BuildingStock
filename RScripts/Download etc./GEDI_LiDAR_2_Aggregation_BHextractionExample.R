# Official: 
# https://github.com/carlos-alberto-silva/rGEDI
# there's an alternative  
# https://github.com/VangiElia/GEDI4R
# devtools::install_git("https://github.com/carlos-alberto-silva/rGEDI", dependencies = TRUE, force=TRUE)

library(rGEDI)
library(dplyr)
library(sf)
library(terra) 
library(foreach)
library(data.table)
library(stringr)
### directories/ file paths ----------------------------------------------------


wd = "~/Dropbox/Sustainable AI/Analysis/"
path_out = "~/Dropbox/Sustainable AI/Analysis/Output/"

# The input file geodatabase
path_data = paste0("~/Dropbox/Sustainable AI/Data/")
path_shareddata = paste0("~/DATA_SHARED/")

path_images = "~/DATA_SHARED/" 


proj4_LL <- "+proj=longlat +datum=WGS84"
proj4_TM <- "+proj=tmerc +lat_0=38 +lon_0=127 +k=1 +x_0=200000 +y_0=600000 +ellps=GRS80 +units=m +no_defs"# epsg 5186

# Set output dir for downloading the files

GEDI_path= paste0("~/Dropbox/Sustainable AI/Analysis/Output/GEDI") %>% file.path 

GEDI_nominal_years = 2019:2023 # 2019:2023


if (FALSE) { 
  GEDI_fnames = list.files(GEDI_path, pattern = "clipped_Korea\\.gpkg$", full.names = T)
  length(GEDI_fnames)
  
  GEDI_fnames = GEDI_fnames[file.size(GEDI_fnames) > 0] 
  length(GEDI_fnames)
  
  GEDI_snames = basename(GEDI_fnames )
  
  
  
  # https://lpdaac.usgs.gov/data/get-started-data/collection-overview/missions/gedi-overview/
  # GEDI01_B = Product Short Name
  # 2019110 = Julian Date of Acquisition in YYYYDDD
  # 110221 = Hours, Minutes, and Seconds of Acquisition (HHMMSS)
  # O01997 = O = Orbit, 01997 = Orbit Number
  # 03 = Sub-Orbit Granule Number
  # T03335 = T = Track, 033335 = Track Number
  # 02 = Positioning and Pointing Determination System (PPDS) type (00 is predict, 01 rapid, 02 and higher is final)
  # 005 = PGEVersion = SDPS Release Number
  # 01 = Granule Production Version
  # V002 = Version Number
  # .h5 = Data Format
  # 
  # 
  GEDI_datetime= str_extract(string = GEDI_snames, pattern = "(?<=([A-B]\\_))[0-9]*")
  GEDI_datetime %>% unique %>% length
  # 
  GEDI_DOY= substr(GEDI_datetime, 1, 7)
  GEDI_TIME= substr(GEDI_datetime, 8, 15)
  # 
  # # as.Date(37, origin = '2022-1-1')
  # 
  # # JDOY to DATE
  GEDI_DATE = as.Date(as.numeric(substr(GEDI_DOY, 5, 7)), origin = paste0(as.numeric(substr(GEDI_DOY, 1, 4)) -1, "-12-31"))
  
  GEDI_YR = substr(GEDI_datetime, 1, 4)
  GEDI_MONTH = substr(GEDI_DATE, 6,7) %>% as.numeric
  
  GEDI_PROD = "2A"
  GEDI_info = cbind(Year = GEDI_YR, Month = GEDI_MONTH, HHMMSS = GEDI_TIME)
  
  
  GEDI_actual_years = substr(GEDI_snames, 10, 13)
  
  # GEDI_year = 2021
  
  for (GEDI_year in unique(GEDI_actual_years)) {
    
    GEDI_fnames_yr = GEDI_fnames[GEDI_actual_years == GEDI_year]
    GEDI_info_yr = GEDI_info[GEDI_actual_years == GEDI_year, ]
    # g_idx = 1 
    
    GEDI_sf_l = foreach(g_idx = seq_along(GEDI_fnames_yr)) %do% {
      GEDI_fname_tmp = GEDI_fnames_yr[g_idx]
      GEDI_sf_tmp = sf::read_sf(file.path(GEDI_fname_tmp))
      # GEDI_sf_tmp$Year =  GEDI_info_yr[g_idx, "Year"]
      GEDI_sf_tmp$Month =  GEDI_info_yr[g_idx, "Month"]
      GEDI_sf_tmp$HHMMSS =  GEDI_info_yr[g_idx, "HHMMSS"]
      
      # print(nrow(GEDI_sf_tmp))
      
      return(GEDI_sf_tmp)
    }
    
    GEDI_sf_yr = do.call(rbind, GEDI_sf_l)
    nrow(GEDI_sf_yr) %>% print
    
    write_sf(GEDI_sf_yr, paste0(path_out, "GEDI_", GEDI_PROD, "_Korea_", GEDI_year, ".gpkg"))
  }
  
  
  GEDI_2019 = read_sf(paste0(path_GEDI, "GEDI_2A_Korea_2019.gpkg"))
  GEDI_2020 = read_sf(paste0(path_GEDI, "GEDI_2A_Korea_2020.gpkg"))
  GEDI_2021 = read_sf(paste0(path_GEDI, "GEDI_2A_Korea_2021.gpkg"))
  GEDI_2022 = read_sf(paste0(path_GEDI, "GEDI_2A_Korea_2022.gpkg"))
  GEDI_2023 = read_sf(paste0(path_GEDI, "GEDI_2A_Korea_2023.gpkg"))
  
  
  GEDI_cols = c("shot_number", "rh90", "rh95", "rh100")
  GEDI_2019 = cbind(Year = 2019, GEDI_2019[, GEDI_cols])
  GEDI_2020 = cbind(Year = 2020, GEDI_2020[, GEDI_cols])
  GEDI_2021 = cbind(Year = 2021, GEDI_2021[, GEDI_cols])
  GEDI_2022 = cbind(Year = 2022, GEDI_2022[, GEDI_cols])
  GEDI_2023 = cbind(Year = 2023, GEDI_2023[, GEDI_cols])
  
  GEDI_REF_LL = do.call(rbind, list(GEDI_2019, GEDI_2020,  GEDI_2021, GEDI_2022, GEDI_2023))
  
  write_sf(GEDI_REF_LL, paste0(path_out, "GEDI_", GEDI_PROD, "_Korea_REF_LL.gpkg"))
  
}

 

r_idx = 1



### QC 
# summary(GEDI_sf_all$sensitivity) # >= 0.9 
# summary(GEDI_sf_all$quality_flag) # 1
# summary(GEDI_sf_all$degrade_flag) # 0 





GEDI_TM = st_transform(GEDI_sf_all, crs = proj4_TM)








if (FALSE) { 
  s_map_index_dimension = read_sf("~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208)_dimensions.gpkg")
  s_map_index = read_sf("~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208).shp")
  # s_map_index$SMAP_H = s_map_index_dimension$SMAP_H
  s_map_index_valid = st_make_valid(s_map_index_dimension)
  valid_v = st_is_valid(s_map_index_valid)
  print(table(valid_v))
  
  s_map_index_valid$SMAP_H = s_map_index_dimension$SMAP_H
  s_map_index_valid$SMAP_D = s_map_index_dimension$SMAP_D
  s_map_index_valid$SMAP_W = s_map_index_dimension$SMAP_W
  
  write_sf(s_map_index_valid, "~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208)_dimensions_v3valid.gpkg")
  
  
  # valid_v = st_is_valid(s_map_index_valid)
  # print(table(valid_v))
  # 
  # while (all(valid_v)) { 
  #   print(table(valid_v))
  #   s_map_index_dimension = s_map_index_dimension[valid_v,]
  #   # s_map_index_dimension = st_make_valid(s_map_index_dimension)
  #   valid_v = st_is_valid(s_map_index_dimension)
  #   
  # }
  # 
  # print(table(valid_v))
}


s_map_index_dimension = read_sf("~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208)_dimensions_v3valid.gpkg")


s_map_index_dimension = st_transform(s_map_index_dimension, proj4_TM)

## 
# valid_v = st_is_valid(s_map_index_dimension) # doesnt work on Linux
# table(valid_v)
# stopifnot(all(valid_v))




GEDI_SMAP_covered = st_covered_by(GEDI_TM[,], s_map_index_dimension, prepared = F, sparse = T)

# use only shots hit one building
GEDI_SMAP_covered_v = sapply(GEDI_SMAP_covered, FUN = function(x) ifelse((length(x)!=1), NA, no = x))
# GEDI_SMAP_covered_v

unique(GEDI_SMAP_covered_v) %>% length
table(is.na(GEDI_SMAP_covered_v))


GEDI_SMAP_overlap = GEDI_TM[!is.na(GEDI_SMAP_covered_v),]
nrow(GEDI_SMAP_overlap)

### use 12.5 m buffer
GEDI_SMAP_12.5m = st_buffer(GEDI_SMAP_overlap, dist = 12.5)[,"shot_number"]
GEDI_SMAP_12.5m


# calculate intersected area
GEDI_SMAP_12.5m_clip = st_intersection(GEDI_SMAP_12.5m, s_map_index_dimension[,], prepared = F, sparse = T)
GEDI_SMAP_12.5m_clip_area = st_area(GEDI_SMAP_12.5m_clip) %>% as.numeric
summary(GEDI_SMAP_12.5m_clip_area)
GEDI_SMAP_12.5m_clip$OverlappedArea = GEDI_SMAP_12.5m_clip_area

# use 10~90% overlapped polygons
GEDI_SMAP_12.5m_clip_selected = GEDI_SMAP_12.5m_clip[(GEDI_SMAP_12.5m_clip_area < 0.9* max(GEDI_SMAP_12.5m_clip_area)) & (GEDI_SMAP_12.5m_clip_area >= 0.1 * max(GEDI_SMAP_12.5m_clip_area)), ]

# multiple overlaps exist
length(unique(GEDI_SMAP_12.5m_clip_selected$shot_number))

GEDI_valid_shotnumber = unique(GEDI_SMAP_12.5m_clip_selected$shot_number)

GEDI_SMAP_Final_sf = GEDI_TM[GEDI_TM$shot_number %in% GEDI_valid_shotnumber,]
nrow(GEDI_SMAP_Final_sf)
GEDI_SMAP_Final = GEDI_SMAP_Final_sf
GEDI_SMAP_Final$geom = NULL

# join SMAP and GEDI data
GEDI_SMAP_covered_new = st_covered_by(GEDI_SMAP_Final_sf[,], s_map_index_dimension, prepared = F, sparse = T)
GEDI_SMAP_covered_new_v = sapply(GEDI_SMAP_covered_new, FUN = function(x) ifelse((length(x)!=1), NA, no = x))


# # average when multple GEDI points 
GEDI_SMAP_RH95_final = by(GEDI_SMAP_Final[, c("rh90", "rh95", "rh100")], INDICES = GEDI_SMAP_covered_new_v, FUN = colMeans)
GEDI_SMAP_RH95_final = do.call(rbind, GEDI_SMAP_RH95_final)

GEDI_SMAP_RH95_final_dt = data.table(cbind(SMAP_A1 = rownames(GEDI_SMAP_RH95_final), GEDI_SMAP_RH95_final))
colnames(GEDI_SMAP_RH95_final_dt)

s_map_index_dimension$GEDI_RH95 = s_map_index_dimension$GEDI_RH90 = s_map_index_dimension$GEDI_RH100 = NA
s_map_index_dimension[GEDI_SMAP_RH95_final_dt$SMAP_A1,]$GEDI_RH90 = GEDI_SMAP_RH95_final_dt$rh90
s_map_index_dimension[GEDI_SMAP_RH95_final_dt$SMAP_A1,]$GEDI_RH95 = GEDI_SMAP_RH95_final_dt$rh95
s_map_index_dimension[GEDI_SMAP_RH95_final_dt$SMAP_A1,]$GEDI_RH100 = GEDI_SMAP_RH95_final_dt$rh100







## READ building polygons

buildingSHP_S1and2 = read_sf(paste0(path_out, "Sentinel1and2_Seoul.gpkg"))


# buildingSHP_S1and2

# buildingSHP_S1and2$A1 %>% is.na %>% table
# buildingSHP_S1and2_overlap = buildingSHP_S1and2[buildingSHP_S1and2$A1 == "1982202899994447446700000000",]
# buildingSHP_S1and2_overlap = buildingSHP_S1and2_overlap[!is.na(buildingSHP_S1and2_overlap$A1),]
# 
# buildingSHP_S1and2_overlap
# GEDI_sf_TM = GEDI_sf_TM[,"rh95"]


buildingSHP_S1and2 = st_transform(buildingSHP_S1and2, crs = proj4_TM)

GEDI_MART = st_covered_by(GEDI_TM[,], buildingSHP_S1and2, prepared = F, sparse = T)
# str(GEDI_MART)


# use only shots hit one building
GEDI_MART_v = sapply(GEDI_MART, FUN = function(x) ifelse((length(x)!=1), NA, no = x))
GEDI_MART_v

unique(GEDI_MART_v) %>% length
table(is.na(GEDI_MART_v))


GEDI_MART_overlap = GEDI_TM[!is.na(GEDI_MART_v),]
nrow(GEDI_MART_overlap)

### use 12.5 m buffer
GEDI_MART_12.5m = st_buffer(GEDI_MART_overlap, dist = 12.5)[,"shot_number"]
GEDI_MART_12.5m


# calculate intersected area
GEDI_MART_12.5m_clip = st_intersection(GEDI_MART_12.5m, buildingSHP_S1and2[,], prepared = F, sparse = T)
GEDI_MART_12.5m_clip_area = st_area(GEDI_MART_12.5m_clip) %>% as.numeric
summary(GEDI_MART_12.5m_clip_area)
GEDI_MART_12.5m_clip$OverlappedArea = GEDI_MART_12.5m_clip_area

# use 10~90% overlapped polygons
GEDI_MART_12.5m_clip_selected = GEDI_MART_12.5m_clip[(GEDI_MART_12.5m_clip_area < 0.9* max(GEDI_MART_12.5m_clip_area)) & (GEDI_MART_12.5m_clip_area >= 0.1 * max(GEDI_MART_12.5m_clip_area)), ]

# multiple overlaps exist
length(unique(GEDI_MART_12.5m_clip_selected$shot_number))

GEDI_valid_shotnumber = unique(GEDI_MART_12.5m_clip_selected$shot_number)

GEDI_MART_Final_sf = GEDI_TM[GEDI_TM$shot_number %in% GEDI_valid_shotnumber,]
nrow(GEDI_MART_Final_sf)
GEDI_MART_Final = GEDI_MART_Final_sf
GEDI_MART_Final$geom = NULL

# join MART and GEDI data
GEDI_MART_covered = st_covered_by(GEDI_MART_Final_sf[,], buildingSHP_S1and2, prepared = F, sparse = T)
GEDI_MART_covered_v = sapply(GEDI_MART_covered, FUN = function(x) ifelse((length(x)!=1), NA, no = x))
# 
# GEDI_MART_IDX = GEDI_MART_covered_v[!is.na(GEDI_MART_covered_v)]
# GEDI_MART_dt = data.table(MART_A1 = GEDI_MART_IDX, RH95 = GEDI_MART_Final_sf[!is.na(GEDI_MART_IDX),])


# # average when multple GEDI points 
GEDI_MART_RH95_final = by(GEDI_MART_Final[, c("rh90", "rh95", "rh100")], INDICES = GEDI_MART_covered_v, FUN = colMeans)
GEDI_MART_RH95_final = do.call(rbind, GEDI_MART_RH95_final)

GEDI_MART_RH95_final_dt = data.table(cbind(MART_A1 = rownames(GEDI_MART_RH95_final), GEDI_MART_RH95_final))
colnames(GEDI_MART_RH95_final_dt)

buildingSHP_S1and2$GEDI_RH95 = buildingSHP_S1and2$GEDI_RH90 = buildingSHP_S1and2$GEDI_RH100 = NA
buildingSHP_S1and2[GEDI_MART_RH95_final_dt$MART_A1,]$GEDI_RH90 = GEDI_MART_RH95_final_dt$rh90
buildingSHP_S1and2[GEDI_MART_RH95_final_dt$MART_A1,]$GEDI_RH95 = GEDI_MART_RH95_final_dt$rh95
buildingSHP_S1and2[GEDI_MART_RH95_final_dt$MART_A1,]$GEDI_RH100 = GEDI_MART_RH95_final_dt$rh100





write_sf(buildingSHP_S1and2, paste0(path_out, "Sentinel1and2_Seoul_withGEDI.gpkg"))
write_sf(s_map_index_dimension, paste0(path_out, "2022VS_3DModelINDEX_withGEDI.gpkg"))


### spatially join two sf objects

buildingSHP_S1and2_smap = st_join(buildingSHP_S1and2,  s_map_index_dimension)

plot(buildingSHP_S1and2_smap$X42, buildingSHP_S1and2_smap$SMAP_H, xlim=c(0, 500))
abline(a=0, b=1)

cor(buildingSHP_S1and2_smap$X42, buildingSHP_S1and2_smap$SMAP_H)






par(mfrow=c(1,1))
plot(buildingSHP_S1and2$GEDI_RH90, x=buildingSHP_S1and2$X42, xlim=c(0, 200), col = "yellow", pch=15, cex=0.3)
abline(a=0, b=1)
points(buildingSHP_S1and2$GEDI_RH95, x=buildingSHP_S1and2$X42, col = "green", pch=15, cex=0.3)
points(buildingSHP_S1and2$GEDI_RH100, x=buildingSHP_S1and2$X42, col = "darkgreen", pch=15, cex=0.3)

points(buildingSHP_S1and2$GEDI_RH95, buildingSHP_S1and2$DSM_Seoul, col = "red")

par(mfrow=c(1,1))
plot(buildingSHP_S1and2$GEDI_RH90, buildingSHP_S1and2$X42, ylim=c(0, 200), col = "yellow", pch=15, cex=0.3)
abline(a=0, b=1)
points(buildingSHP_S1and2$GEDI_RH95, buildingSHP_S1and2$X42, col = "green", pch=15, cex=0.3)
points(buildingSHP_S1and2$GEDI_RH100, buildingSHP_S1and2$X42, col = "darkgreen", pch=15, cex=0.3)








par(mfrow=c(1,1))
plot(buildingSHP_S1and2$GEDI_RH95, buildingSHP_S1and2$X42, ylim=c(0, 200), col = "red", pch=15, cex=0.5, xlab = "BH GEDI RH 95 (m)")
abline(a=0, b=1, lwd=1)
points(s_map_index_dimension$GEDI_RH95, s_map_index_dimension$SMAP_H, col = "darkgreen", pch=15, cex=0.5)
points(buildingSHP_S1and2$GEDI_RH95, buildingSHP_S1and2$DSM_Seoul, col = "green", pch=16, cex=0.5)
legend("bottomright", legend = c("S-MAP", "MART", "DSM-based"), col= c("darkgreen", "red", "green"), pch=20) # , pch = c(15, 5, 16), cex=0.3)







plot(buildingSHP_S1and2$GEDI_RH90, buildingSHP_S1and2$X42, ylim=c(0, 200), col = "red", pch=15, cex=0.1, xlab = "BH GEDI RH 90 (m)")
abline(a=0, b=1, lwd=0.1)
points(s_map_index_dimension$GEDI_RH90, s_map_index_dimension$SMAP_H, col = "darkgreen", pch=15, cex=0.1)
points(buildingSHP_S1and2$GEDI_RH90, buildingSHP_S1and2$DSM_Seoul, col = "green", pch=15, cex=0.1)




plot(buildingSHP_S1and2$GEDI_RH95, x=buildingSHP_S1and2$X42, xlim=c(0, 200), col = "green", pch=15, cex=0.3, xlab = "BH (m)")
points(s_map_index_dimension$GEDI_RH95, s_map_index_dimension$SMAP_H, col = "darkgreen", pch=15, cex=0.3)

abline(a=0, b=1)
plot(buildingSHP_S1and2$GEDI_RH100, x=buildingSHP_S1and2$X42, xlim=c(0, 200), col = "darkgreen", pch=15, cex=0.3, xlab = "BH (m)")
abline(a=0, b=1)





# par(mfrow=c(1,3))
plot(s_map_index_dimension$GEDI_RH90, x=s_map_index_dimension$SMAP_H, xlim=c(0, 200), col = "yellow", pch=15, cex=0.3, xlab = "BH (m)")
abline(a=0, b=1)
plot(s_map_index_dimension$GEDI_RH95, x=s_map_index_dimension$SMAP_H, xlim=c(0, 200), col = "green", pch=15, cex=0.3, xlab = "BH (m)")
abline(a=0, b=1)
plot(s_map_index_dimension$GEDI_RH100, x=s_map_index_dimension$SMAP_H, xlim=c(0, 200), col = "darkgreen", pch=15, cex=0.3, xlab = "BH (m)")
abline(a=0, b=1)





















# 
# 
# 
# 
# GEDI_sf_SMAP = st_covered_by(GEDI_sf_TM[,], s_map_index_dimension[, "ID"], prepared = F, sparse = T)
# str(GEDI_sf_MART)
# 
# GEDI_sf_SMAP_v = sapply(GEDI_sf_SMAP, FUN = function(x) ifelse((length(x)!=1), NA, no = x))
# GEDI_sf_SMAP_v
# 
# unique(GEDI_sf_SMAP_v) %>% length
# table(is.na(GEDI_sf_SMAP_v))
# 
# 
# GEDI_sf_SMAP_IDX = GEDI_sf_SMAP_v[!is.na(GEDI_sf_SMAP_v)]
# GEDI_sf_SMAP_RH95_dt = data.table(SMAP_ID = GEDI_sf_SMAP_IDX, RH95 = GEDI_sf_TM[!is.na(GEDI_sf_SMAP_v),]$rh95)
# 
# # average when multple GEDI points 
# GEDI_sf_SMAP_RH95_final = tapply(GEDI_sf_SMAP_RH95_dt$RH95, INDEX = GEDI_sf_SMAP_RH95_dt$SMAP_ID, FUN = mean)
# 
# GEDI_sf_SMAP_RH95_final_dt = data.table(SMAP_ID = names(GEDI_sf_SMAP_RH95_final), RH95 = as.numeric(GEDI_sf_SMAP_RH95_final))
# 
# s_map_index_dimension$GEDI_RH95 = NA
# s_map_index_dimension[GEDI_sf_SMAP_RH95_final_dt$SMAP_ID,]$GEDI_RH95 = GEDI_sf_SMAP_RH95_final_dt$RH95
# 
# 
# plot(s_map_index_dimension$GEDI_RH95, s_map_index_dimension$SMAP_H, ylim=c(0, 100), ylab = "Building height (m)", pch=15, cex=0.3, xlab = "LiDAR measured Building height (m)")
# points(buildingSHP_S1and2$GEDI_RH95, buildingSHP_S1and2$DSM_Seoul, col = "red", pch=5, cex=0.3)
# points(buildingSHP_S1and2$GEDI_RH95, buildingSHP_S1and2$X42, col = "blue", cex=0.3, pch=20)
# abline(a=0, b=1, lty=2) 
# legend("bottomright", legend = c("S-MAP", "MART", "DSM-based"), col= c("black", "blue", "red"), pch = c(15, 5, 16))
# 




