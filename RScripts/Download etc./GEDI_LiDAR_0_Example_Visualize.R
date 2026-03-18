# Official: 
# https://github.com/carlos-alberto-silva/rGEDI
# there's an alternative  
# https://github.com/VangiElia/GEDI4R
# devtools::install_git("https://github.com/carlos-alberto-silva/rGEDI", dependencies = TRUE, force=TRUE)

library(rGEDI)
library(dplyr)
library(sf)
library(terra)
library(leaflet)
library(leafsync)


proj4_LL <- "+proj=longlat +datum=WGS84"


# Study area boundary box coordinates
# ul_lat<- 43
# lr_lat<- 33
# ul_lon<- 124
# lr_lon<- 132

# Seoul
# ul_lat <- 37.8
# lr_lat <- 37.4
# ul_lon <- 126.7
# lr_lon <- 127.3

# name = "Korea"
ul_lon = 124.6
lr_lat = 33.1
lr_lon = 132
ul_lat = 38.7


# Study area boundary box
ymin = lr_lat
ymax = ul_lat
xmin = ul_lon 
xmax = lr_lon


# Specifying the date range
daterange=c("2019-01-01","2024-12-31")


path_images = "~/DATA_SHARED/" 


# gLevel1B

# Set output dir for downloading the files
home = path.expand("~")

GEDI_outdir= paste0(home, "/Dropbox/Sustainable AI/Analysis/Output/GEDI") %>% file.path # use a full-path 
if(!dir.exists(GEDI_outdir)) { 
  dir.create(GEDI_outdir, recursive = T)
}


GEDI_path = paste0("/media/seo-b/EXT10TB/SusAI/GEDI/") %>% file.path # use full-path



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
GEDI_fnames = list.files(GEDI_path, "\\.h5$")

library(stringr)

GEDI_datetime= str_extract(string = GEDI_fnames, pattern = "(?<=([A-B]\\_))[0-9]*")
GEDI_datetime %>% unique %>% length
length(GEDI_datetime) / 3

GEDI_DOY= substr(GEDI_datetime, 1, 7)
GEDI_TIME= substr(GEDI_datetime, 8, 15)

# as.Date(37, origin = '2022-1-1')

# JDOY to DATE
GEDI_DATE = as.Date(as.numeric(substr(GEDI_DOY, 5, 7)), origin = paste0(as.numeric(substr(GEDI_DOY, 1, 4)) -1, "-12-31"))


# GEDI_idx = GEDI_datetime[1]

for(GEDI_idx in GEDI_datetime ) { 
  
  GEDI_fname_tmp = GEDI_fnames[str_detect(GEDI_fnames, GEDI_idx)]
  if (length(GEDI_fname_tmp) < 3) { 
    stop("GEDI_fname_tmp")
  }
  
  g1b_tmp = GEDI_fname_tmp[str_detect(GEDI_fname_tmp, "01\\_B")]
  g2a_tmp = GEDI_fname_tmp[str_detect(GEDI_fname_tmp, "02\\_A")]
  # g2b_tmp = GEDI_fname_tmp[str_detect(GEDI_fname_tmp, "02\\_B")]
  
  
  #Read GEDI Level1B data (Geolocated Waveforms)
  gedilevel1b<-readLevel1B(level1Bpath = file.path(GEDI_path,g1b_tmp))
  #GEDI Level2A data (Basic Full Waveform derived Metrics)
  gedilevel2a<-readLevel2A(level2Apath = file.path(GEDI_path, g2a_tmp))
  # GEDI Level2B data (Biophysical Variables)
  # gedilevel2b<-readLevel2(level2Bpath = file.path(GEDI_path,g2b_tmp))
  
  
  ## Clip GEDI data by coordinates 
  # level1b_clip_bb <- clipLevel1B(gedilevel1b, xmin, xmax, ymin, ymax)  
  # level2a_clip_bb <- clipLevel2A(gedilevel2a, xmin, xmax, ymin, ymax)  
  # level2b_clip_bb <- clipLevel2B(gedilevel2b, xmin, xmax, ymin, ymax)  
  
  
  
  
  level1bGeo <- getLevel1BGeo(level1b=gedilevel1b) # , select=c("elevation_bin0", "elevation_lastbin"))
  # head(level1bGeo)
  
  level2aGeo <- getLevel2AM(level2a=gedilevel2a) # , select=c("elevation_bin0", "elevation_lastbin"))
  head(level2aGeo)
  
  
  # table(level2aGeo$quality_flag )
  
  level1bGeo = level1bGeo[is.finite(level1bGeo$longitude_bin0),]
  level2aGeo = level2aGeo[is.finite(level2aGeo$lon_lowestmode),]
  
  # Converting shot_number as "integer64" to "character"
  level1bGeo$shot_number<-as.character(level1bGeo$shot_number)
  level2aGeo$shot_number<-as.character(level2aGeo$shot_number)
  
 
  # Converting level1bGeo to sf points
  # level1bGeo_sf<- st_as_sf(level1bGeo, coords = c("longitude_bin0", "latitude_bin0"),    crs = "epsg:4326")
  # level1bGeo_sf = st_crop(level1bGeo_sf, dummy_10m_r_LL )
  
  
  level2aGeo_sf <- st_as_sf(level2aGeo, coords = c("lon_lowestmode", "lat_lowestmode"), crs = "epsg:4326")
  level2aGeo_sf <- st_crop(level2aGeo_sf, dummy_10m_r_LL )
  

  # if ( nrow(level1bGeo_sf) > 0 ) {
  #    
  #   sf::write_sf(level1bGeo_sf, file.path(GEDI_outdir, paste0(g1b_tmp, "_Seoul.gpkg")))
  #   
  # } else {
  #   
  #   print(paste0(g1b_tmp, " has no overlapping records"))
  # }
  
  
  
  GEDI_sf_tmp = left_join(level2aGeo_sf, level1bGeo, by = "shot_number")
  
  
  #### Ma et al. (2023)
  # GEDI L2A (V2) data are freely available from the NASA Earthdatawebsite (https://search.earthdata.nasa.gov/search/) and provideelevation and relative height metrics generated from geolocated wave-forms with half the geolocation inaccuracy of previous version data(Dubayah et al., 2020b). We generated 518 million footprints coveringthe entire YRD region ranging from April 2019 to April 2020 using therGEDI package (Alberto et al., 2021). After removing low-quality foot-prints (i.e., quality flag = 0 and sensitivity <0.9) and potentially dete-riorated footprints (i.e., degrade flag >0), we masked out non-buildingGEDI footprints and generated about 7.2 million high-quality GEDIbuilding footprints based on the building footprint vector (BFV) files. Wecreated the BFV files by translating the Tiandi street map tiles into vectordata format using the ArcScan plugin. We reprojected the GEDI and BFVdata into the World Mercator projection (EPSG:3395, WGS-84 datum)for further processing. To mitigate the georeferenced mismatch andassociated erroneous energy returns of GEDI data as much as possible,we established a circular buffer area with a 12.5 m annulus radius foreach eligible footprint. We calculated the proportions of BFV areas in-side each buffer zone. By doing so, we finally produced 27,450 high-quality GEDI footprints based on the proportions (i.e., 0.1– 0.9) of built-up areas within buffer areas since large building proportions mightprohibit laser energy from reaching the ground surface to estimatebuilding heights. Then, we extracted the 50th (RH50), 75th (RH75),90th (RH90), 95th (RH95), and 100th (RH100) percentile of relativeheight from each footprint.
  
  
  # quality flag = 0 and sensitivity <0.9) and potentially deteriorated footprints (i.e., degrade flag >0)
  
  GEDI_sf_tmp_cleaned = GEDI_sf_tmp[(GEDI_sf_tmp$quality_flag ==1) & (GEDI_sf_tmp$sensitivity >= 0.9) & (GEDI_sf_tmp$degrade_flag ==0),]  
  
 
  
  if (  nrow(GEDI_sf_tmp_cleaned) >0)  { 
    print(nrow(GEDI_sf_tmp_cleaned))
    sf::write_sf(GEDI_sf_tmp_cleaned, file.path(GEDI_outdir, paste0(g2a_tmp, "_combined_Seoul.gpkg")))
  } else { 
    
    print(paste0(g2a_tmp, " has no overlapping & qualified records"))
  }
}



 




stop("ends here")



# ### Boundary 
# # dem_r_name = paste0(path_images, "S-MAP/DEM_SEOUL/Seoul_DEM(1m)_230412.img") 
# # dem_r = rast(dem_r_name)
# dummy_r_name = paste0(path_images, "S-MAP/Height_DSM_Seoul.tif") 
# dummy_r = rast(dummy_r_name)
# dummy_10m_r = aggregate(dummy_r, 10, fun=mean, na.rm=T)
# dummy_10m_r_LL = project(dummy_10m_r, proj4_LL)
# 
# bbox_seoul =ext(dummy_10m_r)
# bbox_seoul_LL =ext(dummy_10m_r_LL)




# Exporting level1bGeo as ESRI Shapefile
# raster::shapefile(level1bGeo_sf,file.path("~/Downloads","GEDI01_B_2023037080739_O23518_03_T08748_02_005_02_V002.h5"))



leaflet() %>%
  addCircleMarkers(level1bGeo$longitude_bin0,
                   level1bGeo$latitude_bin0,
                   radius = 1,
                   opacity = 1,
                   color = "red")  %>%
  addScaleBar(options = list(imperial = FALSE)) %>%
  addProviderTiles(providers$Esri.WorldImagery) %>%
  addLegend(colors = "red", labels= "Samples",title ="GEDI Level1B")

# Extracting GEDI full-waveform for a giving shotnumber
wf <- getLevel1BWF(gedilevel1b, shot_number="235180000300226883")

par(mfrow = c(1,2), mar=c(4,4,1,1), cex.axis = 1.5)

plot(wf, relative=FALSE, polygon=TRUE, type="l", lwd=2, col="forestgreen",
     xlab="Waveform Amplitude", ylab="Elevation (m)")
grid()
plot(wf, relative=TRUE, polygon=FALSE, type="l", lwd=2, col="forestgreen",
     xlab="Waveform Amplitude (%)", ylab="Elevation (m)")
grid()

# wf <- getLevel1BWF(gedilevel1b, shot_number="235180000300226883")


shot_number = "235180000300226883"
# GEDI full waveform plot with metrics
png("fig8_plotWFMetrics.png", width = 8, height = 6, units = 'in', res = 300)
plotWFMetrics(gedilevel1b, gedilevel2a, shot_number =shot_number, rh=c(25, 50, 75, 90))
dev.off()



















## Clip GEDI data by coordinates


## clipping GEDI data within boundary box
level1b_clip_bb <- clipLevel1B(gedilevel1b, xmin, xmax, ymin, ymax,output=file.path(outdir,"level1b_clip_bb.h5"))

plot(level1b_clip_bb)
leaflet() %>%
  addCircleMarkers(level1b_clip_bb$longitude_bin0,
                   level1b_clip_bb$latitude_bin0,
                   radius = 1,
                   opacity = 1,
                   color = "red")  %>%
  addScaleBar(options = list(imperial = FALSE)) %>%
  addProviderTiles(providers$Esri.WorldImagery) %>%
  addLegend(colors = "red", labels= "Samples",title ="GEDI Level1B")

# ## Clipping GEDI data by geometry
# # specify the path to shapefile for the study area
# polygon_filepath <- system.file("extdata", "stands_cerrado.shp", package="rGEDI")
# 
# # Reading shapefile as SpatialPolygonsDataFrame object
# polygon_spdf<-raster::shapefile(polygon_filepath)
# head(polygon_spdf@data) # column id name "id"
# split_by="id"
# 
# # Clipping h5 files
# level1b_clip_gb <- clipLevel1BGeometry(gedilevel1b,polygon_spdf,output=file.path(outdir,"level1b_clip_gb.h5"), split_by=split_by)
#  



## Clipping GEDI data within boundary box
level1bGeo_clip_bb <-clipLevel1BGeo(level1bGeo, xmin, xmax, ymin, ymax)


## View GEDI clipped data by bbox
m1<-leaflet() %>%
  addCircleMarkers(level2AM$lon_lowestmode,
                   level2AM$lat_lowestmode,
                   radius = 1,
                   opacity = 1,
                   color = "red")  %>%
  addCircleMarkers(level2AM_clip_bb$lon_lowestmode,
                   level2AM_clip_bb$lat_lowestmode,
                   radius = 1,
                   opacity = 1,
                   color = "green")  %>%
  addScaleBar(options = list(imperial = FALSE)) %>%
  addProviderTiles(providers$Esri.WorldImagery)  %>%
  addLegend(colors = c("red","green"), labels= c("All samples","Clip bbox"),title ="GEDI Level2A") 


