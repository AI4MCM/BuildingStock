# Official: 
# https://github.com/carlos-alberto-silva/rGEDI
# there's an alternative  
# https://github.com/VangiElia/GEDI4R

# devtools::install_git("https://github.com/carlos-alberto-silva/rGEDI", dependencies = TRUE)

library(rGEDI)
library(dplyr)
library(sf)
library(stringr)

# Lon-Lat projection 
proj4_LL <- "+proj=longlat +datum=WGS84"
proj4_UTM52N = "+proj=utm +zone=52 +datum=WGS84 +units=m +no_defs"




# Study area boundary box coordinates
# ul_lat<- 43
# lr_lat<- 33
# ul_lon<- 124
# lr_lon<- 132

# Seoul
# ul_lat <- 37.8
# lr_lat <- 37.4
# ul_lon <- 126.77
# lr_lon <- 127.18

REGION = "Korea"
ul_lon = 124.6
lr_lat = 33.1
lr_lon = 132
ul_lat = 38.7

# Study area boundary box
ymin = lr_lat
ymax = ul_lat
xmin = ul_lon 
xmax = lr_lon

# Define the four coordinates: xmin, ymin, xmax, ymax
bbox_coords <- c(xmin= xmin, ymin = ymin, xmax = xmax, ymax = ymax)

# Create a bounding box using st_bbox
bbox <- st_bbox(bbox_coords, crs = proj4_LL)



# Specifying the date range
daterange=c("2019-01-01","2024-12-31")
 
# Get path to GEDI data
# gLevel1B<-gedifinder(product="GEDI01_B",ul_lat, ul_lon, lr_lat, lr_lon, version="002",daterange=daterange)
gLevel2A<-gedifinder(product="GEDI02_A",ul_lat, ul_lon, lr_lat, lr_lon,version="002",daterange=daterange)
# gLevel2B<-gedifinder(product="GEDI02_B",ul_lat, ul_lon, lr_lat, lr_lon,version="002",daterange=daterange)

length(gLevel2A)
 

# Set output dir for downloading the files
home = path.expand("~")

# outdir= paste0( "/media/seo-b/EXT10TB/SusAI/GEDI/GEDI_Seoul_Raw/") %>% file.path # use a full-path
outdir= paste0(home, "/Downloads/GEDI") %>% file.path # use a full-path


# Set output dir for downloading the files
GEDI_outdir= paste0(home, "/Dropbox/Sustainable AI/Analysis/Output/GEDI") %>% file.path # use a full-path

if(!dir.exists(GEDI_outdir)) {
  dir.create(GEDI_outdir, recursive = T)
}





# error
# [1] 89
# [1] "https://data.lpdaac.earthdatacloud.nasa.gov/lp-prod-protected/GEDI02_A.002/GEDI02_A_2019183175026_O03135_02_T03618_02_003_01_V002/GEDI02_A_2019183175026_O03135_02_T03618_02_003_01_V002.h5"



 

for(GEDI_idx in (seq_along(gLevel2A))) {
     
  
  # Downloading GEDI data
  GEDI_fname= gLevel2A[GEDI_idx]
  # print(GEDI_fname)
  
  GEDI_outname = file.path(GEDI_outdir, paste0(basename(GEDI_fname), "_clipped_", REGION, ".gpkg"))
  
  if (file.exists(GEDI_outname)) { 
    next()
  }
  
  print(GEDI_idx)
  print(GEDI_fname)
  
  
  gediDownload(filepath=GEDI_fname, outdir=outdir, overwrite = F)
  
  
  #GEDI Level2A data (Basic Full Waveform derived Metrics)
  gedilevel2a<-readLevel2A(level2Apath = file.path(outdir, basename(GEDI_fname)))
  
  ## Clip GEDI data by coordinates 
  
 
  # 
  # tryCatch({
  #   gedilevel2a_clip <- clipLevel2A(gedilevel2a, xmin, xmax, ymin, ymax)
  # }, error = function(e) {
  #   # You can handle the error here, for example:
  #   cat("An error occurred:", e$message, "\n")
  #   # Optionally, return something in case of error, e.g., NULL
  #   next()
  # })
  
  


  
  

   
  level2aGeo <- getLevel2AM(level2a=gedilevel2a) # , select=c("elevation_bin0", "elevation_lastbin"))
  head(level2aGeo)
  
  level2aGeo = level2aGeo[is.finite(level2aGeo$lon_lowestmode),]
  
  if ( nrow(level2aGeo) == 0 ) {
    
    print(paste0(GEDI_fname, " has no overlapping records"))
    
    file.create(GEDI_outname)
    
    next()
  }
  
  
  # Converting shot_number as "integer64" to "character"
  level2aGeo$shot_number<-as.character(level2aGeo$shot_number)
  
  
  # Converting level1bGeo to sf points
  
  level2aGeo_sf <- st_as_sf(level2aGeo, coords = c("lon_lowestmode", "lat_lowestmode"), crs = "epsg:4326")
  # level2aGeo_sf <- st_crop(level2aGeo_sf, dummy_10m_r_LL )  
  level2aGeo_sf <- st_crop(level2aGeo_sf, y = bbox) # already clipped
  
  if ( nrow(level2aGeo_sf) == 0 ) {

    print(paste0(GEDI_fname, " has no overlapping records"))
    
    file.create(GEDI_outname)
    
    next()
  }
  
  
  
  # GEDI_sf_tmp = left_join(level2aGeo_sf, level1bGeo, by = "shot_number")
  
  GEDI_sf_tmp = level2aGeo_sf
  rm(level2aGeo_sf)
  
  #### Ma et al. (2023)
  # GEDI L2A (V2) data are freely available from the NASA Earthdata website (https://search.earthdata.nasa.gov/search/) and provide elevation and relative height metrics generated from geo-located wave-forms with half the geolocation inaccuracy of previous version data (Dubayah et al., 2020b). We generated 518 million footprints covering the entire YRD region ranging from April 2019 to April 2020 using the r GEDI package (Alberto et al., 2021). After removing low-quality foot-prints (i.e., quality flag = 0 and sensitivity <0.9) and potentially deteriorated footprints (i.e., degrade flag >0), we masked out non-building GEDI footprints and generated about 7.2 million high-quality GEDI building footprints based on the building footprint vector (BFV) files. Wecreated the BFV files by translating the Ti and i street map tiles into vector data format using the ArcScan plugin. We reprojected the GEDI and BFVdata into the World Mercator projection (EPSG:3395, WGS-84 datum)for further processing. To mitigate the georeferenced mismatch and associated erroneous energy returns of GEDI data as much as possible,we established a circular buffer area with a 12.5 m annulus radius fo reach eligible footprint. We calculated the proportions of BFV areas in-side each buffer zone. By doing so, we finally produced 27,450 high-quality GEDI footprints based on the proportions (i.e., 0.1– 0.9) of built-up areas within buffer areas since large building proportions might prohibit laser energy from reaching the ground surface to estimate building heights. Then, we extracted the 50th (RH50), 75th (RH75),90th (RH90), 95th (RH95), and 100th (RH100) percentile of relative height from each footprint.
  
  
  # quality flag = 0 and sensitivity <0.9) and potentially deteriorated footprints (i.e., degrade flag >0)
  
  GEDI_sf_tmp_cleaned = GEDI_sf_tmp[(GEDI_sf_tmp$quality_flag ==1) & (GEDI_sf_tmp$sensitivity >= 0.9) & (GEDI_sf_tmp$degrade_flag ==0),]  
  
  
  
  if (  nrow(GEDI_sf_tmp_cleaned) >0)  { 
    print(nrow(GEDI_sf_tmp_cleaned))
    sf::write_sf(GEDI_sf_tmp_cleaned, GEDI_outname)
  } else { 
    
    print(paste0(GEDI_fname, " has no overlapping & qualified records"))
    file.create(GEDI_outname)
    
  }
  
  
}


































