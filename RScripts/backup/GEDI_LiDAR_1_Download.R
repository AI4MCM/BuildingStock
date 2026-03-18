# Official: 
# https://github.com/carlos-alberto-silva/rGEDI
# there's an alternative  
# https://github.com/VangiElia/GEDI4R

# devtools::install_git("https://github.com/carlos-alberto-silva/rGEDI", dependencies = TRUE)
 
library(rGEDI)
library(dplyr)


# Study area boundary box coordinates
# ul_lat<- 43
# lr_lat<- 33
# ul_lon<- 124
# lr_lon<- 132

# Seoul
ul_lat <- 37.8
lr_lat <- 37.4
ul_lon <- 126.77
lr_lon <- 127.18

# name = "Korea"
ul_lon = 124.6
lr_lat = 33.1
lr_lon = 132
ul_lat = 38.7
 


# Specifying the date range
daterange=c("2019-01-01","2024-12-31")
# daterange=c("2022-09-29","2022-10-02")

# Get path to GEDI data
gLevel1B<-gedifinder(product="GEDI01_B",ul_lat, ul_lon, lr_lat, lr_lon, version="002",daterange=daterange)
gLevel2A<-gedifinder(product="GEDI02_A",ul_lat, ul_lon, lr_lat, lr_lon,version="002",daterange=daterange)
gLevel2B<-gedifinder(product="GEDI02_B",ul_lat, ul_lon, lr_lat, lr_lon,version="002",daterange=daterange)

length(gLevel1B)
length(gLevel2A)
length(gLevel2B)
# gLevel1B

# Set output dir for downloading the files
# home = path.expand("~")

outdir= paste0( "/media/seo-b/EXT10TB/SusAI/GEDI/") %>% file.path # use a full-path



# Downloading GEDI data
gediDownload(filepath=gLevel2A, outdir=outdir, overwrite = F)
# gediDownload(filepath=gLevel1B, outdir=outdir, overwrite = F)
# gediDownload(filepath=gLevel2B, outdir=outdir, overwrite = F)

