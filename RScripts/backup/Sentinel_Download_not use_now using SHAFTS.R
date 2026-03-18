 
library(sen2r)
library(dplyr)
library(sf)

# Study area boundary box coordinates

ul_lat <- 37.8
lr_lat <- 37.4
ul_lon <- 126.7
lr_lon <- 127.3


# Specifying the date range
daterange=c("2019-01-01","2023-12-31")
daterange=c("2023-09-01","2023-11-30")



# sen2r()

is_scihub_configured()
write_scihub_login("pompoco78", password = "Model3250")

AOI_Poly = st_bbox(c(xmin = 126.7, xmax = 127.3, ymax = ul_lat, ymin = 37.4), crs = st_crs(4326))



images_list = s2_list(
    spatial_extent =st_as_sfc(AOI_Poly),
    time_interval = as.Date(daterange),
    max_cloud = 10 # 0-100 
)
 
images_list_df = as.data.frame(images_list)
  
nrow(images_list_df)


 
# #### download ndvi data
# 
# sen2r(gui = FALSE,
#       timewindow = c(as.Date("2018-01-01"), as.Date("2018-12-31")),
#       extent = (cpr_poly_one),
#       list_prods = c("BOA"),
#       list_indices = c("NDVI"),
#       s2_levels = "l2a"
#       ,path_l2a = "~/Downloads/",
#       path_out = "~/Downloads/"
# )



# Set output dir for downloading the files
home = path.expand("~")

outdir= paste0(home, "/OneDrive - SNU/DATA_SHARED/Remote Sensing/Sentinel_201901-202309") %>% file.path # use a full-path

# dir.exists(outdir)

# install.packages(c("leafpm", "mapedit", "shinyFiles",
# "shinydashboard", "shinyWidgets"))

s2_download(
  s2_prodlist = images_list,
  downloader = "builtin",
  # apihub = NA,
  # service = NA,
  outdir = outdir
  # , order_lta = TRUE,
  # abort = TRUE,
  # overwrite = FALSE
)

 

 
