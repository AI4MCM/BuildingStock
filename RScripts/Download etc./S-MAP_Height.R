library(data.table)
library(doSNOW)
library(foreach)
library(xml2)
library(dplyr)
library(sf)
library(stringr)


# S-MAP index file
s_map_index = read_sf("~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208).shp")

nrow(s_map_index)


path_gml = "~/DATA_SHARED/S-MAP/CityGML/LOD1/"


# s_map_index$NPID %>% unique %>% length
# s_map_index$ID %>% unique %>% length


# B001DS46454078_50.gml



# gml_fnames <- paste0(path_gml, s_map_index$NPID, ".gml")
# length(gml_fnames)
# gml_YN  = file.exists(gml_fnames)
# table(gml_YN)
# 
# gml_fnames2 <- paste0(path_gml, s_map_index$UFID, ".gml")
# gml_YN2  = file.exists(gml_fnames2)
# table(gml_YN2)
# table(gml_YN | gml_YN2)
# 
# 
# s_map_index_problematic = s_map_index[!gml_YN, ]
# write_sf(s_map_index_problematic, "~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208)_problematic.shp")



# Future version (slow)
# Load necessary libraries
library(future.apply)
# library(xml2)

# Plan and setup parallel processing
# Plan future backend (e.g., multicore or multiprocess)
plan(multicore)  # or plan(multiprocess) depending on your setup


# Define a function to process each NPID
process_npid <- function(npid) {
  
  gml_file = paste0(path_gml, npid, ".gml")
  
  if (!file.exists(gml_file)) { 
    
    gml_files <- list.files(path_gml, pattern = npid)
    gml_files <- gml_files[str_ends(gml_files, "\\.gml")]
    
    if (length(gml_files) == 0) {
      return(rep(NA, 3))
    }
    gml_files <- file.path(path_gml, gml_files)
    
  } else {
    gml_files = file.path(gml_file)
    
  }
  
  
  
  dimensions <- rep(0, 3)
  
  for (gml_file in gml_files) {
    gml_doc <- read_xml(gml_file)
    gml_ns <- xml_ns(gml_doc)
    
    building_geometries <- xml_find_all(gml_doc, ".//bldg:Building", gml_ns)
    
    if (length(building_geometries) < 1) {
      next()
    }
    
    coordinates <- xml_find_all(building_geometries[[1]], ".//gml:posList", gml_ns) %>%
      xml_text() %>%
      strsplit("\\s+") %>%
      unlist() %>%
      as.numeric()
    
    coordinates <- matrix(coordinates, ncol = 3, byrow = TRUE)
    dimensions <- dimensions + apply(coordinates, 2, function(x) diff(range(x)))
  }
  
  return(dimensions / length(gml_files))
}


ST_IDXS = seq(1, nrow(s_map_index), by = 10000)
ED_IDXS = c(ST_IDXS[-1]-1,  nrow(s_map_index))




for(i in 1:length(ST_IDXS)) { 
  
  ST_IDX = ST_IDXS[i]
  ED_IDX = ED_IDXS[i]
  
  print(ST_IDX)
  print(ED_IDX)
  
  
  # Use future_lapply for parallel processing
  system.time(
    dim_df <- future_lapply(s_map_index$NPID[ST_IDX:ED_IDX], process_npid)
  )
  
  # Combine results into a single data frame
  dim_df <- do.call(rbind, dim_df)
  
  saveRDS(dim_df, file = paste0(ST_IDX, ".Rds"))
}


### aggregate 

dim_agg_df = sapply(ST_IDXS, FUN = function(x) readRDS(file = paste0(x, ".Rds") ))
dim_agg_df2 = do.call("rbind", dim_agg_df) %>% data.frame

# nrow(dim_agg_df2)

colnames(dim_agg_df2) = c("SMAP_W", "SMAP_D", "SMAP_H")
dim_agg_df2[which(is.na(dim_agg_df2$SMAP_H)),] = c(NA, NA, NA)
dim_agg_df2[which(dim_agg_df2$SMAP_H == 0) ,] = c(NA, NA, NA)

summary(dim_agg_df2$SMAP_H)

s_map_index_dimension = cbind(s_map_index, dim_agg_df2)

write.csv(dim_agg_df2, "s_map_index_dimension_wdh.csv")

write_sf(s_map_index_dimension, "~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208)_dimensions_V2new.gpkg")

# table(sapply(dim_l, is.null))






stop("ends here")



i = 31

# 

cl = makeCluster(24)
registerDoSNOW(cl)


# 
# dummy = matrix(NA, nrow = nrow(s_map_index), ncol = 3)
# colnames(dummy) = c("W", "D", "H")
# dimensions_df = data.frame(dummy)






a = (Sys.time())
print(a) 

dim_df = foreach (npid = s_map_index$NPID[], .packages=c("stringr", "xml2"), .combine = rbind) %dopar% {
  
  # if (i %% 1E1 == 0) { 
  # cat(i) 
  # }
  
  # npid = s_map_index$NPID[i]
  
  
  gml_files = list.files(path_gml, pattern=npid) 
  gml_files = gml_files[str_ends(gml_files, "\\.gml")]
  
  
  if(length(gml_files) == 0) {
    
    return(rep(NA, 3))
  }
  
  dimensions = rep(0, 3)
  
  
  for (gml_file in gml_files) {
    # Path to your CITYGML file
    gml_path <- paste0(path_gml, gml_file)
    
    # Read and parse CITYGML file
    gml_doc <- read_xml(gml_path)
    
    
    # Define namespaces
    gml_ns <- xml_ns(gml_doc)
    
    # Extract Building geometries
    building_geometries <- xml_find_all(gml_doc, ".//bldg:Building", gml_ns)
    
    # Example: Extract coordinates of the first building (assuming it has only one solid and one surface)
    if (length(building_geometries)< 1 ) {
      
      next()
    }
    
    coordinates <- xml_find_all(building_geometries[[1]], ".//gml:posList", gml_ns) %>%
      xml_text() %>%
      strsplit("\\s+") %>%
      unlist() %>%
      as.numeric()
    
    # Reshape coordinates into matrix (assuming they are in x,y,z format)
    coordinates <- matrix(coordinates, ncol = 3, byrow = TRUE)
    
    # Calculate dimensions (assuming it's a simple bounding box)
    dimensions = dimensions + apply(coordinates, 2, function(x) diff(range(x)))
    
    
  }
  
  
  return(dimensions / length(gml_files))
  
}

b = (Sys.time())
print(b)
print(b - a)


colnames(dim_df) = c("W", "D", "H")

s_map_index_dimension = cbind(s_map_index, dim_df)

write_sf(s_map_index_dimension, "~/DATA_SHARED/S-MAP/3DModelINDEX/2022VS_3DModelINDEX_final(578,208)_dimensions_v2.gpkg")

# table(sapply(dim_l, is.null))







