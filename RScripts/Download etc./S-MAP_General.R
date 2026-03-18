# # Load required libraries
# library(rgl)
# rgl.init(onlyNULL = TRUE)
# 
# 
# # install.packages('readobj')
# 
# library(readobj)
# 
# 
# # Path to your OBJ file
# obj_file <- "../../Data/S-MAP/Sample/Obj/11800001 Kopie.obj"
# 
# 
# 
# cube=read.obj(obj_file)
# # elements will be NULL when not present in the obj file e.g. normals
# is.null(cube$shapes[[1]]$texcoords)
# 
#  
# 
# # # demonstrate direct conversion of result to rgl format
# # cuber=read.obj(system.file("obj/cube.wavefront", package = "readobj"),
# #                convert.rgl=TRUE)
# # # Visualize the OBJ file using rgl (optional)
# open3d()
# 
# 
# 
# shade3d(cuber)
# shade3d(cube3d(color = rainbow(6), meshColor = "faces"))
# cur3d()
# 
# 
#  

# install.packages("rgl")
# install.packages("WavefrontOBJ")


library(xml2)
library(dplyr)
# Path to your CITYGML file
file_path <- "../../Data/S-MAP/Sample/CityGML/B001DS46454078_50.gml"

# Read and parse CITYGML file
doc <- read_xml(file_path)


# Define namespaces
ns <- xml_ns(doc)

# Extract Building geometries
building_geometries <- xml_find_all(doc, ".//bldg:Building", ns)

# Example: Extract coordinates of the first building (assuming it has only one solid and one surface)
coordinates <- xml_find_all(building_geometries[[1]], ".//gml:posList", ns) %>%
  xml_text() %>%
  strsplit("\\s+") %>%
  unlist() %>%
  as.numeric()

# Reshape coordinates into matrix (assuming they are in x,y,z format)
coordinates <- matrix(coordinates, ncol = 3, byrow = TRUE)

# Calculate dimensions (assuming it's a simple bounding box)
dimensions <- apply(coordinates, 2, function(x) diff(range(x)))


### Convert OBJ to dimensions

calculate_obj_dimensions <- function(obj_file) {
  # Initialize variables for min and max coordinates
  min_x <- Inf
  max_x <- -Inf
  min_y <- Inf
  max_y <- -Inf
  min_z <- Inf
  max_z <- -Inf
  
  # Open the OBJ file and read vertex coordinates
  con <- file(obj_file, "r")
  vertex_lines <- readLines(con)
  close(con)
  
  # Filter lines starting with 'v ' and extract coordinates
  vertex_lines <- vertex_lines[grep("^v\\s+", vertex_lines)]
  coordinates = sapply(strsplit(vertex_lines, " "), FUN = function(x) x[2:4] %>% as.numeric) %>% t 
 
  
  # Calculate min and max coordinates
  min_x <- min(coordinates[, 1])
  max_x <- max(coordinates[, 1])
  min_y <- min(coordinates[, 2])
  max_y <- max(coordinates[, 2])
  min_z <- min(coordinates[, 3])
  max_z <- max(coordinates[, 3])
  
  # Calculate dimensions
  width <- max_x - min_x
  height <- max_y - min_y
  depth <- max_z - min_z
  
  return(list(width = width, height = height, depth = depth))
}

# Example usage
obj_file <- "/Users/seo-b/Dropbox/Sustainable AI/Data/S-MAP/Sample/Obj/11800001.obj"
dimensions <- calculate_obj_dimensions(obj_file)
cat(paste("Dimensions: Width=", dimensions$width, ", Height=", dimensions$height, ", Depth=", dimensions$depth, "\n"))