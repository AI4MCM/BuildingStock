# devtools::install_github("tylermorganwall/rayshader") ## NB this will install a lot of dependencies

library(terra)
library(dplyr)
library(rayshader)
library(ggplot2)
d <- read.table(text=' x   y     z
t1   5   high
t1   2   low
t1   4   med
t2   8   high
t2   1   low
t2   3   med
t3  50   high
t3  12   med
t3  35   low', header=TRUE)

p <- ggplot(d, aes(x, z, fill = y)) +
  geom_tile() +
  scale_fill_fermenter(type = "div", palette = "RdYlBu")

plot_gg(p)
# render_movie(filename = "plot.gif")



# # Plot 3D directly
# elmat <- rast_to_matrix(r)  # Helper to convert terra raster to rayshader matrix
# elmat %>%
#   sphere_shade(texture = "desert") %>%
#   plot_3d(elmat, zscale=10, fov=0, theta=45, phi=45)
# 
# # Optional: spin movie
# render_movie(filename = "raster_plot.gif")



source("RScripts/MART_Common.R")

r_idx = 1
REGION_NAME = PROVINCE_NAME[r_idx]
path_MART_GIS = "/Users/seo-b/Library/CloudStorage/Dropbox/Sustainable AI/Manuscripts/Building Stock paper/GPKG_24Apr2025_unet_pinn/"

Diff_Stock_Resid_Concrete_r <- rast(paste0(path_MART_GIS, REGION_NAME, "_Diff_Stock_Resid_Concrete.tif"))
GF_Stock_Resid_Concrete_r <- rast(paste0(path_MART_GIS, REGION_NAME, "_GF_Stock_Resid_Concrete.tif"))

r = log(GF_Stock_Resid_Concrete_r[[1]])

r[r < 0] = 0
r[is.nan(r)] = 0

# Plot 3D directly 

rowcol = terra::rowColCombine(r, row = 1:nrow(r), col = 1:ncol(r))
vals <- values(r) # This gives a (m*n) × 1 vector
 
d = cbind(rowcol, vals)
colnames(d) = c("row", "col", "val")
# Reshape to matrix manually
# mat <- matrix(vals, nrow = nrow(r), ncol = ncol(r), byrow = TRUE)


# Get coordinates
coords <- crds(r, df = TRUE)
vals <- values(r)

# # Build 3D segments (bars)
# fig <- plot_ly(type = "scatter3d", mode = "lines") %>%
#   add_trace(
#     x = rep(coords[,1], each=2),   # repeat x start and end
#     y = rep(coords[,2], each=2),   # repeat y start and end
#     z_vals <- rep(c(0,1), length.out = 2*length(vals)) * rep(vals, each=2), # z starts at 0, ends at val
#     line = list(width = 5),
#     opacity = 0.8
#   ) %>%
#   layout(
#     scene = list(
#       xaxis = list(title = "X"),
#       yaxis = list(title = "Y"),
#       zaxis = list(title = "Value")
#     )
#   )
# 
# fig


colnames(tls) = c("x", "y", "z")


library(plotly)

# Load raster

# Create 3D bars
plot_ly(
  tls,
  x = ~x,
  y = ~y,
  z = ~z,
  type = "bar3d",
  color = ~z
) %>%
  layout(scene = list(
    xaxis = list(title = "X"),
    yaxis = list(title = "Y"),
    zaxis = list(title = "Value")
  ))


 

# Load raster and convert to data frame
r$layer = r$VV_p50 
r_df <- as.data.frame(r, xy = TRUE) %>% 
  filter(!is.na(layer))  # Remove NA values

 

 
# Define bar dimensions (adjust based on raster resolution)
pixel_width <-  res(r)[1] / 2  # Half of pixel width to avoid overlap
pixel_height <- res(r)[2] / 2

# Create 3D bars using add_trace() with type='scatter3d' and mode='lines'
plot_ly() %>%
  add_trace(
    type = "scatter3d", 
    mode = "lines",
    data = r_df,
    x = ~x,
    y = ~y,
    z = ~layer,
    # Custom line properties to simulate bars
    line = list(width = 5, color = ~layer, colorscale = "Viridis"),
    showlegend = FALSE
  ) %>%
  layout(
    scene = list(
      xaxis = list(title = "X"),
      yaxis = list(title = "Y"),
      zaxis = list(title = "Value"),
      aspectmode = "manual",  # Fix aspect ratio
      aspectratio = list(x = 1, y = 1, z = 0.5)  # Adjust for better visibility
    )
  )




# Function to draw a single 3D bar (cuboid)
draw_bar <- function(x, y, z, width, height, col = "blue") {
  # Define the 8 vertices of the bar (cuboid)
  vertices <- matrix(
    c(
      x - width/2, y - height/2, 0,    # Base: bottom-left
      x + width/2, y - height/2, 0,    # Base: bottom-right
      x + width/2, y + height/2, 0,    # Base: top-right
      x - width/2, y + height/2, 0,    # Base: top-left
      x - width/2, y - height/2, z,    # Top: bottom-left
      x + width/2, y - height/2, z,    # Top: bottom-right
      x + width/2, y + height/2, z,    # Top: top-right
      x - width/2, y + height/2, z     # Top: top-left
    ),
    ncol = 3, byrow = TRUE
  )
  
  # Define the 6 faces of the cuboid (quadrilaterals)
  faces <- matrix(
    c(1,2,3,4,  # Base
      5,6,7,8,  # Top
      1,2,6,5,  # Front
      2,3,7,6,  # Right
      3,4,8,7,  # Back
      4,1,5,8), # Left
    ncol = 4, byrow = TRUE
  )
  
  # Plot the bar
  quads3d(
    vertices[faces, 1],
    vertices[faces, 2],
    vertices[faces, 3],
    col = col,
    alpha = 0.7
  )
}





# extremely slow
# Open a 3D plot window
open3d()

# Set bar width/height to match raster resolution
width <- res(r)[1]  # Pixel width (x-direction)
height <- res(r)[2] # Pixel height (y-direction)

# Plot bars for a subset of pixels (for performance)
subset_size <- 1000  # Adjust based on your system
# for (i in 1:min(subset_size, nrow(r_df))) {
  # for (i in 100000:101000) {
    
  draw_bar(
    x = r_df$x[i],
    y = r_df$y[i],
    z = r_df$layer[i],
    width = width,
    height = height,
    col = hcl.colors(100, "Viridis")[cut(r_df$layer[i], breaks = 100)]  # Color by value
  )
}

# Add axes and labels
axes3d()
title3d(xlab = "X", ylab = "Y", zlab = "Value")






library(VoxR)
#- import tls data
# tls=data.table::fread(system.file("extdata", "Tree_t0.asc", package="VoxR"))
tls = data.frame(d) 

#- voxelisation
voxels = VoxR::vox(tls, res=1, full.grid = F)
voxels_mesh = VoxR::plot_voxels(voxels, res = 1, type = "p", plot = FALSE) # capture the mesh

# project = VoxR::project_voxels(voxels,"xy")
# VoxR::plot_projection(project,var = "npts")

# 2. Get voxel Zs
voxel_z = voxels$z

# 3. Create colors based on Z
colorscale = heat.colors(100)

# Normalize z to [1,100]
z_norm = round(1 + 99*(voxel_z - min(voxel_z)) / (max(voxel_z) - min(voxel_z)))
z_norm[z_norm < 1] <- 1
z_norm[z_norm > 100] <- 100

voxel_colors = colorscale[z_norm]   # one color per voxel

# 4. Plot and capture voxel mesh
voxels_mesh = VoxR::plot_voxels(voxels, res=1, type="p", fcol=voxel_colors, plot=TRUE)
# 5. Plot 3D
rgl.clear()
bg3d("white")
shade3d(voxels_mesh$mesh, lit=FALSE, alpha=0.6)
wire3d(voxels_mesh$mesh, col="black", lwd=0.5)


fcol_v = numeric(nrow(voxels))
fcol_v = c("blue", "green") # sample(gplots::rich.colors(10), replace = T, size = length(fcol_v))
# #- plot the voxels
VoxR::plot_voxels(voxels, type = "p", lcol = NA, fcol = fcol_v)
rgl::shade3d(voxels_mesh$mesh, col=colors[round(voxels_mesh$additionnal$npts)]
             ,lit=FALSE,alpha=0.5) # plot
# rgl::open3d()
# rgl::shade3d(voxels_mesh$mesh,lit=FALSE,alpha=0.5) # plot
# 
# 
# 
# #- capture the voxels mesh to plot with color scale
# ###- number of points in the voxel
# colors=rev(rainbow(max(voxels_mesh$additionnal$npts),end=4/6)) # color scale
# rgl::open3d()
# rgl::shade3d(voxels_mesh$mesh,col=colors[round(voxels_mesh$additionnal$npts)]
#              ,lit=FALSE,alpha=0.5) # plot

###- distance from the crow center
# compute distnce
voxels[,distance:=round(VoxR::point_distance(voxels[,1:3],c(mean(x),mean(y),mean(z)))*100)]
voxels_mesh = VoxR::plot_voxels(voxels,plot = FALSE) # capture mesh
cols=rev(rainbow(max(voxels_mesh$additionnal$distance),end=4/6)) # color scale
rgl::open3d()
rgl::shade3d(voxels_mesh$mesh,col=cols[round(voxels_mesh$additionnal$distance)]
             ,lit=FALSE,alpha=0.5) # plot











p <- ggplot(d, aes(row, col, fill = val)) +
  geom_tile() +
  scale_fill_fermenter(type = "div", palette = "RdYlBu")

plot_gg(p)

# render_movie(filename = "plot.gif")


# 
# 
# p <- ggplot(d, aes(row, col, fill = val)) +
#   geom_tile() +
#   scale_fill_fermenter(type = "div", palette = "RdYlBu")
# 
# # Instead of using nrow(d), ncol(d) directly
# plot_gg(
#   p,
#   multicore = TRUE,
#   width = 5,   # in inches
#   height = 5,  # in inches
#   scale = 100, # still controls height exaggeration
#   zoom = 0.6,
#   phi = 45,
#   theta = 45
# )
# 
# 
# 
# 





# Plot 3D directly
elmat <- rast_to_matrix(r)  # Helper to convert terra raster to rayshader matrix
elmat %>%
  sphere_shade(texture = "desert") %>%
  plot_3d(elmat, zscale=10, fov=0, theta=45, phi=45)

# Optional: spin movie
render_movie(filename = "raster_plot.gif")

