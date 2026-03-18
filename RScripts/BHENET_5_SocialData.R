library(fmsb)
library(readxl)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(gplots)
library(ggpubr)  
library(tidyr)
library(sf)

library(treemapify)
library(treemap)


library(tidyterra)
library(terra)


library(stringr)
library(parallel)
library(foreach)
library(openxlsx)

library(gridExtra)  # For arranging multiple plots
library(ggspatial)  # for annotation_map_tile()
library(patchwork)
library(abind)
library(cowplot)

path_MART_GIS = "~/Dropbox/Sustainable AI/Manuscripts/Building Stock paper/GPKG_19June2025_unet_pinn_v6/"
path_STOCK = "~/Dropbox/Sustainable AI/Manuscripts/Building Stock paper/stock_19June2025_unet_pinn_v6/"
## Use the new MART GIS data
source("RScripts/MART_Common.R")

Stock_region_df = readxl::read_xlsx("../Output/Stock_region_df_2025-07-02.xlsx")


Stock_region_df = data.frame(Stock_region_df)
Stock_region_df$...1 = NULL

## HL data
hl_area_dt = readxl::read_xlsx("~/Library/CloudStorage/GoogleDrive-alan.b.seo@gmail.com/.shortcut-targets-by-id/1gDT-7hKMl37JnTVecJLmI9yB2rUI7rAo/MCM Google Drive/BP/Gap-filling paper/Material Intensity 비교/건축물대장_주거용건물_연면적.xlsx")
hl_area_dt

bs_area_dt = Stock_region_df[,make.names(paste0("Area1_", ARCHETYPE_long_v))] %>% data.frame
#
bs_area_dt$Area_Res = rowSums(bs_area_dt)



material_col = wesanderson::wes_palette("AsteroidCity1")
col_floor = material_col[1]
col_concrete = material_col[3]
col_steel = material_col[4]
col_mat = c(col_concrete, col_steel)

col_use = wesanderson::wes_palette("AsteroidCity3")[c(1,4)]
# plot(Stock_region_df$NetArea_base, Stock_region_df$NetArea_gf)
# plot(Stock_region_df$NetArea_base, bs_area_dt$Area_Res)

# png("Area_Comparison.png", width = 800, height = 600, pointsize = 20)
# plot(bs_area_dt$Area_Res / 1E6, hl_area_dt$total/1E6,  xlab = "Net area (HL data)", ylab = "Net area (BS data)", main = "Resiential Area (2023; mil m2)", xlim= c(0, 900), pch = 15, col = 1:17, ylim=c(0, 900))
# abline(a=0, b=1, lty=2)
# # legend("bottomright", legend = PROVINCE_NAME, pch = 1:17, col = 1:17)
# # Add labels with slight offsets to reduce overlap
# text(bs_area_dt$Area_Res / 1E6 + 10, hl_area_dt$total / 1E6 + 10,
#      labels = PROVINCE_NAME, cex = 0.8, col = 1:17)
# dev.off()


# population

pop_dt = read.csv("../../Data/Population/KOSIS_Population_2023.csv")
pop_v = pop_dt$Population
area_v = pop_dt$Area %>% as.numeric

names(area_v) = names(pop_v) = PROVINCE_NAME


bar_col = c("cyan", "magenta")
bar_leg = c("Baseline", "Gap-filled")

NMS = c("Baseline", "Gap-filled")


### Population data 






### treemap 
# Example data
data <- data.frame(
  Use = c("Residential", "Commercial", "Factory", "Public", "Mixed Use"),
  Value = c(10, 30, 10, 5, 5)
)

# Create treemap
treemap(data,
        index = "Use",
        vSize = "Value",
        palette = "Set3",
        title = "Building Stock Treemap")


# Install package if you haven't
# install.packages("treemapify")s

# library(ggplot2)
# library(treemapify)
# 
# # Example data: replace this with your own data frame
# # Assume your data has columns: 'Category' and 'Value'
# data <- data.frame(
#   Category = c("Residential", "Commercial", "Factory", "Public", "Mixed Use"),
#   Value = c(50, 30, 10, 5, 5)
# )
# 
# # Create treemap
# ggplot(data, aes(area = Value, fill = Category, label = Category)) +
#   geom_treemap() +
#   geom_treemap_text(colour = "white", place = "centre", grow = TRUE) +
#   theme(legend.position = "none")

# # Example data
# data <- data.frame(
#   Category = c("Residential", "Commercial", "Factory", "Public", "Mixed Use"),
#   StockArea = c(50, 30, 10, 5, 5),
#   Emissions = c(100, 300, 200, 50, 80)
# )
# 
# 
# 
# ggplot(data, aes(area = StockArea, fill = Emissions, label = Category)) +
#   geom_treemap() +
#   geom_treemap_text(colour = "white", place = "centre", grow = TRUE) +
#   scale_fill_gradient(low = "lightblue", high = "darkblue") +
#   theme(legend.position = "right")
# 

# 
# library(ggplot2)
# 
# # Example data
# data <- data.frame(
#   Category = c("Residential", "Commercial", "Factory", "Public", "Mixed Use"),
#   Value = c(50, 30, 10, 5, 5),
#   Age = c(100, 80, 120, 60, 90)  # Example age values
# )
# 
# ggplot(data, aes(x = Category, y = Value, fill = Age)) +
#   geom_col() +
#   scale_fill_gradient(low = "lightyellow", high = "darkred") +
#   theme_minimal() +
#   labs(title = "Building Stock by Category", y = "Value", fill = "Age")
# 




  

# Example data: categories are columns
data <- data.frame(
  Residential = c(100, 0, 50, 100),   # max, min, Value, Age
  Commercial = c(100, 0, 30, 80),
  Factory = c(150, 0, 10, 120),
  Public = c(100, 0, 5, 60),
  MixedUse = c(100, 0, 5, 90)
)

# Set row names so fmsb knows which is which
rownames(data) <- c("max", "min", "Value", "Age")

# Call plot
radarchart(data,
           axistype = 1,
           pcol = c("blue", "red"),
           pfcol = c(rgb(0,0,1,0.3), rgb(1,0,0,0.3)),
           plwd = 2,
           plty = 1,
           cglcol = "grey",
           cglty = 1,
           axislabcol = "grey",
           caxislabels = seq(0, 100, 20),
           cglwd = 0.8,
           vlcex = 0.8)

legend("topright", legend = c("Value", "Age"), col = c("blue", "red"),
       lty = 1, lwd = 2, bty = "n")
### Age distribution of buildings 


# concrete_by_age_l = lapply(PROVINCE_NAME,FUN = function(x) readRDS(paste0("../Output/Resid_Concrete_by_age_", x, "_2025-06-09.Rds")))
# steel_by_age_l = lapply(PROVINCE_NAME,FUN = function(x) readRDS(paste0("../Output/Resid_Steel_by_age_", x, "_2025-06-09.Rds")))


ec_concrete_by_age_l = lapply(PROVINCE_NAME,FUN = function(x) readRDS(paste0("../Output/Resid_EC_Concrete_by_age_", x, "_2025-06-20.Rds")))
ec_steel_by_age_l = lapply(PROVINCE_NAME,FUN = function(x) readRDS(paste0("../Output/Resid_EC_Steel_by_age_", x, "_2025-06-20.Rds")))

 
Diff_region_df = read.xlsx( paste0("../Output/DiffArea_region_df_2025-06-24.xlsx"))



x = ec_concrete_by_age_l[[1]]
x_c = cumsum(x)
t_i = names(x) %>% as.numeric
 

png("../Output/comparison_korea_EC_timeseries.png", width = 2000, height = 1600, res = 150, pointsize = 20)

par(mfrow=c(1,1), mar=c(4,4,2,2))

plot(t_i, x_c, type = "n", xlab = paste0("Construction year"), ylab = "Embodied Carbon (Gt CO2e)", xlim=c(1940, 2023), ylim=c(0, 200))

for(r_idx in 1:17) {
  
  r_name = PROVINCE_NAME[r_idx]
  x = (ec_concrete_by_age_l[[r_idx]] +  ec_steel_by_age_l[[r_idx]]) / 1E9 / 1E3
  x_c = cumsum(x)
  t_i = names(x) %>% as.numeric
  # plot(t_i, x_c, type = "l")  
  # plot(t_i, x, type = "l")  
   
  
  # polygon(c(t_i, rev(t_i)), c(rep(0, length(x)), rev(x)), col = rgb(0.2, 0.5, 0.9, 0.4), border = NA)
  lines(t_i, x_c, col = PROVINCE_COL[r_idx], lwd = 1.5, type="o", pch=r_idx, cex=0.8)
}


legend("topleft", legend = PROVINCE_NAME, col = PROVINCE_COL, lty = c(1),  pch=1:17, lwd = 2, cex=1, bty="n")


dev.off()
 




r_idx = 1

png("../Output/comparison_korea_EC_wave.png", width = 2400, height = 1800, res = 150, pointsize = 15)

par(mfrow=c(4,5), mar=c(4,4,2,2))

for(r_idx in 1:17) {
  
  
  r_name = PROVINCE_NAME[r_idx]
  x = (ec_concrete_by_age_l[[r_idx]] +  ec_steel_by_age_l[[r_idx]]) / 1E9 / 1E3
  x_c = cumsum(x)
  t_i = names(x) %>% as.numeric
 
  plot(t_i, x, type = "n", xlab = "", ylab = "Embodiied Carbon (Gt CO2e)", xlim=c(1940, 2023), ylim=c(0, max(x_c)), main = r_name)
  
  polygon(c(t_i, rev(t_i)), c(rep(0, length(x)), rev(x)), col = "blue", border = NA)
  lines(t_i, x_c, col = "firebrick", lwd = 1.5)
  legend("topleft", legend = c("Annual", "Accumulated"), col = c("blue", "firebrick"), lty = c(1, 1), lwd = 2, bty="n")
 
}
 

dev.off()



# Young stock: Age < 10 years → newly built areas
# Middle-aged stock: Age 10–30 years → mature developments
# Old stock: Age > 30 years → legacy infrastructure (may be dense but aging)

BASELINE_YEAR = 2023

# age_v = c(0, 10, 30)
# age_year_v = BASELINE_YEAR - age_v

age_year_v = c(0, 10, 30, 50, Inf)
age_label <- c("Young (< 10 yrs)", 
               "Middle-aged (10–30 yrs)", 
               "Old (30–50 yrs)", 
               "Very-old (> 50 yrs)")

age_col <- c("green", "blue", "black", "red")
names(age_col) <- age_label
r_idx = 1

plots <- list()


weighted_age_rs = lapply(1:length(PROVINCE_NAME), FUN = function(r_idx)   
  
  weighted_age_r = terra::rast(paste0(path_STOCK, PROVINCE_NAME[r_idx], "_Age_ECWeighted.tif"))
)
weighted_age_kor = do.call("mosaic", weighted_age_rs)
age_classified_kor_r = terra::classify(weighted_age_kor, age_year_v)
levels(age_classified_kor_r) =  data.frame(ID = 0:(length(age_year_v) -2),
                                       label =age_label)

p_kor <- ggplot() +
  annotation_map_tile(type = "cartolight", zoomin = 0, alpha = 0.8) +  # Add OSM basemap
  geom_spatraster(data = age_classified_kor_r) +
  scale_fill_manual(
    values = age_col,
    na.value = NA,
    name = "Age of Embodied Carbon"
  ) +
  coord_sf( ) +
  theme_minimal()

  # Save output
  png(paste0("../Output/comparison_Korea_age.png"), width = 2400, height = 1800, res = 150)
  print(p_kor)
  dev.off()
  

 
for(r_idx in 1:length(PROVINCE_NAME)) {
  
  REGION_NAME = PROVINCE_NAME[r_idx]
  
  weighted_age_r = terra::rast(paste0(path_STOCK, REGION_NAME, "_Age_ECWeighted.tif"))
  
  weighted_age_r = crop_center(weighted_age_r, crop_percent = 0.75)
  age_classified_r = terra::classify(weighted_age_r, age_year_v)
   
  levels(age_classified_r) =  data.frame(ID = 0:(length(age_year_v) -2),
                                         label =age_label)
  
  # ggplot() +
  #   geom_spatraster(data = weighted_age_r)  +
  #   scale_fill_cross_blended_c   (na.value = NA) +  # or scale_fill_viridis_d() for discrete
  #   
  # coord_sf()  + 
  #  theme_minimal()
  
  
  
  # Plot raster with OSM basemap underneath
  p <- ggplot() +
    annotation_map_tile(type = "cartolight", zoomin = 0, alpha = 0.8) +  # Add OSM basemap
    geom_spatraster(data = age_classified_r) +
    scale_fill_manual(
      values = age_col,
      na.value = NA,
      name = "Age of Embodied Carbon"
    ) +
    coord_sf( ) +
    theme_minimal()
  
  # Save output
  png(paste0("../Output/comparison_", REGION_NAME, "_age.png"), width = 2400, height = 1800, res = 150)
  print(p)
  dev.off()
  plots[[r_idx]] <- p 
}
 
 
  
  # Remove legends from all plots
  plots_no_legend <- lapply(plots, function(p) p + theme(legend.position = "none"))
  
  # Create a single dummy plot to extract the shared legend
  legend_plot <- plots[[1]] + theme(legend.position = "bottom")
  legend <- get_legend(legend_plot)
  
 
  # Use the original plots with legends
  final_plot <- wrap_plots(plots, ncol = 4, nrow = 5) +
    plot_layout(guides = "collect") & 
    theme(legend.position = "bottom")
  
# Save as PDF
pdf("../Output/comparison_korea_age.pdf", width = 20, height = 24)
print(final_plot)
dev.off()




ResidArea_Diff_type = Diff_region_df[, 7:11] %>% t


rownames(ResidArea_Diff_type) <- ARCHETYPE_long_v 
colnames(ResidArea_Diff_type) <- PROVINCE_NAME

# Convert to long format
df_long <- as.data.frame(ResidArea_Diff_type) %>%
  mutate(Category = rownames(.)) %>%
  pivot_longer(cols = -Category, names_to = "Region", values_to = "Value")
df_long$Region <- factor(df_long$Region, levels = PROVINCE_NAME)
df_long$Category <- factor(df_long$Category, levels = ARCHETYPE_long_v)

df_long$Value = df_long$Value / 1E6

# ggplot2 barplot
p1 <- ggplot(df_long, aes(x = Category, y = Value, fill = Region)) +
  geom_bar(stat = "identity",position =position_dodge(width = 0.9),  # spacing between groups
           width = 0.7) +           
  xlab("Building Archetype") +
  ylab("Residential Floor Area Difference (mil. m2)") +
  scale_fill_manual(values = PROVINCE_COL) +
  theme_minimal()



ggsave(
  filename = "../Output/Regional_Differences_ResidNetArea.png",
  plot = grid.arrange(p1,ncol = 1),
  device = png,
  width = 12,
  height = 6,
  units = "in",
  dpi = 300
)



Resid_Concrete_type = Diff_region_df[, 12:16] %>% t
rownames(Resid_Concrete_type) <- ARCHETYPE_long_v 
colnames(Resid_Concrete_type) <- PROVINCE_NAME
# Convert to long format
df_concrete <- as.data.frame(Resid_Concrete_type) %>%
  mutate(Category = rownames(.)) %>%
  pivot_longer(cols = -Category, names_to = "Region", values_to = "Value")
df_concrete$Region <- factor(df_concrete$Region, levels = PROVINCE_NAME)
df_concrete$Category <- factor(df_concrete$Category, levels = ARCHETYPE_long_v)

df_concrete$Value = df_concrete$Value / 1E3 /1E6

# ggplot2 barplot
p_concrete <- ggplot(df_concrete, aes(x = Category, y = Value, fill = Region)) +
  geom_bar(stat = "identity",position =position_dodge(width = 0.9),  # spacing between groups
           width = 0.7) +           
  xlab("Building Archetype") +
  ylab("Concrete Stock Increase (mil. )") +
  scale_fill_manual(values = PROVINCE_COL) +
  theme_minimal()
p_concrete


Resid_Steel_type = Diff_region_df[, 17:21] %>% t
rownames(Resid_Steel_type) <- ARCHETYPE_long_v 
colnames(Resid_Steel_type) <- PROVINCE_NAME
# Convert to long format
df_steel<- as.data.frame(Resid_Steel_type) %>%
  mutate(Category = rownames(.)) %>%
  pivot_longer(cols = -Category, names_to = "Region", values_to = "Value")
df_steel$Region <- factor(df_steel$Region, levels = PROVINCE_NAME)
df_steel$Category <- factor(df_steel$Category, levels = ARCHETYPE_long_v)

df_steel$Value = df_steel$Value / 1E3 /1E6

# ggplot2 barplot
p_steel <- ggplot(df_steel, aes(x = Category, y = Value, fill = Region)) +
  geom_bar(stat = "identity",position =position_dodge(width = 0.9),  # spacing between groups
           width = 0.7) +           
  xlab("Building Archetype") +
  ylab("Steel Stock Increase (mil. ton)") +
  scale_fill_manual(values = PROVINCE_COL) +
  theme_minimal()
p_steel



ggsave(
  filename = "../Output/Regional_Differences_ResidConcrete_Steel.png",
  plot = grid.arrange(p_concrete, p_steel, ncol = 1),
  device = png,
  width = 12,
  height = 12,
  units = "in",
  dpi = 300
)




Resid_Concrete_type = Stock_region_df[, 44:48] %>% t
rownames(Resid_Concrete_type) <- ARCHETYPE_long_v 
colnames(Resid_Concrete_type) <- PROVINCE_NAME
# Convert to long format
df_concrete <- as.data.frame(Resid_Concrete_type) %>%
  mutate(Category = rownames(.)) %>%
  pivot_longer(cols = -Category, names_to = "Region", values_to = "Value")
df_concrete$Region <- factor(df_concrete$Region, levels = PROVINCE_NAME)
df_concrete$Category <- factor(df_concrete$Category, levels = ARCHETYPE_long_v)

df_concrete$Value = df_concrete$Value / 1E3 /1E6 

# ggplot2 barplot
p_concrete2 <- ggplot(df_concrete, aes(x = Category, y = Value, fill = Region)) +
  geom_bar(stat = "identity",position =position_dodge(width = 0.9),  # spacing between groups
           width = 0.7) +           
  xlab("Building Archetype") +
  ylab("Concrete Stock (mil. )") +
  scale_fill_manual(values = PROVINCE_COL) +
  theme_minimal()
p_concrete2


Resid_Steel_type = Stock_region_df[, 49:53] %>% t
rownames(Resid_Steel_type) <- ARCHETYPE_long_v 
colnames(Resid_Steel_type) <- PROVINCE_NAME
# Convert to long format
df_steel<- as.data.frame(Resid_Steel_type) %>%
  mutate(Category = rownames(.)) %>%
  pivot_longer(cols = -Category, names_to = "Region", values_to = "Value")
df_steel$Region <- factor(df_steel$Region, levels = PROVINCE_NAME)
df_steel$Category <- factor(df_steel$Category, levels = ARCHETYPE_long_v)

df_steel$Value = df_steel$Value / 1E3 /1E6 

# ggplot2 barplot
p_steel2 <- ggplot(df_steel, aes(x = Category, y = Value, fill = Region)) +
  geom_bar(stat = "identity",position =position_dodge(width = 0.9),  # spacing between groups
           width = 0.7) +           
  xlab("Building Archetype") +
  ylab("Steel Stock (mil. ton)") +
  scale_fill_manual(values = PROVINCE_COL) +
  theme_minimal()
p_steel2


ggsave(
  filename = "../Output/Regional_ResidConcrete_Steel.png",
  plot = grid.arrange(p_concrete2, p_steel2, ncol = 1),
  device = png,
  width = 12,
  height = 12,
  units = "in",
  dpi = 300
)






# Area gap
sum(Stock_region_df$TotalNetArea_gf - Stock_region_df$TotalNetArea_Baseline) / sum( Stock_region_df$TotalNetArea_Baseline)
# sum(Stock_region_df$ResidNetArea_gf - Stock_region_df$ResidNetArea_Baseline) / sum( Stock_region_df$ResidNetArea_Baseline)





Stock_region_m = as.matrix(Stock_region_df)



rownames(Stock_region_df) = PROVINCE_NAME


vol_rdiff = (Stock_region_df[,"TotalVol_gf"] - Stock_region_df[,"TotalVol_base"] ) / Stock_region_df[,"TotalVol_base"] * 100


totalnetarea_diff = (Stock_region_df[,"TotalNetArea_gf"] - Stock_region_df[,"TotalNetArea_Baseline"] )
totalnetarea_rdiff = totalnetarea_diff / Stock_region_df[,"TotalNetArea_Baseline"] * 100

residnetarea_diff = (Stock_region_df[,"ResidNetArea_gf"] - Stock_region_df[,"ResidNetArea_Baseline"] )
residnetarea_rdiff = residnetarea_diff / Stock_region_df[,"ResidNetArea_Baseline"] * 100


steel_rdiff = (Stock_region_df[,"Steel_gf"] - Stock_region_df[,"Steel_base"] ) / Stock_region_df[,"Steel_base"] * 100

concrete_diff = (Stock_region_df[,"Concrete_gf"] - Stock_region_df[,"Concrete_base"] )/ 1E3 / 1E6
concrete_rdiff = concrete_diff / (Stock_region_df[,"Concrete_base"] / 1E3 / 1E6) * 100


steel_diff = t(Stock_region_df$Steel_gf - Stock_region_df$Steel_base)/ 1E3 / 1E6
steel_diff = steel_diff %>% as.numeric
steel_rdiff = steel_diff / (Stock_region_df[,"Steel_base"] / 1E3 / 1E6) * 100



names(concrete_diff) = PROVINCE_NAME
names(steel_diff) = PROVINCE_NAME
names(totalnetarea_rdiff) = PROVINCE_NAME
names(residnetarea_rdiff) = PROVINCE_NAME
names(totalnetarea_diff) = PROVINCE_NAME
names(residnetarea_diff) = PROVINCE_NAME
names(concrete_rdiff) = PROVINCE_NAME
names(steel_rdiff) = PROVINCE_NAME



vol_rdiff_sorted = sort(vol_rdiff, decreasing = T)
totalnetarea_diff_sorted = sort(totalnetarea_diff, decreasing = T)
totalnetarea_rdiff_sorted = sort(totalnetarea_rdiff, decreasing = T)
residnetarea_diff_sorted = sort(residnetarea_diff, decreasing = T)
residnetarea_rdiff_sorted = sort(residnetarea_rdiff, decreasing = T)


concrete_rdiff_sorted = sort(concrete_rdiff, decreasing = T)
concrete_diff_sorted = sort(concrete_diff, decreasing = T)


steel_rdiff_sorted = sort(steel_rdiff, decreasing = T)
steel_diff_sorted = sort(steel_diff, decreasing = T)


Stock_region_df_out = cbind(Stock_region_df, vol_rdiff= as.numeric(vol_rdiff), residnetarea_rdiff = as.numeric(residnetarea_rdiff),concrete_rdiff= as.numeric(concrete_rdiff), steel_rdiff = as.numeric(steel_rdiff))
Stock_region_df_out = rbind(Stock_region_df_out, colMeans(Stock_region_df_out))

# openxlsx::write.xlsx(Stock_region_df_out, file = paste0("../Output/Stock_region_df_out_", Sys.Date(), ".xlsx"), rowNames=T)




 




png("../Output/comparison_korea_2023_area_diff.png", width = 2800, height = 1000, res = 150, pointsize = 20)

par(mfrow=c(1,3), mar=c(6, 4,4,2))

# barplot(residnetearea_diff_sorted / 1E6, main = "Total Gross Floor Area", ylab = "Change (mil. m2)", ylim=c(0, 200),  las=2)
# barplot(residnetearea_rdiff_sorted, main = "Total Gross Floor Area", ylab = "Change (%)", ylim=c(0,60), las=2)
# 
# barplot(totalnetearea_diff_sorted / 1E6, main = "Net Building Area", ylab = "Change (mil. m2)", ylim=c(0, 350),  las=2)
# barplot(totalnetearea_rdiff_sorted, main = "Net Building Area", ylab = "Change (%)", ylim=c(0,60), las=2)


other_netarea_diff = totalnetarea_diff - residnetarea_diff

df1 = cbind(other_netarea_diff, residnetarea_diff)
df1_sorted = df1[order(totalnetarea_diff, decreasing = T),] %>% t


barplot(df1_sorted / 1E6,  beside=F, main = "Gross Floor Area Change", ylab = "Change (mil. m2)", ylim=c(0, 350),  las=2, col = col_use)
legend("topright", legend = c("Residential", "Other"), cex=1.5, col = col_use, pch=15, bty = "n")


df1_pc = apply(df1, MARGIN = 2, FUN = function(x) x / pop_v)
df1_pc_sorted = df1_pc[order(rowSums(df1_pc), decreasing = T),] %>% t

barplot(df1_pc_sorted,  beside=F, main = "Per Capita Gross Floor Area Change", ylab = "Change (m2)", ylim=c(0,60),  las=2, col = col_use)
legend("topright", legend = c("Residential", "Other"), cex=1.5, col = col_use, pch=15, bty = "n")


# barplot(totalnetarea_rdiff_sorted, main = "Total Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)
# barplot(residnetarea_rdiff_sorted, main = "Residential Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)


dev.off()




sum(Stock_region_df$TotalNetArea_gf) / sum(pop_v )


png("../Output/comparison_korea_2023_per_capita.png", width = 2000, height =1000, res = 150, pointsize = 20)

par(mfrow=c(1,2), mar=c(6, 4,4,2), xpd=F)


floor_per_capita = Stock_region_df$ResidNetArea_gf_over / pop_v 


concrete_per_capita = Stock_region_df$Concrete_gf / pop_v / 1E3

steel_per_capita = Stock_region_df$Steel_gf / pop_v / 1E3

names(floor_per_capita) = names(concrete_per_capita) = names(steel_per_capita) = PROVINCE_NAME
floor_per_capita_sorted = floor_per_capita[order(floor_per_capita, decreasing = T)] 
concrete_per_capita_sorted = concrete_per_capita[order(concrete_per_capita, decreasing = T)] 
steel_per_capita_sorted = steel_per_capita[order(steel_per_capita, decreasing = T)] 

# combined_stock =  cbind(concrete_per_capita, steel_per_capita)
# combined_stock_sorted = combined_stock[order(concrete_per_capita, decreasing = T),] %>% t

# barplot(floor_per_capita_sorted,  beside=F, main = "Per Capita Floor Space", ylab = "Over Residential Floor Space (m2 per capita)", ylim=c(4,120),  las=2, col = col_floor, xpd=F)

barplot(concrete_per_capita_sorted,  beside=F, main = "Per Capita Concrete Stock", ylab = "Concrete Stock (ton per capita)", ylim=c(80,220),  las=2, col = col_concrete, xpd=F)

barplot(steel_per_capita_sorted,  beside=F, main = "Per Capita Steel Stock", ylab = "Structural Steel and Rebar (ton per capita)", ylim=c(4, 14),  las=2, col = col_steel, xpd=F)

# barplot(steel_per_capita_sorted,  beside=F, main = "Per Capita Steel Stock", ylab = "Structural Steel and Rebar (ton per capita)", ylim=c(4, 14),  las=2, col = col_steel, xpd=F)


dev.off()






png("../Output/comparison_korea_2023_gov_gf.png", width = 2000, height = 800, res = 150, pointsize = 15)

par(mfrow=c(1,3), mar=c(6, 4,4,2))


floor_gf = Stock_region_df$TotalNetArea_gf  /1E6
floor_gov = Stock_region_df$MART_NetArea_gov    /1E6

sum(floor_gov / pop_v) / sum(floor_gf / pop_v)
sum(floor_base / pop_v) / sum(floor_gf / pop_v)

floor_base = Stock_region_df$ResidNetArea_Baseline   /1E6

table(floor_base < floor_gov)

mean((floor_gf - floor_base) / floor_base)
sum(floor_gf - floor_base) / sum(floor_base)

# floor_per_capita_gf > floor_per_capita_over_gf 
 
floor_diff = floor_gf - floor_gov 

names(floor_gf) =  PROVINCE_NAME
names(floor_gov) =  PROVINCE_NAME

names(floor_diff) =  PROVINCE_NAME

df1 = cbind(floor_gov, floor_diff)
df1_sorted = df1[order(floor_gf, decreasing = T),] %>% t


barplot(df1_sorted[,],  beside=F, main = "Total Floorspace", ylab = "Gross Floorspace (mil. m2)", ylim=c(0, 2100),  las=2, col = 2:3)

legend("topright", legend = c( "Gap-filled", "Official"), cex=1.5, col = 3:2, pch=15, bty = "n")


 
df1_pc = apply(df1, MARGIN = 2, FUN = function(x) x / pop_v) * 1E6
df1_pc_sorted = df1_pc[order((floor_gf / pop_v), decreasing = T),] %>% t


(sum(df1_pc) - sum(df1_pc[,1])) /  sum(df1_pc[,1])

barplot(df1_pc_sorted,  beside=F, main = "Per Capita Total Floorspace", ylab = "Gross Floorspace (m2 per capita)", ylim=c(0, 200),  las=2, col = 2:3)

legend("topright", legend = c( "Gap-filled", "Official"), cex=1.5, col = 3:2, pch=15, bty = "n")




df1 = cbind(floor_gf_over, floor_diff1)
df1_sorted = df1[order(floor_gf, decreasing = T),] %>% t



df1_pc = apply(df1, MARGIN = 2, FUN = function(x) x / pop_v) * 1E6
df1_pc_sorted = df1_pc[order(rowSums(df1_pc), decreasing = T),] %>% t

(sum(df1_pc) - sum(df1_pc[,1])) /  sum(df1_pc[,1])

barplot(df1_pc_sorted,  beside=F, main = "Per Capita Residential Floorspace", ylab = "Residential Gross Floorspace (m2 per capita)", ylim=c(0,150),  las=2, col = 1:3, xpd=F)
# legend("topright", legend = rev(c("Official (aspatial)", "Baseline (spatial)", "Gap-filled (spatial)")), cex=1.5, col = 3:1, pch=15, bty = "n")
# 
legend("topright", legend = rev(c("Aboveground)", "Underground")), cex=1.5, col = 2:1, pch=15, bty = "n")

# barplot(totalnetarea_rdiff_sorted, main = "Total Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)
# barplot(residnetarea_rdiff_sorted, main = "Residential Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)


dev.off()









png("../Output/comparison_korea_2023_over_per_capita.png", width = 2000, height = 800, res = 150, pointsize = 15)

par(mfrow=c(1,3), mar=c(6, 4,4,2))
 


floor_gf_over = Stock_region_df$ResidNetArea_gf_over  /1E6
floor_gf = Stock_region_df$ResidNetArea_gf  /1E6
floor_gf_under = floor_gf - floor_gf_over 

sum(floor_gf_under / pop_v) / sum(floor_gf / pop_v)

floor_base = Stock_region_df$ResidNetArea_Baseline   /1E6
floor_gf_martyn  = Stock_region_df$ResidNetArea_gf_MARTYN    /1E6


 
mean((floor_gf - floor_base) / floor_base)
sum(floor_gf - floor_base) / sum(floor_base)

# floor_per_capita_gf > floor_per_capita_over_gf 
floor_diff2 = floor_gf - floor_base 
 
floor_diff1 = floor_gf - floor_gf_over 

names(floor_gf) =  PROVINCE_NAME
names(floor_base) =  PROVINCE_NAME

names(floor_diff1) =  PROVINCE_NAME

df2 = cbind(floor_base, floor_diff2)
df2_sorted = df2[order(floor_gf, decreasing = T),] %>% t

 
barplot(df2_sorted[,],  beside=F, main = "Residential Floorspace", ylab = "Gross Floorspace (mil. m2)", ylim=c(0, 1100),  las=2, col = 2:3)

legend("topright", legend = rev(c( "Baseline", "Gap-fill")), cex=1.5, col = 3:2, pch=15, bty = "n")


sum(Stock_region_df$ResidNetArea_gf) / sum(pop_v)
sum(Stock_region_df$ResidNetArea_Baseline) / sum(pop_v)

df2_pc = apply(df2, MARGIN = 2, FUN = function(x) x / pop_v) * 1E6
df2_pc_sorted = df2_pc[order(rowSums(df2_pc), decreasing = T),] %>% t


(sum(df2_pc) - sum(df2_pc[,1])) /  sum(df2_pc[,1])

barplot(df2_pc_sorted,  beside=F, main = "Per Capita Residential Floorspace", ylab = "Gross Floorspace (m2 per capita)", ylim=c(0, 150),  las=2, col = 2:3)

legend("topright", legend = rev(c( "Baseline", "Gap-fill")), cex=1.5, col = 3:2, pch=15, bty = "n")




df1 = cbind(floor_gf_over, floor_diff1)
df1_sorted = df1[order(floor_gf, decreasing = T),] %>% t



df1_pc = apply(df1, MARGIN = 2, FUN = function(x) x / pop_v) * 1E6
df1_pc_sorted = df1_pc[order(rowSums(df1_pc), decreasing = T),] %>% t

(sum(df1_pc) - sum(df1_pc[,1])) /  sum(df1_pc[,1])

barplot(df1_pc_sorted,  beside=F, main = "Per Capita Residential Floorspace", ylab = "Residential Gross Floorspace (m2 per capita)", ylim=c(0,150),  las=2, col = 1:3, xpd=F)
# legend("topright", legend = rev(c("Official (aspatial)", "Baseline (spatial)", "Gap-filled (spatial)")), cex=1.5, col = 3:1, pch=15, bty = "n")
# 
legend("topright", legend = rev(c("Aboveground)", "Underground")), cex=1.5, col = 2:1, pch=15, bty = "n")

# barplot(totalnetarea_rdiff_sorted, main = "Total Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)
# barplot(residnetarea_rdiff_sorted, main = "Residential Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)


dev.off()





png("../Output/comparison_korea_2023_over.png", width = 2000, height = 1200, res = 150, pointsize = 15)

par(mfrow=c(1,2), mar=c(6, 4,4,2))

# barplot(residnetearea_diff_sorted / 1E6, main = "Total Gross Floor Area", ylab = "Change (mil. m2)", ylim=c(0, 200),  las=2)
# barplot(residnetearea_rdiff_sorted, main = "Total Gross Floor Area", ylab = "Change (%)", ylim=c(0,60), las=2)
# 
# barplot(totalnetearea_diff_sorted / 1E6, main = "Net Building Area", ylab = "Change (mil. m2)", ylim=c(0, 350),  las=2)
# barplot(totalnetearea_rdiff_sorted, main = "Net Building Area", ylab = "Change (%)", ylim=c(0,60), las=2)

floor_gf_over = Stock_region_df$ResidNetArea_gf_over  /1E6
floor_gf = Stock_region_df$ResidNetArea_gf  /1E6

# floor_per_capita_gov = Stock_region_df$MART_NetArea_gov   /1E6
 

# floor_per_capita_gf > floor_per_capita_over_gf 

floor_diff1 = floor_gf - floor_gf_over 
 
names(floor_diff1) =  PROVINCE_NAME

df1 = cbind(floor_gf_over, floor_diff1)
df1_sorted = df1[order(floor_gf, decreasing = T),] %>% t


barplot(df1_sorted,  beside=F, main = "Residential Floorspace", ylab = "Residential Gross Floorspace (mil. m2)", ylim=c(0, 1100),  las=2, col = 1:3)
legend("topright", legend = rev(c("Residential (Overground)", "Residential (Underground)")), cex=1.5, col = 2:1, pch=15, bty = "n")


df1_pc = apply(df1, MARGIN = 2, FUN = function(x) x / pop_v) * 1E6
df1_pc_sorted = df1_pc[order(rowSums(df1_pc), decreasing = T),] %>% t

barplot(df1_pc_sorted,  beside=F, main = "Per Capita Residential Floorspace", ylab = "Residential Gross Floorspace (m2 per capita)", ylim=c(0,150),  las=2, col = 1:3, xpd=F)
# legend("topright", legend = rev(c("Official (aspatial)", "Baseline (spatial)", "Gap-filled (spatial)")), cex=1.5, col = 3:1, pch=15, bty = "n")
# 
legend("topright", legend = rev(c("Residential (Overground)", "Residential (Underground)")), cex=1.5, col = 2:1, pch=15, bty = "n")

# barplot(totalnetarea_rdiff_sorted, main = "Total Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)
# barplot(residnetarea_rdiff_sorted, main = "Residential Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)


dev.off()







## treemap 
# 
# resi vs non-resi 
# under vs over 
# 
# floor_per_capita_gf_under = floor_per_capita_gf - floor_per_capita_gf_over
# 
# 




# concrete_per_area = Stock_region_df$Concrete_gf / Stock_region_df$TotalBuildingArea_MART / 1E3
concrete_per_area = Stock_region_df$Concrete_gf / Stock_region_df$TotalPolygonArea / 1E3
# concrete_per_area = Stock_region_df$Concrete_gf / Stock_region_df$/ 1E3
names(concrete_per_area) = PROVINCE_NAME
concrete_per_area_sorted = concrete_per_area[order(concrete_per_area, decreasing = T)] 

steel_per_area = Stock_region_df$Steel_gf / Stock_region_df$TotalPolygonArea/ 1E3
names(steel_per_area) = PROVINCE_NAME
steel_per_area_sorted = steel_per_area[order(steel_per_area, decreasing = T)] 




png("../Output/comparison_korea_2023_stock_per_area.png", width = 2000, height =2000, res = 150, pointsize = 20)

par(mfrow=c(2,2), mar=c(6, 4,4,2))



barplot(concrete_per_area_sorted,  beside=F, main = "Concrete Stock per Footprint (ton/m2)", ylab = "Concrete Stock (ton/m2)", ylim=c(0,15),  las=2, col = col_concrete)
barplot(steel_per_area_sorted,  beside=F, main = "Steel Stock per Footprint (ton/m2)", ylab = "Concrete Stock (ton/m2)", ylim=c(0,0.8),  las=2, col = col_steel)



# concrete_per_area = Stock_region_df$Concrete_gf / Stock_region_df$TotalBuildingArea_MART / 1E3
concrete_per_land = Stock_region_df$Concrete_gf / area_v  / 1E3 /1E6
# concrete_per_area = Stock_region_df$Concrete_gf / Stock_region_df$/ 1E3
names(concrete_per_land) = PROVINCE_NAME
concrete_per_land_sorted = concrete_per_land[order(concrete_per_land, decreasing = T)] 

steel_per_land = Stock_region_df$Steel_gf / area_v / 1E3 /1E6
names(steel_per_land) = PROVINCE_NAME
steel_per_land_sorted = steel_per_land[order(steel_per_land, decreasing = T)] 


barplot(concrete_per_land_sorted,  beside=F, main = "Concrete Stock per Unit of Total Land Area", ylab = "Concrete Stock (ton/m2)", ylim=c(0,2),  las=2, col = col_concrete)
barplot(steel_per_land_sorted,  beside=F, main = "Steel Stock per Unit of Total Land Area", ylab = "Concrete Stock (ton/m2)", ylim=c(0, 0.12),  las=2, col = col_steel)



# legend("topright", legend = c("Residential", "Other"), cex=1.5, col = col_concrete:3, pch=15, bty = "n")


# barplot(totalnetarea_rdiff_sorted, main = "Total Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)
# barplot(residnetarea_rdiff_sorted, main = "Residential Gross Floor Area Changes", ylab = "Change (%)", ylim=c(0,60), las=2)


dev.off()




png("../Output/comparison_korea_2023_stock.png", width = 1900, height = 2000, res = 150, pointsize = 20)
par(mfrow=c(2,2), mar=c(6, 4,4,2))

# barplot(netearea_diff_sorted, main = "Net Building Area", ylab = "Change (%)", ylim=c(0,200), las=2)
barplot(concrete_diff_sorted, main = "Concrete Material", ylab = "Change (million ton)", ylim=c(0, 30), las=2, col = "darkgreen")
barplot(steel_diff_sorted, main = "Structural Steel and Rebar", ylab = "Change (million ton)", ylim=c(0,2), , las=2, col = "darkred")

barplot(concrete_rdiff_sorted, main = "Concrete Material", ylab = "Change (%)", ylim=c(0,20),  las=2)


barplot(steel_rdiff_sorted, main = "Structural Steel and Bar", ylab = "Change (%)", ylim=c(0,20), las=2)

dev.off()


totalnetarea_diff_percapita = totalnetarea_diff/pop_v
totalnetarea_diff_percapita_sorted = sort(totalnetarea_diff_percapita, decreasing = T)

concrete_diff_percapita = concrete_diff/pop_v
concrete_diff_percapita_sorted = sort(concrete_diff_percapita, decreasing = T)

steel_diff_percapita = steel_diff/pop_v
steel_diff_percapita_sorted = sort(steel_diff_percapita, decreasing = T)


png("../Output/comparison_korea_2023_percapita.png", width = 1900, height = 2000, res = 150, pointsize = 20)
par(mfrow=c(2,2), mar=c(6, 4,4,2))

barplot(totalnetarea_diff_percapita_sorted, main = "Net Building Area", ylab = "Per Capita Change (m2)", ylim=c(0,60), las=2)
barplot(concrete_diff_percapita_sorted * 1E6, main = "Concrete Material", ylab = "Per Capita Change (ton)", las=2, col = "darkgreen", , ylim=c(0,70))
barplot(steel_diff_percapita_sorted  * 1E6, main = "Structural Steel and Rebar", ylab = "Per Capita Change (ton)", ylim=c(0,3), , las=2, col = "darkred")


dev.off()








pdf("../Output/comparison_korea_2023_boxplot.pdf", width = 12, height = 8)
par(mfrow=c(2,2))
boxplot(Stock_region_m[,c(1, 2)] , main = "Volume", ylab = "m3", names = NMS)
boxplot(Stock_region_m[,c(3, 4)] / 1E4, main = "Total Net Area", ylab = "ha", names = NMS)
boxplot(Stock_region_m[,c(5, 6, 7)] / 1E4, main = "Resid Net Area", ylab = "ha")


boxplot(Stock_region_m[,c(8, 9)] / 1E3, main = "Concrete Material", ylab = "ton", log="y", names = NMS)
boxplot(Stock_region_m[,c(10, 11)] / 1E3, main = "Strutural Steel and Bar", ylab = "ton", log="y", names = NMS)

barplot(Stock_region_m[,c(1, 2)], main = "Volume", ylab = "m3", beside=T, log="y", col =PROVINCE_COL)
legend("topright", legend = PROVINCE_NAME, col = PROVINCE_COL, pch=15)



barplot(Stock_region_m[,c(3,4)], main = "Net Area", ylab = "m2", beside=T, log="y", col =PROVINCE_COL)
legend("topright", legend = PROVINCE_NAME, col = PROVINCE_COL, pch=15)



barplot(t(Stock_region_m[,c(5, 6)]), main = "Concrete", ylab = "kg", beside=T, log="y", col =bar_col, las=2)
legend("topright", legend = bar_leg, col = bar_col, pch=15)


barplot(t(Stock_region_m[,c(8)] - Stock_region_df[,c(7)]), main = "Steel", ylab = "kg", beside=T,  col =bar_col, las=2)

barplot(t(Stock_region_m[,c(7, 8)]), main = "Steel", ylab = "kg", beside=T,  col =bar_col, las=2)
legend("topright", legend = bar_leg, col = bar_col, pch=15)



dev.off()







# 차이나는 이유 분석

# colnames(Stock_region_df)  = c("Vol_base", "Vol_gf", "NetArea_base", "NetArea_gf", "Concrete_base", "Concrete_gf", "Steel_base", "Steel_gf", "Gap_Height", "Gap_NetArea", "Gap_GroFloCo", "Gap_Height_MART", "Gap_NetArea_MART", "Gap_GroFloCo_MART", "N_SHP", "N_MART", paste0("Area1_", ARCHETYPE_long_v), paste0("Area2_", ARCHETYPE_long_v), paste0("MI_Concrete_gf_", ARCHETYPE_long_v), paste0("MI_Steel_gf_", ARCHETYPE_long_v), "NetArea_TitleOnly",  "NetArea_MART" )

Area1_type = Stock_region_df[, make.names(paste0("Area1_", ARCHETYPE_long_v))]
Area2_type = Stock_region_df[, make.names(paste0("Area2_", ARCHETYPE_long_v))]

Area_Diff_Rel_type = (Area2_type - Area1_type) / Area2_type 
Area_Diff_Rel_type = as.matrix(Area_Diff_Rel_type) %>% t
Area_Diff_Rel_type[is.nan(Area_Diff_Rel_type)] = 0

# barplot( (Area_Diff_type), beside=T, col = PROVINCE_COL)


rownames(Area_Diff_Rel_type) <- ARCHETYPE_long_v 
colnames(Area_Diff_Rel_type) <- PROVINCE_NAME

# Convert to long format
df_long <- as.data.frame(Area_Diff_Rel_type) %>%
  mutate(Category = rownames(.)) %>%
  pivot_longer(cols = -Category, names_to = "Region", values_to = "Value")
df_long$Region <- factor(df_long$Region, levels = PROVINCE_NAME)
df_long$Category <- factor(df_long$Category, levels = ARCHETYPE_long_v)

df_long$Value = df_long$Value

# ggplot2 barplot
p1 <- ggplot(df_long, aes(x = Category, y = Value, fill = Region)) +
  geom_bar(stat = "identity",position =position_dodge(width = 0.9),  # spacing between groups
           width = 0.7) +           
  xlab("Building Archetype") +
  ylab("Gross Floor Area Difference (%)") +
  scale_fill_manual(values = PROVINCE_COL) +
  theme_minimal()

Area_Diff_type = (Area2_type - Area1_type)  / 1E6
Area_Diff_type = as.matrix(Area_Diff_type) %>% t
Area_Diff_type[is.nan(Area_Diff_type)] = 0
rownames(Area_Diff_type) <- ARCHETYPE_long_v 
colnames(Area_Diff_type) <- PROVINCE_NAME





# Convert to long format
df_long <- as.data.frame(Area_Diff_type) %>%
  mutate(Category = rownames(.)) %>%
  pivot_longer(cols = -Category, names_to = "Region", values_to = "Value")
df_long$Region <- factor(df_long$Region, levels = PROVINCE_NAME)
df_long$Category <- factor(df_long$Category, levels = ARCHETYPE_long_v)


# ggplot2 barplot
p2 <- ggplot(df_long, aes(x = Category, y = Value, fill = Region)) +
  geom_bar(stat = "identity", position =position_dodge(width = 0.9),  # spacing between groups
           width = 0.7) +                            # spacing between bars within groups
  xlab("Building Archetype") +
  ylab("Gross Floor Area Difference (mil. m2)") +
  scale_fill_manual(values = PROVINCE_COL) +
  theme_minimal()


#### 



png("../Output/GrossFloorArea_Comparison.png", width = 1400, height = 800, pointsize = 30)
par(mfrow = c(1,2))
plot(x=Stock_region_df$ResidNetArea_gf_MARTYN / 1E6, y=Stock_region_df$ResidNetArea_gf/1E6,  xlab = "Gross Floor Area (mil. m2)", ylab = "Gross Floor Area (mil. m2)", main = "Resid GF vs ResidGF by MART  (mil, m2)", xlim= c(0, 1100), pch = 15, col = PROVINCE_COL, ylim=c(0, 1100))
# points(y= Stock_region_df$NetArea_gf / 1E6, x= hl_area_dt$total/1E6, pch = 15, col = 1:17)
abline(a=0, b=1, lty=2)
# legend("bottomright", legend = PROVINCE_NAME, pch = 1:17, col = 1:17)
# Add labels with slight offsets to reduce overlap
text(y= bs_area_dt$Area_Res / 1E6 + 10, x=Stock_region_df$NetArea_MART / 1E6 + 10, 
     labels = PROVINCE_NAME, cex = 0.8, col = 1:17)

plot(y=Stock_region_df$ResidNetArea_gf / 1E6,  x=Stock_region_df$MART_NetArea_gov /1E6,  xlab = "Gross Floor Area (mil. m2)", ylab = "Gross Floor Area (mil. m2)", main = "Official Building Registry vs. Gap-filled in 2023 (mil, m2)", xlim= c(0, 1500), pch = 15, col = PROVINCE_COL, ylim=c(0, 1500))
# points(y= Stock_region_df$NetArea_gf / 1E6, x= hl_area_dt$total/1E6, pch = 15, col = 1:17)
abline(a=0, b=1, lty=2)
# legend("bottomright", legend = PROVINCE_NAME, pch = 1:17, col = 1:17)
# Add labels with slight offsets to reduce overlap
text(y= Stock_region_df$ResidNetArea_gf / 1E6 + 10,  x=Stock_region_df$ResidNetArea_MART / 1E6 + 10, 
     labels = PROVINCE_NAME, cex = 0.8, col = 1:17)
 

# plot(x=Stock_region_df$NetArea_MART / 1E6, y=hl_area_dt$total/1E6,  xlab = "Net area (MART)", ylab = "Net area (HL data  )", main = "Resiential Area (2023; mil m2)", xlim= c(0, 1000), pch = 15, col = 1:17, ylim=c(0, 1000))
# # points(y= Stock_region_df$NetArea_gf / 1E6, x= hl_area_dt$total/1E6, pch = 15, col = 1:17)
# abline(a=0, b=1, lty=2)
# # legend("bottomright", legend = PROVINCE_NAME, pch = 1:17, col = 1:17)
# # Add labels with slight offsets to reduce overlap
# text(x= Stock_region_df$NetArea_MART / 1E6 + 10, y= hl_area_dt$total / 1E6 + 10, 
#      labels = PROVINCE_NAME, cex = 0.8, col = 1:17)

dev.off()


#  
# df <- data.frame(
#   x = Stock_region_df$MART_NetArea_gov  / 1E6,
#   y = Stock_region_df$ResidNetArea_Baseline / 1E6,
#   y2 = Stock_region_df$ResidNetArea_gf  / 1E6,
#   province = PROVINCE_NAME,
#   shape = factor(1:17)
# )
# 
# 
# 
# ggplot(df, aes(x = x, y = y, label = province, shape = shape, color = shape)) +
#   geom_point() +
#   geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
#   geom_text_repel(size = 3) +
#   labs(x = "Net area (MART data, mil m2)", 
#        y = "Net area (Spatial data, mil m2)", 
#        title = "Residential Area (2023)") +
#   theme_minimal()
# 
# 
# ggplot(df, aes(x = x, y = y2, label = province, shape = shape, color = shape)) +
#   geom_point() +
#   geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
#   geom_text_repel(size = 3) +
#   labs(x = "Net area (MART data, mil m2)", 
#        y = "Net area (Spatial data, gap-filled, mil m2)", 
#        title = "Residential Area (2023)") +
#   theme_minimal()
# 
# ggplot(df, aes(x = y, y = y2, label = province, shape = shape, color = shape)) +
#   geom_point() +
#   geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
#   geom_text_repel(size = 3) +
#   labs(x = "Net area (Spatial data, mil m2)", 
#        y = "Net area (Spatial data, gap-filled, mil m2)", 
#        title = "Residential Area (2023)") +
#   theme_minimal()
# 
# a = Stock_region_m[, 3]
# b = Stock_region_m[,4]
# 
# plot((b-a) / a)
# 
# summary((b-a) / a)
# sum(b-a) / sum(a)
# 
# 
# a = Stock_region_m[, 6]
# b = Stock_region_m[,7]
# 
# plot((b-a) / a)
# 
# summary((b-a) / a)
# sum(b-a) / sum(a)
# 
# a = Stock_region_m[, 8]
# b = Stock_region_m[,9]
# 
# sum(b-a) / sum(a)
# 
# plot(a, b)
# abline(a=0, b=1)
# summary((b-a) / a)
# 


sum(steel_diff) / sum(Stock_region_df$Steel_base/ 1E9)
sum(concrete_diff) / sum(Stock_region_df$Concrete_base/ 1E9)

sum(concrete_diff)
sum(steel_diff)
mean(concrete_rdiff)
mean(steel_rdiff)

mean(Stock_region_df[, "Gap_Height"] )
mean(Stock_region_df[, "Gap_NetArea"] )
mean(Stock_region_df[, "Gap_GroFloCo"] )

range(Stock_region_df[, "Gap_GroFloCo_MART"] )
range(Stock_region_df[, "Gap_NetArea_MART"] )
range(Stock_region_df[, "Gap_Height_MART"] )

mean(Stock_region_df[, "Gap_GroFloCo_MART"] )
mean(Stock_region_df[, "Gap_NetArea_MART"] )
mean(Stock_region_df[, "Gap_Height_MART"] )


Stock_region_df$Gap_Records = ((Stock_region_df$N_SHP - Stock_region_df$N_MART) / Stock_region_df$N_SHP)
Stock_region_df$Gap_Records[Stock_region_df$Gap_Records > 1] = 1  
Stock_region_df$Gap_Records[Stock_region_df$Gap_Records < 0] = 0

Stock_gap_df = Stock_region_df[, c("Gap_Height", "Gap_NetArea", "Gap_GroFloCo",  "Gap_Records")] %>% data.frame
colMeans(Stock_gap_df) %>% round(2)

wesanderson::wes_palettes
COL_GAP = wesanderson::wes_palette("AsteroidCity1", n = 4)
NAME_GAP = c("Height", "Net Area", "Ground Floor Count",  "Building Registry")

png("../Output/comparison_korea_2023_gap.png", width = 1600, height = 700, pointsize = 12, res = 150)

par(mfrow=c(1,1), mar=c(6, 4,4,2))

barplot(t(as.matrix(Stock_gap_df[,-4])) * 100, main = "Data Gap (%) in the official building database", ylab = "Gap (%)", ylim=c(0,100), beside = T, names = PROVINCE_NAME, las=2, col = COL_GAP[-4])
legend("topright", legend =NAME_GAP[-4], col = COL_GAP[-4], pch= 15, pt.lwd = 1,pt.bg = "black", bty = "n")

barplot(t(as.matrix(Stock_gap_df[,])) * 100, main = "Data Gap (%) in the official building database", ylab = "Gap (%)", ylim=c(0,100), beside = T, names = PROVINCE_NAME, las=2, col = COL_GAP[])
legend("topright", legend =NAME_GAP[], col = COL_GAP[], pch= 15, pt.lwd = 1,pt.bg = "black", bty = "n")


# barplot(t(as.matrix(Stock_region_df)[, c("N_SHP", "N_MART")]) / 1E6, ylim=c(0,2), main = "Number of Records", beside=T,  ylab = "million", names = PROVINCE_NAME, las=2)
# 
# 
# 
# barplot(Stock_region_df[, "Gap_Height"] * 100, main = "% NA data (Height)", ylab = "Gap (%)", ylim=c(0,100),names = PROVINCE_NAME, las=2)
# barplot(Stock_region_df[, "Gap_NetArea"] * 100, main = "% NA data (Net Building Area)", ylab = "Gap (%)", ylim=c(0,40),names = PROVINCE_NAME, las=2)
# barplot(Stock_region_df[, "Gap_GroFloCo"] * 100, main = "% NA data (Ground Floor Count)", ylab = "Gap (%)", ylim=c(0,40),names = PROVINCE_NAME, las=2)
# 
# 
# barplot(Stock_region_df[, "Gap_Height_MART"] * 100, main = "% NA data (Height)", ylab = "Gap (%)", ylim=c(0,100),names = PROVINCE_NAME, las=2)
# barplot(Stock_region_df[, "Gap_NetArea_MART"] * 100, main = "% NA data (Net Building Area)", ylab = "Gap (%)", ylim=c(0,20),names = PROVINCE_NAME, las=2)
# barplot(Stock_region_df[, "Gap_GroFloCo_MART"] * 100, main = "% NA data (Ground Floor Count)", ylab = "Gap (%)", ylim=c(0,20),names = PROVINCE_NAME, las=2)
# 
# 
# barplot((Stock_region_df[, "Gap_NetArea"] - Stock_region_df[, "Gap_NetArea_MART"]) * 100, main = "% NA data (Net Building Area)", ylab = "Gap (%)", ylim=c(0,50),names = PROVINCE_NAME, las=2) # 30% difference in Chungnam 

dev.off()



 

p1 <- ggplot(Stock_region_df, aes(x = Gap_NetArea * 100, y = concrete_rdiff)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Adds regression line with CI
  labs(x = "Gap in Net Area (%)", y = "Difference in Concrete Material (%)") +
  theme_minimal() +
  stat_regline_equation(
    aes(label = paste(..eq.label.., ..adj.rr.label.., sep = "~~~~")),
    label.x = 10, label.y = max(concrete_rdiff, na.rm = TRUE) * 0.9
  )  + 
  geom_text_repel(  # Replaces geom_text for automatic label positioning
    aes(label = PROVINCE_NAME),  # Assuming 'Province' column exists
    size = 3,
    box.padding = 0.5,  # Adjust spacing around labels
    max.overlaps = Inf,  # Show all labels (reduce number if too crowded)
    segment.color = "gray",  # Connector line color
    min.segment.length = 0.2  # Shortest connector line
  ) 

p2 <- ggplot(Stock_region_df, aes(x = Gap_NetArea * 100, y = residnetarea_rdiff)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Adds regression line with CI
  labs(x = "Gap in Net Area (%)", y = "Difference in Net Area (%)") +
  theme_minimal() +
  stat_regline_equation(
    aes(label = paste(..eq.label.., ..adj.rr.label.., sep = "~~~~")),
    label.x = 10, label.y = max(residnetarea_rdiff, na.rm = TRUE) * 0.9
  )  + 
  geom_text_repel(  # Replaces geom_text for automatic label positioning
    aes(label = PROVINCE_NAME),  # Assuming 'Province' column exists
    size = 3,
    box.padding = 0.5,  # Adjust spacing around labels
    max.overlaps = Inf,  # Show all labels (reduce number if too crowded)
    segment.color = "gray",  # Connector line color
    min.segment.length = 0.2  # Shortest connector line
  ) 


p3 <- ggplot(Stock_region_df, aes(x = Gap_NetArea * 100, y = steel_rdiff)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Adds regression line with CI
  labs(x = "Gap in Net Area (%)", y = "Difference in Structural Steel and Bar (%)") +
  theme_minimal() +
  stat_regline_equation(
    aes(label = paste(..eq.label.., ..adj.rr.label.., sep = "~~~~")),
    label.x = 10, label.y = max(steel_rdiff, na.rm = TRUE) * 0.9
  )  + 
  geom_text_repel(  # Replaces geom_text for automatic label positioning
    aes(label = PROVINCE_NAME),  # Assuming 'Province' column exists
    size = 3,
    box.padding = 0.5,  # Adjust spacing around labels
    max.overlaps = Inf,  # Show all labels (reduce number if too crowded)
    segment.color = "gray",  # Connector line color
    min.segment.length = 0.2  # Shortest connector line
  ) 


# Create the plots (p1, p2, p3 as you've defined above)
# [Your existing plot code here]

# Save to PDF with controlled layout
ggsave(
  filename = "../Output/Regional_Differences_clean.png",
  plot = grid.arrange(p1, p3, ncol = 2),
  device = png,
  width = 12,
  height = 6,
  units = "in",
  dpi = 300
)


p4 <- ggplot(Stock_region_df, aes(x = Gap_GroFloCo * 100, y = concrete_rdiff)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Adds regression line with CI
  labs(x = "Gap in Ground Floor Count (%)", y = "Difference in Concrete Material (%)") +
  theme_minimal() +
  stat_regline_equation(
    aes(label = paste(..eq.label.., ..adj.rr.label.., sep = "~~~~")),
    label.x = 10, label.y = max(concrete_rdiff, na.rm = TRUE) * 0.9
  )  + 
  geom_text_repel(  # Replaces geom_text for automatic label positioning
    aes(label = PROVINCE_NAME),  # Assuming 'Province' column exists
    size = 3,
    box.padding = 0.5,  # Adjust spacing around labels
    max.overlaps = Inf,  # Show all labels (reduce number if too crowded)
    segment.color = "gray",  # Connector line color
    min.segment.length = 0.2  # Shortest connector line
  ) 

# p5 <- ggplot(Stock_region_df, aes(x = Gap_GroFloCo * 100, y = netearea_rdiff)) +
#   geom_point() +
#   geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Adds regression line with CI
#   labs(x = "Gap in Ground Floor Count (%)", y = "Difference in Net Area (%)") +
#   theme_minimal() +
#   stat_regline_equation(
#     aes(label = paste(..eq.label.., ..adj.rr.label.., sep = "~~~~")),
#     label.x = 10, label.y = max(netearea_rdiff, na.rm = TRUE) * 0.9
#   )  + 
#   geom_text_repel(  # Replaces geom_text for automatic label positioning
#     aes(label = PROVINCE_NAME),  # Assuming 'Province' column exists
#     size = 3,
#     box.padding = 0.5,  # Adjust spacing around labels
#     max.overlaps = Inf,  # Show all labels (reduce number if too crowded)
#     segment.color = "gray",  # Connector line color
#     min.segment.length = 0.2  # Shortest connector line
#   ) 


p6 <- ggplot(Stock_region_df, aes(x = Gap_GroFloCo * 100, y = steel_diff)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +  # Adds regression line with CI
  labs(x = "Gap in Ground Floor Count (%)", y = "Difference in Structural Steel and Bar (%)") +
  theme_minimal() +
  stat_regline_equation(
    aes(label = paste(..eq.label.., ..adj.rr.label.., sep = "~~~~")),
    label.x = 10, label.y = max(steel_diff, na.rm = TRUE) * 0.9
  )  + 
  geom_text_repel(  # Replaces geom_text for automatic label positioning
    aes(label = PROVINCE_NAME),  # Assuming 'Province' column exists
    size = 3,
    box.padding = 0.5,  # Adjust spacing around labels
    max.overlaps = Inf,  # Show all labels (reduce number if too crowded)
    segment.color = "gray",  # Connector line color
    min.segment.length = 0.2  # Shortest connector line
  ) 

ggsave(
  filename = "../Output/Regional_Differences_grofloco.png",
  plot = grid.arrange(p4, p6, ncol = 2),
  device = png,
  width = 12,
  height = 6,
  units = "in",
  dpi = 300
)



Stock_region_df = data.frame(Stock_region_df)

# Fit a model with interaction
model_interaction <- lm(concrete_rdiff ~ Gap_NetArea * Gap_GroFloCo,
                        data = data.frame(Stock_region_df))

# Create a grid of predictor values
pred_grid <- expand.grid(
  Gap_NetArea = seq(min(Stock_region_df$Gap_NetArea),
                    max(Stock_region_df$Gap_NetArea), length.out = 20),
  Gap_GroFloCo = seq(min(Stock_region_df$Gap_GroFloCo),
                     max(Stock_region_df$Gap_GroFloCo), length.out = 20)
)

pred_grid$predicted <- predict(model_interaction, newdata = pred_grid)



# library(plotly)
# plot_ly(data = data.frame(pred_grid), x = ~ Gap_NetArea, y = ~Gap_GroFloCo, z = ~concrete_rdiff,
#         type = "scatter3d", mode = "markers") %>%
#   add_surface(z = ~predicted)
# Convert predicted values to a matrix for the surface
z_matrix <- matrix(pred_grid$predicted, 
                   nrow = length(unique(pred_grid$Gap_NetArea)),
                   ncol = length(unique(pred_grid$Gap_GroFloCo)))


# Create interactive 3D plot
plot_ly(data = pred_grid,  # Use pred_grid directly
        x = ~Gap_NetArea,
        y = ~Gap_GroFloCo,
        z = ~predicted,  # Changed from concrete_rdiff to predicted
        type = "scatter3d",
        mode = "markers",
        name = "Predicted Values") %>%
  add_surface(
    x = ~unique(pred_grid$Gap_NetArea),
    y = ~unique(pred_grid$Gap_GroFloCo),
    z = ~as.matrix(z_matrix),
    colorscale = list(c(0,1), c("gray", "red")),
    opacity = 0.7,
    name = "Regression Surface",
    showscale = TRUE,
    colorbar = list(title = "Predicted<br>Value")
  ) %>% 
  layout(scene = list(
    xaxis = list(title = "Net Area Gap (%)"),
    yaxis = list(title = "Ground Floor Count Gap (%)"),
    zaxis = list(title = "Difference in Concrete Material")
  ))

