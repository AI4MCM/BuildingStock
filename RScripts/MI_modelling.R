library(pdp)

library(corrplot)
library(plotrix)
library(abind)
library(latticeExtra)
library(readxl)
library(dplyr)
library(data.table)
library(ggplot2) 
library(foreach)
library(gridExtra)
library(jtools) # summ()

library(randomForest)
library(ranger)

setwd("~/Dropbox/Sustainable AI/Manuscripts/MI paper/")

### MI data grouping
group_info = read.csv("material_classification.csv", encoding = "Latin") %>% data.table
Encoding(group_info$Group) 
a = group_info$Group

colnames(group_info)[1]  = "Category"

cat_fullnames = unique(group_info$Category)
# cat_names = c("STEEL_V", "CONCRETE_V", "MORTAR_V", "BRICK_V", "INSULATION_V", "OTHER_V")

# as shown in the manuscript 
group_fullnames =c("Interior board", "Glass", "Tile", "Paint", "Insulation", "Block",
                   "Brick", "Mortar", "Cement", "Coarse aggregate", "Fine aggregate",
                   "Wire rod", "Deckplate", "Structural steel", "Reinforcing bar", 
                   "Ready Mixed Concrete")

# type_fullnames = iconv(type_fullnames, from = "ASCII", to = "UTF-8")
# Encoding(iconv(group_info$Group, to = "", from = "UTF-8"))

group_info$Group[(group_info$Group %in% group_fullnames)]
group_info$Group[!(group_info$Group %in% group_fullnames)]
stopifnot(all(group_info$Group %in% group_fullnames))


group_info = group_info[group_info$Material != "Concrete Strength, 40MPa"]  # drop 
# group_info = group_info[group_info$Material != "Lintel"]  # drop 
# Materials by Group 
cols_group_l =tapply(  group_info$Material, INDEX =  group_info$Group, FUN = c)[group_fullnames]


## 43 materials
material_fullnames = unique(group_info$Material)



# plot(1:16, col = rainbow(16), pch=15)

group_col = c("#BF9000", # "Interior board" 
              "#C00000", # "Glass"
              "#000000", # "Tile"                
              "#A9D18E", # "Paint"
              "#FFE699", # "Insulation"           
              "#FFCCFF", # "lightpink", # "Block"               
              "#FF66FF", # "Brick"
              "#43682B", # "Mortar"              
              "#92D050", # "Cement"              
              "#7F6000", # "Coarse aggregate"     
              "#FFC000", # "Fine aggregate"       
              "#1F4E79", # "Wire rod"            
              "#4472C4", #"Deckplate"            
              "#A5A5A5", #"Structural steel"     
              "#ED7D31", #"Reinforcing bar"     
              "#00B0F0"  # "Ready Mixed Concrete" 
)




n_boot = 1E3
N_TREE = 5E2


# Define a function for bootstrap resampling
bootstrap <- function(data, statistic_func, n_bootstrap = n_boot) {
  bootstrap_estimates <- numeric(n_bootstrap)
  
  # Perform bootstrap resampling
  for (i in 1:n_bootstrap) {
    bootstrap_sample <- ifelse(length(data) > 1, sample(x = data, size =  length(data), replace = TRUE), no = data)  # Resample with replacement
    bootstrap_estimates[i] <- statistic_func(bootstrap_sample)
  }
  
  # Bootstrap standard deviation
  bootstrap_sd <- sd(bootstrap_estimates)
  bootstrap_mean <- mean(bootstrap_estimates)
  
  return(list(bootstrap_estimates = bootstrap_estimates, bootstrap_sd = bootstrap_sd,  bootstrap_mean = bootstrap_mean))
}



## Raw data
dt = readxl::read_xlsx("Supplementary materials Table 1-5_corrected_v3.xlsx", sheet = "Sheet2") %>% data.frame


colnames(dt)[colnames(dt) == "Cement..general."] = "Cement"
colnames(dt)[colnames(dt) == "Fine.aggregate..general."] = "Fine.aggregate"
colnames(dt)[colnames(dt) == "Coarse.aggregate..general."] = "Coarse.aggregate"


cols_EC = make.names(colnames(dt)[13:55])

### Data correction
which(dt$Recycled.coarse.aggregate >0 )
dt[65,]
dt[which(dt$Clay.brick >0 ),]

dt[74,]

# 미장에만 사용되어 원고에서 빠짐
dt$Clay.brick = 0
dt$Recycled.coarse.aggregate = 0 

# MF−WL−2018−F29.1 Insulation 
dt[dt$Building.Identifier == "MF-WL-2018-F29.1",]
# DT_STOCK$Insulation[67]
# Phenolic foam 원고 버전 
# 1.18E+02 *  0.02254293


# 
### Conversion 
conversion_kg = readxl::read_xlsx("Supplementary materials Table 1-5_corrected_v3.xlsx", sheet = "conversion")

mat_conversion_names = unique(conversion_kg$Material) %>% make.names

mat_conversion_names[mat_conversion_names %in% cols_EC]
mat_conversion_names[!(mat_conversion_names %in% cols_EC)]

conversion_kg_tb = conversion_kg[, 4] %>% unlist %>%  as.numeric
names(conversion_kg_tb) = mat_conversion_names




DT_perkg = dt
DT_perkg[, mat_conversion_names]  = sapply(mat_conversion_names, FUN = function(x) dt[, x] * conversion_kg_tb[x])
colSums(DT_perkg[, mat_conversion_names])
colSums(DT_perkg[, mat_conversion_names]) * conversion_kg_tb



dt_new_perkg_l = lapply(group_fullnames, FUN = function(gr) {
  mat_v = cols_group_l[[gr]]
  print(gr)
  print(mat_v)
  dt_perkg_tmp = DT_perkg[, make.names(mat_v)]
  
  if (is.null(ncol(dt_perkg_tmp))) { 
    return(dt_perkg_tmp)
  }else { 
    return(rowSums(dt_perkg_tmp, na.rm=T))
  }
})



DT_MI_perkg = do.call(cbind, dt_new_perkg_l) %>% data.table

colnames(DT_MI_perkg) = group_fullnames



write.csv(cbind(Total = rowSums(DT_MI_perkg), DT_MI_perkg), file = "Table_MaterialIntensityByGroup.csv")




barplot_stock = as.matrix(t(DT_MI_perkg))
barplot_stock = barplot_stock[ nrow(barplot_stock):1, ]



function_group = (substr(dt$Building.Identifier, 1, 5))
floor_no =  sub(".*F([0-9]+)\\..*", "\\1", dt$Building.Identifier) %>% as.numeric
floor_group = ifelse(floor_no > 5, "high", "low")
function_floor_group_v = paste0(function_group, "-", floor_group)
# Use rle() to find runs of consecutive words
rle_result <- rle(function_floor_group_v)

n_by_function = rle_result$lengths




# control spaces between bars using function-floor type 
ec_spaces_v = sapply(n_by_function, FUN = function(x) c(rep(1, x-1), 2)) # 
ec_spaces_v = ec_spaces_v%>% unlist
ec_spaces_v = c(1, ec_spaces_v)


### MI plot 

png("Fig_MI_barplot_v4.png", width = 4800, height = 3200, res = 300, pointsize = 15)
par(mar=c(10, 5,1,0), xpd=F)
xpos = barplot(barplot_stock, beside = F, col = rev(group_col),  main = "", xlab = "", ylim=c(0, max(barplot_stock) * 1.23),border = NA, ylab =expression("Material Intensity (kg/m"^2*")"), names = dt$Building.Identifier,, cex.names = 0.7, cex.lab=1.6, cex.axis=1.2, las=2, space = ec_spaces_v[1:79])
# segments(x0 = sum(xpos[7:8])/2, y0 = 0, x1 =  sum(xpos[7:8])/2, y1 = 800, col = "black", lwd = 1, lty=2)
# abline(h=c(200, 400, 600),  lty=2)
segments(x0 = xpos[1], y0 = c(2000, 3000, 4000), x1 = max(xpos), y1 =  c(2000, 3000, 4000), col = "grey", lwd = 1, lty=2)


legend("topleft", group_fullnames, ncol = 2, col = group_col, pch = 15, cex= 1.4, bty = "o")



dev.off()









### Read EPD etc. 

epddt_path = "RCR review_EPD GWP분포(레미콘, 철근, 시멘트, 단열재)_형욱.xlsx"
epd_groups_dt = read_xlsx(epddt_path, sheet = "All")
epd_group_names = unique(epd_groups_dt$Group)
epd_group_names

# group_idx = 4



Material = c("Deformed rebar", "Cement", "Blast furnace slag cement",
             "Extruded Polystyrene", "Expanded polystyrene", "Glass wool", 
             "Mineral wool", "Urethane insulation", "Phenolic foam", 
             "Lightweight foam concrete", "Concrete Strength, 18MPa", 
             "Concrete Strength, 21MPa", "Concrete Strength, 24MPa", 
             "Concrete Strength, 27MPa", "Concrete Strength, 30MPa", "Concrete Strength, 40MPa")

Material_Short = c("Deformed rebar", "Cement", "Blast furnace slag cement",
                   "Extruded Polystyrene", "Expanded polystyrene", "Glass wool", 
                   "Mineral wool", "Urethane insulation", "Phenolic foam", 
                   "Lightweight foam concrete", "18MPa", "21MPa",
                   "24MPa", "27MPa", "30MPa", "40MPa")

cbind(Material, Material_Short)

epd_boot_res = foreach(group_idx = seq_along(epd_group_names)) %do% {
  
  group = epd_group_names[group_idx]
  group_dt = epd_groups_dt %>% filter(Group == group)
  dt_types = unique(group_dt$Type)
  
  
  bootstrap_result_l = foreach(dt_idx = seq_along(dt_types)) %do% {
    
    dt_type = dt_types[dt_idx]
    dt_type_fullname = Material[match(dt_type,  Material_Short)]
    data = group_dt %>% filter(Type == dt_type) 
    
    # stopifnot(length(unique(data$Unit))==1)
    unit_tmp = group_dt$Unit[1]
    
    data = data %>% select(GWP) %>% unlist 
    data =  as.numeric(data)
    
    
    
    # Perform Bootstrap analysis
    bootstrap_result <- bootstrap(data, mean)
    # 
    # mean(data)
    # sd(data)
    # 
    
    
    # Percentile-based 95% confidence interval
    lower_ci <- quantile(bootstrap_result$bootstrap_estimates, 0.025)
    upper_ci <- quantile(bootstrap_result$bootstrap_estimates, 0.975)
    
    
    # Using Scott's rule to choose binwidth
    std_dev <- sd(bootstrap_result$bootstrap_estimates)  # Standard deviation
    # 
    # scott_binwidth <- 3.5 * std_dev * length(bootstrap_result$bootstrap_estimates) ^ (-1/3)
    # scott_binwidth = ifelse (scott_binwidth !=0, yes = scott_binwidth, no = 1)
    # 
    # Calculate Freedman-Diaconis binwidth
    fd_binwidth <- 2 * IQR(bootstrap_result$bootstrap_estimates) / (length(bootstrap_result$bootstrap_estimates)^(1/3))
    
    
    # Calculate the bandwidth based on the range of the bootstrapped estimates
    # bw_value <- diff(range(bootstrap_result$bootstrap_estimates)) / 10
    
    # Create the density plot with ggplot2
    # p2 = p1 + geom_density(  aes(x = bootstrap_result$bootstrap_estimates)) +
    # geom_density(bw = bw_value, fill = "blue", alpha = 0.4) +
    # labs(title = "Empirical PDF of Bootstrapped Estimates",
    #      x = "Bootstrapped Estimates",
    #      y = "Density") +
    # theme_minimal()
    
    
    # Visualize the Bootstrap Estimates
    p1 =  ggplot() + 
      # Histogram of bootstrap estimates
      geom_histogram(aes(x = bootstrap_result$bootstrap_estimates), binwidth = fd_binwidth, fill = "lightblue", color = "black") +
      
      
      # Blue vertical lines for the raw data points  
      geom_segment(aes(x = data, xend = data, y = 0, yend = 10, color = "Raw Data Points"), size = 0.5) + 
      geom_vline(aes(xintercept =c(lower_ci, upper_ci), color = "95% Bootstrap confidence interval for the mean"), linetype = "dashed", size = 1) + 
      geom_vline(aes(xintercept = mean(data), color = "Sample Mean"), linetype = "dashed", size = 1) + 
      
      ggtitle(paste0("Bootstrap Resampling Distribution for the Mean (", dt_type_fullname, ", n=", length(data), ")")) +
      xlab(paste0("Global Warming Potential (", unit_tmp, ")")) +
      ylab("Frequency") +
      
      # Customizing the legend
      scale_color_manual(name = "", 
                         values = c("Sample Mean" = "red", 
                                    "95% Bootstrap confidence interval for the mean"= "green",
                                    "Raw Data Points" = "blue") ) +  # Assigning colors for the legend items
      
      # Theme for minimal style
      theme_minimal()
    
    
    
    
    
    ggsave(paste0("Plots/", group, "_EPD_GWP_", dt_type, ".pdf"), plot = p1, device = "pdf", width = 12, height = 5)
    
    
    
    
    res = c(mean(data), bootstrap_result$bootstrap_mean,bootstrap_result$bootstrap_sd, lower_ci, upper_ci, length(data))
    
    return(res)
    
  }
  
  
  bootstrap_result_m = do.call(rbind, bootstrap_result_l)
  colnames(bootstrap_result_m) = c("Original Mean", "Bootstrap Mean", "Bootstrap SE for the Mean", "Bootstrap CI Lower", "Bootstrap CI Upper", "Sample No")
  
  bootstrap_result_m = data.frame(bootstrap_result_m)
  rownames(bootstrap_result_m) = dt_types  
  
  openxlsx::write.xlsx(bootstrap_result_m, file = paste0("Plots/", group, "_EPD_GWP_Boot", n_boot, "_table.xlsx"), overwrite = T, rowNames=T, colNames=T)
  
  return(bootstrap_result_m)
}



# epd_boot_res

# GWP table 
GWP_EPD_TB = do.call(rbind, epd_boot_res)
colnames(GWP_EPD_TB)

# matching names
rownames(GWP_EPD_TB)[11:16] = c("Concrete Strength, 18MPa", "Concrete Strength, 21MPa", "Concrete Strength, 24MPa",
                                "Concrete Strength, 27MPa", "Concrete Strength, 30MPa", "Concrete Strength, 40MPa")

group_fullnames
epd_group_names



GWP_BOOT_summary =  GWP_EPD_TB %>% data.frame %>% round(2)


epd_unit_dt = epd_groups_dt %>% distinct(Type, .keep_all = T) %>% data.frame

epd_unit_dt = epd_unit_dt[, c("Type", "Unit")]

GWP_BOOT_summary = cbind(GWP_BOOT_summary,epd_unit_dt )

openxlsx::write.xlsx(GWP_BOOT_summary, file = "ST_EPD_GWP_Boot.xlsx", colNames = T, overwrite = T, rowNames = T)






group_info$GWP = as.numeric(group_info$GWP.kg.CO2.eq..unit.)


GWP_EPD_names = rownames(GWP_EPD_TB) %>% make.names

GWP_STATIC_TB = group_info$GWP
names(GWP_STATIC_TB) = make.names(group_info$Material)
# Encoding(GWP_EPD_names)

# Group_info$Material
GWP_EPD_names[GWP_EPD_names %in% names(GWP_STATIC_TB)]
GWP_EPD_names[!(GWP_EPD_names %in% names(GWP_STATIC_TB))]


cols_EC[!(cols_EC %in%names(GWP_STATIC_TB))]

cols_EC_STAIC = setdiff(cols_EC, GWP_EPD_names)
cols_EC_BOOT = setdiff(GWP_EPD_names, "Concrete.Strength..40MPa")


# Embodied Carbon (Static)
EC_STATIC_m = as.matrix(dt[, cols_EC_STAIC]) * as.numeric(GWP_STATIC_TB[cols_EC_STAIC]) 

# Use foreach to multiply A by each column of B and store the result in the array
EC_STATIC_m <- foreach(j = 1:nrow(dt), .packages = "base", .combine = rbind) %do% {
  as.numeric(dt[j, cols_EC_STAIC]) * as.numeric(GWP_STATIC_TB[cols_EC_STAIC]) 
}

rownames(EC_STATIC_m) = rownames(dt)
colnames(EC_STATIC_m) = cols_EC_STAIC

barplot(EC_STATIC_m[1,], las=2)


# Embodied Carbon (Bootstrappped)
# Jointly resample n_boot times 

mat_v = unique(epd_groups_dt$Type)
mat_v
mat_full_v = make.names(mat_v)
mat_full_v[mat_full_v%in% cols_EC_BOOT]
mat_full_v[!(mat_full_v%in% cols_EC_BOOT)]



mat_full_v[11:15] = cols_EC_BOOT[11:15]


epd_boot_estimates_l = foreach(mat_idx = seq_along(mat_v)) %do% {
  
  mat_type = mat_v[mat_idx]
  data = epd_groups_dt %>% filter(Type == mat_type) 
  
  data = data %>% select(GWP) %>% unlist 
  data =  as.numeric(data)
  
  if (mat_type ==  "Expanded polystyrene") {  
    print(mat_type)
    data = data * 22.5 # kg / m2 to m3 / m2
  }
  
  
  if (mat_type ==  "Phenolic foam") {
    print(mat_type)
    data = data * 32.36 # m3 / m2 to kg / m2
    
  }
  
  
  # Perform Bootstrap analysis
  bootstrap_result <- bootstrap(data, mean)
  
  return(bootstrap_result$bootstrap_estimates)
  
}


names(epd_boot_estimates_l) = mat_full_v
epd_boot_estimates_l[["X40MPa"]] = NULL

epd_boot_estimates_m = do.call(cbind, epd_boot_estimates_l)
dimnames(epd_boot_estimates_m)

# N_BOOT x N_Mat matrix 
# saveRDS(epd_boot_estimates_m, file = "../Output/epd_boot_estimates_m.RDs")


# remicon (m3)
# Extruded (m3)

# matrix-wise multiplication 
EC_BOOT_1_m = as.numeric(dt[1, cols_EC_BOOT])  * t(epd_boot_estimates_m[, cols_EC_BOOT]) 
str(EC_BOOT_1_m)

# Initialize an empty array to store the result
A = dt[, cols_EC_BOOT] 
B = epd_boot_estimates_m[, cols_EC_BOOT] %>% t
m <- nrow(A)
n <- ncol(A)
o <- ncol(B)

# Use foreach to multiply A by each column of B and store the result in the array
EC_BOOT_all_l <- foreach(j = 1:m, .packages = "base") %do% {
  as.numeric(A[j,]) * B 
}

str(EC_BOOT_all_l)
EC_BOOT_all_m = abind(EC_BOOT_all_l, along = 0.5)
str(EC_BOOT_all_m)

# must be almost the same
rowMeans(EC_BOOT_all_m[1,,])
rowMeans(EC_BOOT_1_m)
dt[1, cols_EC_BOOT]  * epd_boot_estimates_m[1, cols_EC_BOOT] 

dim(EC_BOOT_all_m)

### summary 
EC_BOOT_all_mean = apply(EC_BOOT_all_m, MARGIN = c(1,2), FUN = mean)

# Percentile-based 95% confidence interval 
EC_BOOT_all_lci = apply(EC_BOOT_all_m, MARGIN = c(1,2), FUN = quantile,  probs =  0.025)
EC_BOOT_all_uci = apply(EC_BOOT_all_m, MARGIN = c(1,2), FUN = quantile,  probs =  0.975)

EC_BOOT_all_se = apply(EC_BOOT_all_m, MARGIN = c(1,2), FUN = sd)


sum(EC_BOOT_all_mean[1,])

sum(EC_BOOT_all_mean[1,])
barplot(rowSums(EC_BOOT_all_mean))



# Add error bars (assumes symmetric error bars)
barplot_heights = (rowSums(EC_BOOT_all_mean) + rowSums(EC_STATIC_m))
barplot_ui = (rowSums(EC_BOOT_all_uci) + rowSums(EC_STATIC_m))
barplot_li = (rowSums(EC_BOOT_all_lci) + rowSums(EC_STATIC_m))

mean((barplot_ui - barplot_li ) / (barplot_heights))
mean(rowSums(EC_BOOT_all_se) / (barplot_heights))




EC_summary_tb = cbind(Mean = barplot_heights, S.E. = rowMeans(EC_BOOT_all_se), CI025 = barplot_li, CI975 = barplot_ui) %>% round(2)
colnames(EC_summary_tb)


openxlsx::write.xlsx(EC_summary_tb, file = "ST_EC_CI.xlsx", colNames = T, overwrite = T, rowNames = T)


EC_summary_tb = data.frame(EC_summary_tb)
EC_summary_tb[, "S.E."] / EC_summary_tb[, "Mean"] 





# pdf("Fig_EmbodiedCarbon_barplot.pdf", width = 12, height = 8)
# par(mar=c(10, 4,4,4))
# xpos = barplot(barplot_heights, beside = T, col = "lightblue", main = "Embodied Carbon Estimates with 95%  Bootstrap Confidence Intervals", xlab = "", ylim=c(0, max(barplot_heights) * 1.5), ylab =expression("Embodied Carbon (kg CO"[2]*" eq /m"^2*")"), names = dt$Building.Identifier, las=2)
# 
# plotCI(x =xpos, y = barplot_heights, ui = barplot_ui, li = barplot_li, add=T, sfrac = 0.002, scol = "red",pt.bg = 21, pch=NA)
# 
# 
# xpos = barplot(barplot_heights, beside = T, col = "lightblue", main = "Embodied Carbon Estimates with Bootstrap Standard Error", xlab = "", ylim=c(0, max(barplot_heights) * 1.5), ylab = expression("Embodied Carbon (kg CO"[2]*" eq /m"^2*")"), names = dt$Building.Identifier, las=2)
# 
# 
# plotCI(x =xpos, y = barplot_heights, uiw = rowSums(EC_BOOT_all_se), add=T, sfrac = 0.002, scol = "red",pt.bg = 21, pch=NA)
# 
# 
# dev.off()

### Color code them 

EC_both_all = abind(EC_BOOT_all_mean, EC_STATIC_m, along = 2)
dimnames(EC_both_all)

dimnames(EC_both_all)[[2]]  %in% make.names(group_info$Material) 

EC_by_group = sapply(cols_group_l, function(x) {
  ec_tmp = EC_both_all[, make.names(x)]
  rowSums(data.table(ec_tmp))
  
})

dt[73, make.names(cols_group_l$Insulation)]
EC_by_group[73,]














materials_by_category = tapply(group_info$Material, INDEX =  group_info$Category, FUN = function(x) unique(x))
groups_by_category = tapply(group_info$Group, INDEX =  group_info$Category, FUN = function(x) unique(x))

# material composition 

materials_composition_by_category_l = lapply(1:length(materials_by_category), function(x1) {
  
  
  x = materials_by_category[[x1]]
  nm = make.names(x)
  
  cat_name = names(materials_by_category)[x1]  
  
  # 이 부분 컨버전 에러 확인
  DT_perkg_tmp = DT_perkg %>% select(all_of(nm))
  tb1 = colSums(DT_perkg_tmp)
  tb2 = tb1 / sum(tb1)
  df = data.frame(names(tb2), tb2)
  colnames(df) = c("Material", "Proportion")
  
  p_tmp = ggplot(df, aes(x = "", y = Proportion, fill = Material)) +
    geom_bar(stat = "identity", width = 1) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_discrete(
      labels = function(x) paste0(x, " (", scales::percent(df$Proportion[match(x, df$Material)], accuracy = 0.01), ")")
    ) +
    labs(
      title = paste0("Material Composition (", cat_name, ", %kg)"),
      x = NULL,
      y = "Proportion",
      fill = "Material"
    ) +
    theme_minimal()
  
  
  return(p_tmp)
})

# Open a PDF device to save the plots
pdf("materials_composition_by_category.pdf", width = 12, height = 14)  # Adjust width and height as needed

# Arrange the plots into a grid and save them to the PDF
grid.arrange(grobs = materials_composition_by_category_l, nrow = 3, ncol = 2)

# Close the PDF device
dev.off()



GWP_by_category_l = lapply(groups_by_category, function(x) {
  
  nm = make.names(x)
  print(nm)
  
  
  EC_tmp = EC_by_group[, x]
  # kg 으로 변환 
  colnames(EC_tmp)
  
  # 이 부분 컨버전 에러 확인
  DT_MI_perkg_tmp = DT_MI_perkg %>% select(all_of(x))
  
  # res = EC_tmp / DT_MI_perkg_tmp # CO2 eq kg / kg 
  # 
  # 
  # res <- res %>%
  #   mutate(across(everything(), ~ ifelse(is.finite(.), ., NA)))
  # if (!is.null(dim(res))) {
  #   res = rowSums(res, na.rm=T)
  # }
  # 
  if (!is.null(dim(EC_tmp))) {
    res = rowSums(EC_tmp, na.rm=T) / rowSums(DT_MI_perkg_tmp, na.rm=T) # CO2 eq kg / kg 
  } else {
    res = EC_tmp / DT_MI_perkg_tmp # CO2 eq kg / kg 
    
  }
  # 
  
  
  # r1 = (cbind(EC_BOOT_all_mean, EC_STATIC_m )[,nm]) / DT_STOCK_tmp
  # r2 = (cbind(EC_BOOT_all_uci, EC_STATIC_m )[,nm]) / DT_STOCK_tmp
  # r3 = (cbind(EC_BOOT_all_lci, EC_STATIC_m )[,nm]) / DT_STOCK_tmp
  #  
  # r1 <- r1 %>%
  #   mutate(across(everything(), ~ ifelse(is.finite(.), ., NA)))
  # r2 <- r2 %>%
  #   mutate(across(everything(), ~ ifelse(is.finite(.), ., NA)))
  # r3 <- r3 %>%
  #   mutate(across(everything(), ~ ifelse(is.finite(.), ., NA)))
  # 
  # if (!is.null(dim(r1))) {
  #   r1 = rowSums(r1, na.rm=T)
  #   r2 = rowSums(r2, na.rm=T)
  #   r3 = rowSums(r3, na.rm=T)
  # }
  # 
  return(res)
})

GWP_by_category = do.call(cbind, GWP_by_category_l) # per kg

colnames(GWP_by_category) =   paste0("GWP_", make.names(colnames(GWP_by_category) ))




barplot_group =  (EC_by_group) %>% t 
barplot_group = barplot_group[ nrow(barplot_group):1, ]



# control spaces between bars using function-floor type 
ec_spaces_v = sapply(n_by_function, FUN = function(x) c(rep(1, x-1), 2)) # 
ec_spaces_v = ec_spaces_v%>% unlist
ec_spaces_v = c(1, ec_spaces_v)





png("Fig_EmbodiedCarbon_barplot_final.png", width = 4800, height = 3200, res = 300, pointsize = 15)
par(mar=c(10, 5,1,0), xpd=F)
xpos = barplot(barplot_group, beside = F, col = rev(group_col),  main = "Embodied Carbon Estimates", xlab = "", ylim=c(0, max(barplot_heights) * 1.5), border = NA, ylab =expression("Embodied Carbon (kg CO"[2]*" eq /m"^2*")"), names = dt$Building.Identifier, cex.names = 0.9, cex.lab=1.6, cex.axis=1.2, las=2, space = ec_spaces_v[1:79])
# segments(x0 = sum(xpos[7:8])/2, y0 = 0, x1 =  sum(xpos[7:8])/2, y1 = 800, col = "black", lwd = 1, lty=2)

# abline(h=c(200, 400, 600),  lty=2)
segments(x0 = xpos[1], y0 = c(200, 400, 600), x1 = max(xpos), y1 = c(200, 400, 600), col = "grey", lwd = 1, lty=2)


legend("topleft", group_fullnames, ncol = 2, col = group_col, pch = 15, cex= 1.2, bty="o")

# with error bars
xpos = barplot(barplot_group, beside = F, col = rev(group_col),  main = "", xlab = "", ylim=c(0, max(barplot_heights) * 1.5), border = NA, ylab =expression("Embodied Carbon (kg CO"[2]*" eq /m"^2*")"), names = dt$Building.Identifier,  cex.names = 0.6, cex.lab=1.5, cex.axis=1.1, las=2, space = ec_spaces_v[1:79])
# segments(x0 = sum(xpos[7:8])/2, y0 = 0, x1 =  sum(xpos[7:8])/2, y1 = 800, col = "black", lwd = 1, lty=2)

# abline(h=c(200, 400, 600),  lty=2)
segments(x0 = xpos[1], y0 = c(200, 400, 600), x1 = max(xpos), y1 = c(200, 400, 600), col = "grey", lwd = 1, lty=2)


legend("topleft", group_fullnames, ncol = 2, col = group_col, pch = 15, cex= 1.4)
legend("topright", legend = c("Bootstrap Standard Error", "95% Bootstrap Confidence Intervals"), col = c("red", "black"), lty=1, bty = "n", cex=1.4)


plotCI(x =xpos -0.2, y = barplot_heights, ui = barplot_ui, li = barplot_li, add=T, sfrac = 0.001, scol = "black",pt.bg = 21, pch=NA, slty=1)
plotCI(x =xpos+0.2, y = barplot_heights, uiw = rowSums(EC_BOOT_all_se), add=T, sfrac = 0.001, scol = "red",pt.bg = 21, pch=NA,  slty = 1)
dev.off()


# # not by group 
# xpos = barplot(barplot_heights, beside = F, col = "lightblue",  main = "Embodied Carbon Estimates", xlab = "", ylim=c(0, max(barplot_heights) * 1.5), border = NA, ylab =expression("Embodied Carbon (kg CO"[2]*" eq /m"^2*")"), names = dt$Building.Identifier, cex.names = 0.5, las=2, space = ec_spaces_v[1:79])
# # segments(x0 = sum(xpos[7:8])/2, y0 = 0, x1 =  sum(xpos[7:8])/2, y1 = 800, col = "black", lwd = 1, lty=2)
# 
# # abline(h=c(200, 400, 600),  lty=2)
# segments(x0 = xpos[1], y0 = c(200, 400, 600), x1 = max(xpos), y1 = c(200, 400, 600), col = "grey", lwd = 1, lty=2)
# 
# 
# legend("topright", legend = c("Bootstrap Standard Error", "95% Bootstrap Confidence Intervals"), col = c("red", "black"), lty=1, bty = "n")
# 
# plotCI(x =xpos -0.2, y = barplot_heights, ui = barplot_ui, li = barplot_li, add=T, sfrac = 0.001, scol = "black",pt.bg = 21, pch=NA, slty=1)
# plotCI(x =xpos+0.2, y = barplot_heights, uiw = rowSums(EC_BOOT_all_se), add=T, sfrac = 0.001, scol = "red",pt.bg = 21, pch=NA,  slty = 1)
# 
# 
# 
# # 
# # xpos = barplot(barplot_group, beside = F, col = group_col,  main = "Embodied Carbon Estimates with Bootstrap Standard Error", xlab = "", ylim=c(0, max(barplot_heights) * 1.5), ylab =expression("Embodied Carbon (kg CO"[2]*" eq /m"^2*")"), names = dt$Building.Identifier, las=2)
# # legend("topleft", group_fullnames, ncol=2, col = group_col, pch = 15, cex= 0.7)
# # 
# # segments(x0 = xpos[7] + 1, y0 = 0, x1 =  xpos[7], y1 = 800, col = "black", lwd = 1, lty=2)
# # segments(x0 = xpos[1], y0 = c(200, 400, 600), x1 = max(xpos), y1 = c(200, 400, 600), col = "grey", lwd = 1, lty=2)
# # 
# # plotCI(x =xpos, y = barplot_heights, uiw = rowSums(EC_BOOT_all_se), add=T, sfrac = 0.002, scol = "black",pt.bg = 21, pch=NA)
# 

# dev.off()


EC_by_category = lapply(groups_by_category, FUN = function(x) rowSums(data.frame(EC_by_group[, x])))
EC_by_category_dt = do.call(cbind, EC_by_category)


### Stock by category

MI_by_category = lapply(groups_by_category, FUN = function(x) rowSums(data.frame(data.frame(DT_MI_perkg)[, make.names(x)])))
MI_by_category_dt = do.call(cbind, MI_by_category)


## Regression 

grouping_v = c("cat") # , "group")
bd_v = c("AllBD") # "MFonly", 
target_v = c("MI", "EC")
var_no_v = 4 # c(3,4)
scale_v = c(F)

bd_idx = 1 
group_idx = 2 # 3 var 
scale_idx =1 # Scaling
target_idx = 1 # MI 
var_no_idx = 1 # 3 var 

dt_reg_all = dt
dt_reg_all$AreaPerHouse = dt$Gross.Floor.Area.m2. / dt$others.e.g...number.of.households. 
# colnames(dt_reg) 
dt_reg_all$BuildingType = factor(dt_reg_all$Building.Type)
dt_reg_all$Method = factor( function_floor_group_v)

dt_minimal = dt_reg_all[, c("Construction.Year", "AreaPerHouse", "BuildingType", "Method", "Ground.Floor" )]

hist(dt_minimal$AreaPerHouse, breaks = )



dt_withMIandEC = cbind(dt_minimal, MI_by_category_dt, EC_by_category_dt, GWP_by_category)
openxlsx::write.xlsx(dt_withMIandEC, file = "MI_EC_by_category.xlsx")

# Using Scott's rule to choose binwidth
summary(dt_minimal$AreaPerHouse)
std_dev <- sd(dt_minimal$AreaPerHouse, na.rm = T)  # Standard deviation
# 
scott_binwidth <- 3.5 * std_dev * length(bootstrap_result$bootstrap_estimates) ^ (-1/3)
scott_binwidth = ifelse (scott_binwidth !=0, yes = scott_binwidth, no = 1)


# p1 =  ggplot() + 
#   geom_histogram(aes(x = dt_minimal$AreaPerHouse), binwidth = scott_binwidth, fill = "lightblue", color = "black")  +
#   
#   # Blue vertical lines for the raw data points
#   geom_segment(aes(x = dt_minimal, xend = dt_minimal, y = 0, yend = 10, color = "Raw Data Points"), size = 0.5) +
#   
#   # ggtitle(paste0("Bootstrap Resampling Distribution for the Mean (", dt_type_fullname, ", n=", length(data), ")")) +
#   # xlab(paste0("Global Warming Potential (", unit_tmp, ")")) +
#   # ylab("Frequency") +
#   # 
#   # # Customizing the legend
#   scale_color_manual(name = "",
#                      values = c("Raw Data Points" = "blue") )   # Assigning colors for the legend items
# # 
# # # Theme for minimal style
# # theme_minimal()
# 
# 
# p1 


#### Linear Regression by Group 


res = foreach (bd_idx = seq_along(bd_v)) %do% {
  foreach (group_idx = seq_along(grouping_v)) %do% {
    foreach (scale_idx = seq_along(scale_v)) %do% {
      foreach (target_idx = seq_along(target_v)) %do% {
        foreach (var_no_idx = seq_along(var_no_v)) %do% {
          
          
          bd_tmp = bd_v[bd_idx]
          target_tmp = target_v[target_idx]
          
          var_no_tmp = var_no_v[var_no_idx]
          scale_tmp = scale_v[scale_idx]
          
          group_tmp = grouping_v[group_idx]
          if (group_tmp == "cat") {
            fullnames_tmp = cat_fullnames
            ec_dt_by_tmp =   EC_by_category_dt
            mi_dt_by_tmp = MI_by_category_dt
            
          } else {
            
            ec_dt_by_tmp =  EC_by_group
            mi_dt_by_tmp =  DT_MI_perkg
            
            fullnames_tmp = group_fullnames
          }
          
          
          if(target_tmp == "MI") {
            
            dt_reg = cbind(dt_minimal, mi_dt_by_tmp)
          } else { 
            
            dt_reg = cbind(dt_minimal, ec_dt_by_tmp)
          }
          
          
          if(bd_tmp == "MFonly") {
            
            dt_reg = dt_reg %>% filter(BuildingType == "Multi-family house" )
          } else { 
            # do nothing         
          }
          
          
          
          colnames(dt_reg)  = make.names(colnames(dt_reg) )
          
          
          
          
          glm_l = foreach(idx = seq_along(fullnames_tmp)) %do% {
            
            
            names_tmp  = make.names(fullnames_tmp[idx])
            f_tmp <- as.formula(paste0( names_tmp," ~ ", ifelse(var_no_tmp == 4, "Method + ", ""), ifelse(scale_tmp, "scale(AreaPerHouse)", "AreaPerHouse"), " +  ", ifelse(scale_tmp, "scale(Ground.Floor)", "Ground.Floor"), " +", ifelse(scale_tmp, "scale(Construction.Year)", "Construction.Year")))
            print(f_tmp)
            model_tmp = lm(f_tmp, data = dt_reg)
            
            # model_tmp = glm(f_tmp, data = dt_reg)
            # print(lm_tmp)
            return(model_tmp)
          }
          
          
          names(glm_l ) = fullnames_tmp
          
          
          # save models
          model_name_tmp = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel.Rds")
          saveRDS(glm_l, file = model_name_tmp)
          
          
          glm_summary = sapply(glm_l, FUN = function(x) x$coefficients)
          colnames(glm_summary ) = fullnames_tmp
          glm_summary_noint = glm_summary[-1,]
          
          
          glm_summary_noint_norm = apply(glm_summary_noint, MARGIN = 2, FUN = function(x) x/max(abs(x)))
          
          # significance
          anova_l = lapply(glm_l, anova)
          pval_m = sapply(anova_l, FUN = function(x) x$`Pr(>F)`)
          
          rownames(pval_m)=  row.names(anova_l[[1]])
          
          pval_m = pval_m[-1,]
          
          print(glm_summary_noint_norm)
          
          pdf_name_tmp = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel.pdf")
          
          
          main_tmp = paste0("Normalized Coefficients for ", 
                            ifelse( target_v[target_idx] == "EC", "Embodied Carbon", "Material Intensity"), " (", var_no_tmp, "var) regression model")
          min_val <- min(glm_summary_noint_norm, na.rm = TRUE)
          max_val <- max(glm_summary_noint_norm, na.rm = TRUE)
          
          # Adjust the breaks to be symmetric around zero
          breaks <- seq(-max(abs(c(min_val, max_val))), max(abs(c(min_val, max_val))), length.out = 11)
          
          
          
          
          summary_toplot = (glm_summary_noint_norm[nrow(glm_summary_noint_norm):1, ncol(glm_summary_noint_norm):1])
          
          pdf(pdf_name_tmp,width =  12, height =   8 )
          
          
          summary_corrplot = t(glm_summary_noint_norm[nrow(glm_summary_noint_norm):1,] )
          
          pval_levelplot = (pval_m[nrow(pval_m):1, ncol(glm_summary_noint_norm):1])
          
          
          corrplot(summary_corrplot, method = "ellipse", title =  main_tmp,  outline = T,   tl.srt = 45, tl.col = "black",col = colorRampPalette(c("red", "white", "blue"))(100))
          # mtext("aaa", side = 4, line = -1, cex = 0.8)
          
          # corrplot(pval_corrplot,  title =  "p-value",  outline = T,   tl.srt = 45, tl.col = "black",col = colorRampPalette(c("red", "white", "blue"))(100))
          
          # Create the level plot with symmetric legend
          p1 = levelplot(summary_toplot, 
                         scales = list(x = list(rot = 90)),  # Rotate x-axis labels
                         at = breaks,  # Set the breaks for the color scale
                         col.regions = colorRampPalette(c("red", "white", "blue"))(100),  # Blue for negative, white for zero, red for positive
                         main = main_tmp, 
                         ylab="Predictor", xlab = "Response", 
                         panel = function(x, y, z, ...) {
                           panel.levelplot(x, y, z, ...)  # Default panel for levelplot
                           # Add text annotations with the values
                           panel.text(x, y, labels = round(z, 2), cex = 0.8, col = "black")
                         }
          )
          
          # print(p1)
          
          
          
          # Create the level plot with symmetric legend
          p2 = levelplot(pval_levelplot, 
                         scales = list(x = list(rot = 90)),  # Rotate x-axis labels
                         col.regions = colorRampPalette(c("orange", "white"))(100),  # Blue for negative, white for zero, red for positive
                         main = "p-value", 
                         ylab="", xlab = "", 
                         panel = function(x, y, z, ...) {
                           panel.levelplot(x, y, z, ...)  # Default panel for levelplot
                           # Add text annotations with the values
                           panel.text(x, y, labels = round(z, 5), cex = 0.8, col = "black")
                         }
          )
          
          
          
          # print(p2)
          # Arrange the plots in a single frame
          p3 = grid.arrange(p1, p2, ncol = 2)
          print(p3)
          
          dev.off()
          
          
          pdf_name_tmp2 = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel_summplot.pdf")
          png_name_tmp2 = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel_summplot.png")
          
          # pdf(pdf_name_tmp2,width =  8, height =   12)
          png(png_name_tmp2, res = 300, width =  2400, height = 3200)
          
          par(mfrow=c(2,3))
          
          if (scale_tmp) { 
            coefs = c("Construction Year" = "scale(Construction.Year)", "Area per House" = "scale(AreaPerHouse)", "Ground Floor" = "scale(Ground.Floor)")
            
          } else {
            coefs = c("Construction Year" = "Construction.Year", "Area per House" = "AreaPerHouse", "Ground Floor" = "Ground.Floor")
            
          }
          coefs2 = c("MF-WL-high" = "MethodMF-WL-high", "MF-WL-low" = "MethodMF-WL-low", "SF-WL-low" = "MethodSF-WL-low")
          
          
          p1 =
            plot_summs(glm_l, point.size = 5, line.size = 2, legend.title = "Target Material", model.names = names(glm_l), coefs = coefs, ci_level = 0.95, linewidth = 2 )
          # print(p1)
          
          p1 = p1  + theme(axis.text.x = element_text(size = 15), axis.text.y = element_text(size = 15),  legend.text = element_text(size = 10)) # makes it really big
          
          
          
          p2 =
            plot_summs(glm_l, point.size = 5,  line.size = 2, legend.title = "Target Material", model.names = names(glm_l),  coefs = coefs2, ci_level = 0.95, linewidth = 2 )
          # print(p2)
          p2 =  p2  + theme(axis.text.x = element_text(size = 15), legend.text = element_text(size = 10),  axis.text.y = element_text(size = 15)) # makes it really big
          
          
          grid.arrange(p1, p2, ncol = 1)
          
          
          dev.off()
          
          
          summary_txt = do.call(rbind, lapply(glm_l, FUN = function(x) round(summary(x)$coefficients, 4)))
          
          r2_txt = lapply(glm_l, FUN = function(x) round(summary(x)$r.squared, 4))
          
          
          txt_name_tmp2 = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel_summary.csv")
          
          write.csv(summary_txt, file = txt_name_tmp2)
          
          txt_name_tmp3 = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel_r2.csv")
          
          write.csv(data.frame(r2_txt), file = txt_name_tmp3)
          
          
          # anova_txt = do.call(rbind, lapply(glm_l, FUN = function(x) data.frame(anova(x))))
          anova_txt = do.call(rbind, lapply(glm_l, FUN = function(x) data.frame(anova(x))[, c(4,5) ]))
          
          
          txt_name_tmp3 = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel_anova.csv")
          
          write.csv(anova_txt, file = txt_name_tmp3)
          
          
          summ_txt = do.call(rbind, lapply(glm_l, FUN = function(x)round(summ(x, confint=T)$coeftable, 4)))
          
          txt_name_tmp4 = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_v[target_idx], "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_linearmodel_summplot.csv")
          # 
          write.csv(summ_txt, file = txt_name_tmp4)
          # 
          # 
          
          return(glm_summary_noint_norm)
        }
        
        
      }
      
      
      
    }
    
  } 
  
}



grouping_v = "group"

### Random Forest regression by Material




bd_tmp = "AllBD"
target_tmp = "MI" 
var_no_tmp = 4
scale_tmp = FALSE

fullnames_tmp = material_fullnames
mi_dt_by_tmp = DT_perkg


dt_reg = cbind(dt_minimal, mi_dt_by_tmp)

 


colnames(dt_reg)  = make.names(colnames(dt_reg) )




rf_l = foreach(idx = seq_along(fullnames_tmp)) %do% {
  
  
  names_tmp  = make.names(fullnames_tmp[idx])
  f_tmp <- as.formula(paste0( names_tmp," ~ ", ifelse(var_no_tmp == 4, "Method + ", ""), ifelse(scale_tmp, "scale(AreaPerHouse)", "AreaPerHouse"), " +  ", ifelse(scale_tmp, "scale(Ground.Floor)", "Ground.Floor"), " +", ifelse(scale_tmp, "scale(Construction.Year)", "Construction.Year")))
  print(f_tmp)
  
  # model_tmp = lm(f_tmp, data = dt_reg)
  # model_tmp = randomForest(f_tmp, data = dt_reg, ntree = N_TREE)
  model_tmp = rf_model <- ranger(
    f_tmp, min.node.size = 1, 
    data = dt_reg, 
    quantreg = TRUE, keep.inbag=TRUE, 
    num.trees = N_TREE, 
    max.depth = 10
  )
  
  
  # Partial dependence for a ranger randomforest model
    pdp_area <- partial(
    object = model_tmp,
    pred.var = "AreaPerHouse",
    train = dt_reg,
    type = "regression"
  )

    # Plot the PDP
    autoplot(pdp_area) +
      ggtitle("Partial Dependence Plot for AreaPerHouse vs.", names_tmp) +
      ylab(paste0(names_tmp, " (kg/m2)")) +
      theme_minimal()

  # print(lm_tmp)
  return(model_tmp)
}


names(rf_l ) = fullnames_tmp


# save models
model_name_tmp = paste0("../../Manuscripts/MI paper/Plots/", var_no_tmp,"var/", target_tmp, "_",group_tmp, "_", var_no_tmp, "var_", bd_tmp, ifelse(scale_tmp, "_scaled",""), "_RFmodel.Rds")
saveRDS(rf_l, file = model_name_tmp)


