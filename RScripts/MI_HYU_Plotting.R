library(ggplot2)
library(dplyr)
# MI data for non-residential buildings (Kim et al., 2022)

dt_hyu = read.csv("../../Data/Material Intensity/Non-residential/nonres_MI_250812 - MI_Kim2022.csv")


str(dt_hyu)
# # Convert Mod_MI_Kg_m2 to numeric
dt_hyu$Mod_MI_Kg_m2 <- as.numeric(gsub(",", "", dt_hyu$Mod_MI_Kg_m2))
dt_hyu$Avg_MI_Kg_m2 <- as.numeric(gsub(",", "", dt_hyu$Avg_MI_Kg_m2))

# Ensure 'Use' is a factor for discrete colors
dt_hyu$Use <- factor(dt_hyu$Use)




















### MI for non-residential buildings

MI_mixed_fname = "../../Data/Material Intensity/MI_MixedUse_Mar2025.xlsx"
MI_mixed_df = readxl::read_xlsx(MI_mixed_fname)
MI_mixed_df$Structure = factor(MI_mixed_df$Structure, labels = c("RC", "SRC"), levels = c("철근콘크리트", "철근철골콘크리트"))

MI_mixed_df$NetArea = MI_mixed_df$AreaMid_m2

rc_cd = 21
src_cd_v = c(40, 41, 42, 49)

str_levels= c(rc_cd, src_cd_v)
str_labels  = c("RC", rep("SRC", length(src_cd_v)))


# 주거 건물 각각의 MI를 계산 
# 비주거 MI 부분 추가해야 하는 부분 

PROCESSMI = FALSE

if (PROCESSMI) {
  
  
  
  # 비주거 김기홍 MI 자료로 만든 회귀모델 
  MI_nonres_m_concrete = lm(Concrete ~ NetArea + Structure, data = MI_mixed_df) # Y = ax1 + bx2 + e 
  MI_nonres_m_rebar = lm(Rebar ~ NetArea + Structure, data = MI_mixed_df)
  
  # 한양대 자료로 회귀 모델을 만들어야 함
  
  # RC+S 구조 추가
  # 연면적은 없음: 1) 간단히 만들어 넣기, 2) 연면적 빼기
  
  # 비주거 MI 모델 구조
  # MI_mat ~ 용도 + 구조 + 연면적(opt)
  # n mat = 5 or 14 or 17
  
  
  # predict example 
  newdata = data.frame(NetArea = 10000, Structure = "RC")
  newdata_factory
  newdata_nlf1 
  newdata_nlf2_general_large_brick # 건축물대장에서 유형을 뽑아서 MI prediction 
  newdata_nlf2_large_wood_min
  newdata_nlf2_large_wood_max 
  
  
  predict(MI_nonres_m_rebar, newdata = newdata)
  
  
  
  
# Plot with Viridis discrete colors
# Plot with Viridis discrete colors, free scales for each panel
ggplot(dt_hyu, aes(x = Use, 
                   y = Avg_MI_Kg_m2, 
                   fill = Use)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  facet_wrap(~ Material_Eng, scales = "free") +   # free x & y
  scale_fill_viridis_d(option = "D") +
  labs(x = "Use", 
       y = "Avg_MI_Kg_m2 (kg/m²)", 
       title = "Avg_MI_Kg_m2 by Use, Faceted by Material",
       fill = "Use") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


# Ensure 'Use' is a factor
 
# Combine Material and Structure into a single facet label
dt_hyu$MatStruct <- paste(dt_hyu$Material_Eng, dt_hyu$Structure, sep = " - ")

# Plot with completely free y-axis per panel
p1 <- ggplot(dt_hyu, aes(x = Use, 
                   y = Avg_MI_Kg_m2, 
                   fill = Use)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  facet_wrap(~ MatStruct, scales = "free") +  # each panel fully independent
  scale_fill_viridis_d(option = "D") +
  labs(x = "Use", 
       y = "Avg_MI_Kg_m2 (kg/m²)", 
       title = "Avg_MI_Kg_m2 by Use, Faceted by Material and Structure",
       fill = "Use") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


# Save to PDF
ggsave("../Output/Avg_MI_Kg_m2_by_Use_and_Material_Structure.pdf", 
       plot = p1, 
       width = 16, 
       height = 40, 
       units = "in")


# Get unique materials
materials <- unique(dt_hyu$Material_Eng)

# Split into chunks of 4
material_chunks <- split(materials, ceiling(seq_along(materials) / 4))



# Output PDF
pdf("../Output/Avg_MI_Kg_m2_by_Use_and_Material_Structure.pdf", width = 16, height = 10)

for (chunk in material_chunks) {
  
  # Filter for current chunk
  dt_chunk <- dt_hyu %>% filter(Material_Eng %in% chunk)
  
  # Plot
  p <- ggplot(dt_chunk, aes(x = Use, 
                            y = Avg_MI_Kg_m2, 
                            fill = Use)) +
    geom_bar(stat = "identity", position = position_dodge()) +
    facet_wrap(~ MatStruct, scales = "free") +
    scale_fill_viridis_d(option = "D") +
    labs(x = "Use", 
         y = "Material Intensity (kg/m²)", 
         title = "HYU MI (avg. kg/m2) by Use and Structure",
         fill = "Use") +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 90, hjust = 1))
  
  print(p)  # Send plot to PDF
}

dev.off()


# Get unique structures
structures <- unique(dt_hyu$Structure)

# Split into chunks of 4 structures per page
structure_chunks <- split(structures, ceiling(seq_along(structures) / 4))


# Output multi-page PDF
pdf("../Output/Avg_MI_Kg_m2_by_Use_and_Structure_Material.pdf", width = 16, height = 30)

for (chunk in structure_chunks) {
  
  # Filter for current chunk of structures
  dt_chunk <- dt_hyu %>% filter(Structure %in% chunk)
  
  # Plot
  p <- ggplot(dt_chunk, aes(x = Use, 
                            y = Avg_MI_Kg_m2, 
                            fill = Use)) +
    geom_bar(stat = "identity", position = position_dodge()) +
    facet_wrap(~ MatStruct, scales = "free") +  # Each panel = Structure - Material
    scale_fill_viridis_d(option = "D") +
    labs(x = "Use", 
         y = "Avg_MI_Kg_m2 (kg/m²)", 
         title = "Avg_MI_Kg_m2 by Use, Faceted by Structure and Material",
         fill = "Use") +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 90, hjust = 1))
  
  print(p)  # Send plot to PDF page
}

dev.off()





# Output PDF: one page per structure
pdf("../Output/Avg_MI_Kg_m2_by_Use_and_Material_per_Structure.pdf", width = 16, height = 14)

for (struct in unique(dt_hyu$Structure)) {
  
  dt_chunk <- dt_hyu %>% filter(Structure == struct)
  
  p <- ggplot(dt_chunk, aes(x = Use, 
                            y = Avg_MI_Kg_m2, 
                            fill = Use)) +
    geom_bar(stat = "identity", position = position_dodge()) +
    facet_wrap(~ Material_Eng, scales = "free") +  # each material gets its own panel
    scale_fill_viridis_d(option = "D") +
    labs(x = "Use", 
         y = "Avg_MI_Kg_m2 (kg/m²)", 
         title = paste("Avg_MI_Kg_m2 by Use for", struct, "Structure"),
         fill = "Use") +
    theme_bw() +
    theme(axis.text.x = element_text(angle = 90, hjust = 1))
  
  print(p)
}

dev.off()






