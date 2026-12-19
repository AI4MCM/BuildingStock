library(exactextractr)

PROVINCE_CODE = c(11, 26, 27, 28, 29, 30, 31, 36, 41, 43, 44, 45, 46, 47, 48, 50, 51)
PROVINCE_NAME = c("Seoul", "Busan", "Daegu", "Incheon", "Gwangju", "Daejeon", "Ulsan", "Sejong", 
                  "Gyeonggi", "Chungbuk", "Chungnam", "Jeonbuk", "Jeonnam", "Gyeongbuk", "Gyeongnam", 
                  "Jeju", "Gangwon")

# 포함 : 01001(단독주택), 01002(다중주택), 01003(다가구주택), 02001(아파트), 02002(연립주택), 02003(다세대주택)
# 제외 : 01004, 01005 , 01006, 01007, 01008, 02004, 02005, 02006, 02007, 02008, 02009, 02010
Res_Standard = c(01000, 02000, 01001, 01002, 01003, 02000, 02001, 02002, 02003) 
Res_Extra = c(01004, 01005 , 01006, 01007, 01008, 02004, 02005, 02006, 02007, 02008, 02009, 02010)

# CRS
proj4_LL <- "+proj=longlat +datum=WGS84"
proj4_UTM52N = "+proj=utm +zone=52 +datum=WGS84 +units=m +no_defs"
proj4_EPSG5179 = "+proj=tmerc +lat_0=38 +lon_0=127.5 +k=0.9996 +x_0=1000000 +y_0=2000000 +ellps=GRS80 +towgs84=0,0,0,0,0,0,0 +units=m +no_defs +type=crs"

# RMSE
RMSE <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm=T))
}


# Select data with unique keys that occur only once
select_unique_keys <- function(data, key_column) {
  out =  data %>%
    group_by({{ key_column }}) %>%
    filter(n() == 1) 
  return(out)
}


 
# Weighted quantile
weighted_quantile <- function(x, w, probs = c(0.25, 0.5, 0.75)) {
  ord <- order(x)
  x <- x[ord]
  w <- w[ord]
  cum_weights <- cumsum(w) / sum(w)
  sapply(probs, function(p) {
    x[which(cum_weights >= p)[1]]
  })
}


# Element-wise maximum with NA treated as 0
pmax_robust <- function(x1, x2) {
  x1 <- ifelse(is.na(x1), 0, x1)
  x2 <- ifelse(is.na(x2), 0, x2)
  x3 = x1
  x3[x2 > x1 ] = x2[x2> x1]
  return(x3)
  # pmax(x1, x2)
}

sentinel_names = c("B2", "B3", "B4", "B8", "VV", "VH")
footprint_name = "footprint" # footprint (0 or 1)


ARCHETYPE_v = c("MF-PC-low",  "MF-WL-high", "MF-WL-low",  "SF-WL-low")
ARCHETYPE_long_v = c(ARCHETYPE_v,  "NonResidential")
ARCHETYPE_COL<- c(
  "MF-PC-low" = "#66c2ff",
  "MF-WL-high"        = "#ff9933",
  "MF-WL-low"          = "#66cc99",
  "SF-WL-low"                   = "#ff66b2")

ARCHETYPE_long_COL = c(ARCHETYPE_COL, "NonResidential" = "#0033cc")


MATERIAL_COL <- c(
  "Structural steel and bar" = "#66c2ff",
  "Concrete Material"        = "#ff9933",
  "Brick and Block"          = "#66cc99",
  "others"                   = "#ff66b2",
  "Insulation"               = "#0033cc"
)



# Colour code
PROVINCE_COL = c(
  "#1b9e77",  # green-teal
  "#d95f02",  # orange
  "#7570b3",  # purple
  "#e7298a",  # pink
  "#66a61e",  # olive green
  "#e6ab02",  # mustard
  "#a6761d",  # brown
  "#666666",  # grey
  "#1f78b4",  # blue
  "#b2df8a",  # light green
  "#fb9a99",  # light red
  "#fdbf6f",  # peach
  "#cab2d6",  # light purple
  "#ffff99",  # light yellow
  "#a6cee3",  # light blue
  "#8dd3c7",  # mint
  "#ff7f00"   # strong orange
)
names(PROVINCE_COL) = PROVINCE_NAME



# exact_rasterize: Computes weighted summary statistics (e.g., weighted mean or sum) for raster values
# over polygons using exactextractr. The function returns a named list of rasters.
# 'wsum' is the preferred option.

exact_rasterize <- function(poly_in, dummy_r, col_name, fun_name = "wmean") {
  if (!is.character(col_name)) stop("col_name must be a character vector")
  
  # Step 1: Perform exact extraction
  extracted <- exactextractr::exact_extract(dummy_r, poly_in, include_cols = col_name, include_cell = TRUE)
  extracted_df <- dplyr::bind_rows(extracted)
  
  # Initialize output list
  raster_list <- list()
  
  for (col in col_name) {
    # Skip if the column doesn't exist in the data
    if (!col %in% names(extracted_df)) next
    
    extracted_df$value <- extracted_df[[col]]
    
    if (fun_name == "wmean") { # for flux type metrics
      warning("Using weighted mean based on the overlapped area—not pixel size.")
      
      weighted_vals <- extracted_df %>%
        group_by(cell) %>%
        dplyr::summarize(weighted_val = sum(value * coverage_fraction, na.rm = TRUE) / 
                           sum(coverage_fraction, na.rm = TRUE),
                         .groups = "drop")
    } else if (fun_name == "wsum") {
      weighted_vals <- extracted_df %>%
        group_by(cell) %>%
        dplyr::summarize(weighted_val = sum(value * coverage_fraction, na.rm = TRUE),
                         .groups = "drop")
    } else {
      stop("Unsupported function. Please use 'wmean' or 'wsum'.")
    }
    
    r_result <- dummy_r
    values(r_result) <- NA
    values(r_result)[weighted_vals$cell] <- weighted_vals$weighted_val
    
    # Store result in list with name
    raster_list[[col]] <- r_result
  }
  
  return(raster_list)  # named list of rasters
}



options(exactextractr.max_cells_in_memory = 1e8)

crop_center <- function(rast_obj, crop_percent = 0.9) {
  if (!inherits(rast_obj, "SpatRaster")) {
    stop("Input must be a terra SpatRaster object.")
  }
  
  # Ensure crop_percent is between 0 and 1
  if (crop_percent <= 0 || crop_percent >= 1) {
    stop("crop_percent must be between 0 and 1 (e.g., 0.9 for 90%).")
  }
  
  e_orig <- ext(rast_obj)
  xrange <- e_orig$xmax - e_orig$xmin
  yrange <- e_orig$ymax - e_orig$ymin
  
  buffer_x <- (1 - crop_percent) / 2 * xrange
  buffer_y <- (1 - crop_percent) / 2 * yrange
  
  e_crop <- ext(
    e_orig$xmin + buffer_x,
    e_orig$xmax - buffer_x,
    e_orig$ymin + buffer_y,
    e_orig$ymax - buffer_y
  )
  
  return(crop(rast_obj, e_crop))
}

# exact_rasterize <- function(poly_in, dummy_r, col_name, fun_name = "wmean") { 
#   # Step 1: Perform exact extraction
#   # Get the coverage fractions and the polygon value for each raster cell
#   extracted <- exactextractr::exact_extract(dummy_r, poly_in, include_cols = col_name, include_cell = TRUE)
#   
#   # Step 2: bind all extracted pieces together
#   # extracted is a list (one element per polygon), so bind them all into one big data.frame
#   extracted_df <- bind_rows(extracted)
#   extracted_df$value  = extracted_df[col_name]
#   
#   if (fun_name == "wmean") { 
#     # Step 3: calculate weighted mean per cell
#     weighted_vals <- extracted_df %>%
#       group_by(cell) %>%
#       summarize(weighted_val = sum(value * coverage_fraction, na.rm = T) / sum(coverage_fraction, na.rm=T), .groups = "drop")
#   } else if(fun_name == "wsum") { 
#     weighted_vals <- extracted_df %>%
#       group_by(cell) %>%
#       summarize(weighted_val = sum(value * coverage_fraction, na.rm = T), .groups = "drop")
#     
#   } else { 
#     stop("not supported")
#     }
#      
#   r_result <- dummy_r
#   values(r_result) <- NA  # reset values first
#    
#   # Step 3: Fill raster with computed values
#   values(r_result)[weighted_vals$cell] <- weighted_vals$weighted_val
#    
#   
#   return(r_result)
# }

