library(terra)

path_sentinel = "~/Dropbox/Sustainable AI/Analysis/SHAFTS/Seoul/raw_data/"
path_out_prefix = "~/Dropbox/Sustainable AI/Analysis/BHE-net/data/infer_test/seoul/"



# yr_tmp = 2015

for (yr_tmp in 2015:2023) { 
  
  s1 = rast(paste0(path_sentinel, "Seoul_", yr_tmp, "_sentinel_1.tif"))
  s2 = rast(paste0(path_sentinel, "Seoul_", yr_tmp, "_sentinel_2.tif"))
  
  s1_band_names = c("VV", "VH")
  s2_band_names = c("b2", "b3", "b4", "b8")
  
  
  for (b_idx in 1:2) { 
    s1_band_name = s1_band_names[b_idx]
    
    fnames_out = paste0(path_out_prefix, "/seoul_", s1_band_name, "/Seoul_", yr_tmp, ".tif")
    path_out = dirname(fnames_out)
    if (!dir.exists(path_out)) { 
      dir.create(path_out, recursive=T)   
    }
    
    writeRaster(s1[[b_idx]], paste0(fnames_out), overwrite=T)
  }
  
  for (b_idx in 1:4) { 
    s2_band_name = s2_band_names[b_idx]
    
    fnames_out = paste0(path_out_prefix, "/seoul_", s2_band_name, "/Seoul_", yr_tmp, ".tif")
    path_out = dirname(fnames_out)
    if (!dir.exists(path_out)) { 
      dir.create(path_out, recursive=T)   
    }
    
    writeRaster(s2[[b_idx]], paste0(fnames_out),  overwrite=T)
  }
}