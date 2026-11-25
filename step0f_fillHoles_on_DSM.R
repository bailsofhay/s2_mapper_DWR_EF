library(terra)

dsm = rast("E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DSM_10m_unfilled.tif")
bound = vect("E://sentinel2_harmonized/processing_boundary/boundary_w_ss_yolo_FINAL.shp")

# fill holes on DSM (not issue with dem)
# need to do this in areas that have issues. Whole map takes way to long

tiles = getTileExtents(dsm, c(1000, 1000))

x = seq(1, 120, 10)

for (i in 1:nrow(tiles)){
  t = crop(dsm, ext(tiles[i,]))
  # plot(t)
  
  if (i == 1){
    out = t
  }
  
  
  if(!all(is.na(t[]))){
    f = fillHoles(t, nearest = T)
  } else {
    f = t
  }
  
  out = merge(out, f)
  # plot(out)
  
  if (i %in% x){
    cat("Completed: ", i, "/", "117", "\n")
  }
  
}


plot(out)
out2 = mask(out, bound)
writeRaster(out2, "E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DSM_10m_FILLED.tif")
