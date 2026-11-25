library(terra)

# raw tiles were 1) mosaicked together (by zone), then 2) reprojected and 
# resampled to 10m resolution.
mask = vect("E://sentinel2_harmonized/processing_boundary/boundary_w_ss_yolo_FINAL.shp")

ref = rast("E://sentinel2_harmonized/raw_mosaics/spectra/S2B_SR_HARMONIZED_Bands_20261005T185239.tif", lyrs = 1)

z2 = "E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DSM_zone2/dsm_zone2_wgs.tif"
z3 = "E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DSM_zone3/dsm_zone3_wgs.tif"

files = c(z2, z3)

r_list = lapply(files, rast)
r_list = sprc(r_list)

dsm = mosaic(r_list, fun = mean)
dsm = mask(dsm, mask)
writeRaster(dsm, "E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DSM_10m_unfilled.tif")

# DEM
z2 = "E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DEM_zone2/dem_zone2_wgs.tif"
z3 = "E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DEM_zone3/dem_zone3_wgs.tif"

files = c(z2, z3)

r_list = lapply(files, rast)
r_list = sprc(r_list)

dem = mosaic(r_list, fun = mean)
dem = mask(dem, mask)
writeRaster(dem, "E://sentinel2_harmonized/riparian_mask/baydelta_2025_lidar_products/DEM_10m_unfilled.tif")
