rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# LAND-USE demand for each livestock sector:
# dividing the feed consumption (for each sector) 
# by the average crop yields, and the land-use factor

# type (3) lu :
# ie, the land use required by the feed consumption,
# aka on-farm lu

# NB!
# animal shares are not used, because we use the actual numbers for the all the animals
# for dairy, the other herd animals are included in the dairy cows;
# for beef, some are included in the suckler cows, but for others we use the real numbers

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

feed_data <- readRDS(file = file.path(filePath2, "feed_data.rds"))
yields_dm <- readRDS(file = file.path(filePath2, "yields_dm.rds"))
feed_use <- readRDS(file = file.path(filePath2, "feed_use.rds"))

land_use <- feed_use %>%
	left_join(yields_dm, by = c("yield_data_key" = "feed", "region"))  %>%
	left_join(feed_data,  by = c("yield_data_key" = "feed")) %>%
	mutate(
		land_use_ha = total_feed_cons_kg / (land_use_factor * dm_yield_kg_per_ha),
		land_use_ha_per_animal = feed_consumption_kg / (land_use_factor * dm_yield_kg_per_ha),		
  		land_use_ha_per_animal = if_else(total_feed_cons_kg == 0, 0, land_use_ha_per_animal)
	)

saveRDS(land_use, file = file.path(filePath2, "LU_on_farm.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++