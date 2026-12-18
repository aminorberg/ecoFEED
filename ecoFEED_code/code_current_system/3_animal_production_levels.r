rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# Calculate animal production levels per animal, herd animal and herd,
# combine milk and beef production from dairy sector,
# save the coefficient of the proportions for later
#
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

nutritional_values <- readRDS(file = file.path(filePath2, "nutritional_values.rds"))
animal_production <- readRDS(file = file.path(filePath2, "animal_production.rds"))
animal_shares <- readRDS(file = file.path(filePath2, "animal_shares.rds"))

# Production per animal and production per animal
food_prod_per_animal_per_year_all_values <- animal_production %>%
	left_join(nutritional_values[,c("product", "dm_factor")], by = "product") %>%
	mutate(
		dm_prod_kg_per_animal = as.numeric(production_kg_per_animal_per_year) * dm_factor,
	)
# gives out warning; NAs caused by animals in the herd that do not have production

# Proportions of milk/meat produced by the dairy cow 
# (milking; culling, surplus heifers; replacement heifers for dairy cows have no production)
dairy_sector_coef_dm_milk_meat <- 
	food_prod_per_animal_per_year_all_values %>%
		left_join(animal_shares, "animal") %>%
		filter(region == "Finland") %>%
		select(-region) %>%
		filter(sector == "dairy") %>%
		mutate(dm_prod_kg_per_herd_animal = dm_prod_kg_per_animal * Share) %>%
		drop_na(dm_prod_kg_per_herd_animal) %>%
		group_by(product) %>%
		summarise(
			dm_tot = sum(dm_prod_kg_per_herd_animal)
		) %>%
		mutate(coef_milk_meat = dm_tot / sum(dm_tot))
saveRDS(dairy_sector_coef_dm_milk_meat, file = file.path(filePath2, "dairy_sector_coef_dm_milk_meat.rds"))

# Food production per animal, combining the different stages:
	# dairy: (milking) dairy cow + surplus heifer + cull dairy cow;
		# (replacement heifers have no production)
	# beef: suckler cow + suckler cull cown + beef_replacement_heifers;
		# (culled breeding bulls factored in the suckler cows)
	# for all the others, the different stages are integrated into the one animal

# nb! meat and milk of dairy cows in combined into single number of dry matter
# needs to be separated using the coefficient^

food_prod_per_animal_per_year <- food_prod_per_animal_per_year_all_values %>%
	group_by(animal_production_group, sector) %>%
# 	group_by(animal_production_group, sector, region) %>%
	summarise(
		dm_prod_kg_per_animal = sum(dm_prod_kg_per_animal, na.rm = TRUE)
	) %>%
	rename(animal = animal_production_group) %>%
	filter(animal != "NA")

saveRDS(food_prod_per_animal_per_year_all_values, 
		file = file.path(filePath2, "food_prod_per_animal_per_year_all_values.rds"))
saveRDS(food_prod_per_animal_per_year, 
		file = file.path(filePath2, "food_prod_per_animal_per_year.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++