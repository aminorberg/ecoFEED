rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

animal_production <- readRDS(file = file.path(filePath2, "animal_production.rds"))
feed_data <- readRDS(file = file.path(filePath2, "feed_data.rds"))

nutritional_values <- readRDS(file = file.path(filePath2, "nutritional_values.rds"))

food_prod_per_animal_per_year_all_values <- 
	readRDS(file = file.path(filePath2, "food_prod_per_animal_per_year_all_values.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

yield_groups_lookup <- readRDS(file = file.path(filePath2, "yield_groups.rds")) %>%
	tibble::enframe(name = "crop", value = "feed") %>%	
	unnest(feed)

cult_yield_rename_lookup <- readRDS(file = file.path(filePath2, "cult_yield_rename.rds")) %>%
	tibble::enframe(name = "yield_from", value = "crop") %>%	
	unnest(crop)
	
animal_diets <- readRDS(file.path(filePath2, "animal_diets.rds"))
animal_nos <- readRDS(file.path(filePath2, "animal_nos.rds"))


cult_LU_by_sect <- readRDS(file = file.path(filePath2, "cult_LU_by_sect.rds"))
cult_LU_by_sect_areas <- cult_LU_by_sect %>%
	group_by(sector, region) %>%
	summarise(
		cult_area = sum(area)
	)
	
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

N_P_in_diet <- animal_diets %>%
	filter(feed != "Industrial_total") %>%
	filter(feed != "Industrial_other") %>%
	mutate(	sector = str_extract(animal, "dairy|beef|sheep|pork|poultry|eggs")) %>%
	left_join(feed_data, by = c("feed_data_key" = "feed")) %>%
	mutate(		
		N_in_diet_kg_per_animal_per_year = N_factor * feed_consumption_kg,
		P_in_diet_kg_per_animal_per_year = P_factor * feed_consumption_kg
	)

# moving finishing heifers and bulls from the dairy sector to the beef sector
N_P_in_diet <- N_P_in_diet %>%
	mutate(sector = case_when(
    	   animal == "heifers_from_dairy" ~ "beef",
    	   animal == "bulls_from_dairy" ~ "beef",
    	   TRUE ~ sector
  		))
  		
N_P_in_diet_totals <- N_P_in_diet %>%
	left_join(animal_production %>% select(animal, animal_production_group), by = "animal") %>%
 	group_by(sector, animal) %>%
	summarise(
		N_in_diet_all_feeds = sum(N_in_diet_kg_per_animal_per_year, na.rm = TRUE),
		P_in_diet_all_feeds = sum(P_in_diet_kg_per_animal_per_year, na.rm = TRUE)
	)
# NB! these^ results are used for cross-validation with reference values 
# in table #3 in the main text
# data.frame(N_P_in_diet_totals)

P_N_in_food_produce <- food_prod_per_animal_per_year_all_values %>%
	left_join(nutritional_values %>% select(-dm_factor), by = "product") %>%
	mutate(
		N_in_prod = (dm_prod_kg_per_animal * protein_g_per_kg_dm) /1000 /6.25,
		P_in_prod = (dm_prod_kg_per_animal * P_g_per_kg_dm) /1000
	) %>% 
	group_by(sector, animal) %>%
	summarise(
		N_in_prod_sum = sum(N_in_prod,  na.rm = TRUE),
		P_in_prod_sum = sum(P_in_prod, na.rm = TRUE)
	) %>%
	left_join(animal_production %>% select(animal, diet_group), by = "animal") %>%
	group_by(diet_group) %>%
	# NB! nutrients from milk and meat in dairy sector were combined to one
	summarise(
		N_in_prod_sum = sum(N_in_prod_sum),
		P_in_prod_sum = sum(P_in_prod_sum)
	)

# fractions of manure left on pasture
pasture_manure_factors <- read_excel(master_file_path, sheet = "4_1_Support_GHG")[, 1:4] %>%
  	filter(factor_type %in% "Manure_on_pasture") %>%
	mutate(factor_value = as.numeric(factor_value)) %>%
	pivot_wider(
		names_from = factor_type,
		values_from = factor_value
	)

# total inputs in manure
	# calculated as on the difference between the produced milk/meat
	# and the nutrients of the whole animal diet (incl. byproducts)
	# per animal, per year, hence same for all areas
P_N_inputs_manure <- P_N_in_food_produce %>%
		left_join(N_P_in_diet_totals, by = c("diet_group" = "animal")) %>%
		left_join(pasture_manure_factors %>% select(-animal), by = "sector") %>%
		mutate(
			N_input_manure_tot = N_in_diet_all_feeds - N_in_prod_sum,
			P_input_manure_tot = P_in_diet_all_feeds - P_in_prod_sum,
			N_input_manure_pasture = N_input_manure_tot * Manure_on_pasture,
			P_input_manure_pasture = P_input_manure_tot * Manure_on_pasture,
			N_input_manure_manag = N_input_manure_tot - N_input_manure_pasture,
			P_input_manure_manag = P_input_manure_tot - P_input_manure_pasture
		) 
# NB! these^ results are used for cross-validation with reference values 
# in table #3 in the main text
# data.frame(P_N_inputs_manure)

# inputs in manure per ha, by region
	# inputs in manure per animal are the same, but animal numbers, harvest levels, etc, depend on the region
P_N_in_manure <- animal_nos  %>%
	left_join(P_N_inputs_manure, by = c("sector", "animal" = "diet_group")) %>%
	mutate(
		N_input_manure_tot_kg = N_input_manure_tot * no_of_real_animals,
		P_input_manure_tot_kg = P_input_manure_tot * no_of_real_animals
	)

P_N_in_manure_sector_sums <- P_N_in_manure  %>%
	group_by(sector, region) %>%
	summarise(
		N_input_manure_tot_kg = sum(N_input_manure_tot_kg, na.rm = TRUE),
		P_input_manure_tot_kg = sum(P_input_manure_tot_kg, na.rm = TRUE)
	) %>%
	left_join(cult_LU_by_sect_areas, by = c("sector", "region")) %>%
	mutate(
			N_input_manure_tot_kg_per_ha = N_input_manure_tot_kg / cult_area,
		P_input_manure_tot_kg_per_ha = P_input_manure_tot_kg / cult_area,

	)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

saveRDS(N_P_in_diet, file.path(filePath2, "N_P_in_diets.rds"))
saveRDS(P_N_inputs_manure, file.path(filePath2, "P_N_inputs_manure.rds"))
saveRDS(P_N_in_manure, file.path(filePath2, "P_N_in_manure.rds"))
saveRDS(P_N_in_manure_sector_sums, file.path(filePath2, "P_N_in_manure_sector_sums.rds"))

write.csv(P_N_inputs_manure, file.path(filePath2, "P_N_inputs_manure.csv"))
write.csv(P_N_in_manure_sector_sums, file.path(filePath2, "P_N_in_manure_sector_sums.csv"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
