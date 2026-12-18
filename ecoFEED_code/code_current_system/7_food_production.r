rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Food production
# the quantity of protein and calories (in ASF) produced per animal
# calculated by multiplying the sector sum production levels
# with the no. of animals, for each sector

# per ha values are calculated using type (2) land-area, 
# i.e. productive land, excl. fallows

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

food_prod_per_animal_per_year <- 
	readRDS(file = file.path(filePath2, "food_prod_per_animal_per_year.rds"))

food_prod_per_animal_per_year_all_values <- 
	readRDS(file = file.path(filePath2, "food_prod_per_animal_per_year_all_values.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

animal_nos <- read_excel(master_file_path, sheet = "2_3_Animals_numbers") %>%
	rename(
		region 		= "Region",
    	dairy       = contains("Dairy"),
    	beef 		= contains("Beef"),
    	pork        = contains("Pork"),
    	poultry     = contains("Broilers"),
    	eggs        = contains("Eggs"),
    	sheep       = contains("Sheep")
	) %>%
	pivot_longer(
    	cols = c(dairy, beef, pork, poultry, eggs, sheep),
    	names_to = "sector",
    	values_to = "no_of_animals"
    )

animal_production <- readRDS(file = file.path(filePath2, "animal_production.rds")) %>%
	mutate(
    	sector = case_when(
      		animal == "heifers_from_dairy" ~ "dairy",
      		animal == "bulls_from_dairy" ~ "dairy",
      	TRUE ~ as.character(sector)
    	)
  	)

animal_shares <- readRDS(file = file.path(filePath2, "animal_shares.rds"))

animal_nos <- animal_production[, c("sector", "animal")] %>% 
	left_join(animal_nos, by = c("sector")) %>%
	left_join(animal_shares, by = c("region", "animal")) %>%
	mutate(
		no_of_real_animals = no_of_animals * Share
	) %>% 
	mutate(
    	sector = case_when(
      		animal == "heifers_from_dairy" ~ "beef",
      		animal == "bulls_from_dairy" ~ "beef",
      	TRUE ~ as.character(sector)
    	)
  	) %>% select(-Animal)

saveRDS(animal_nos, file = file.path(filePath2, "animal_nos.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

food_prod <- animal_nos %>%
	left_join(food_prod_per_animal_per_year_all_values, by = c("sector", "animal")) %>%
	mutate(
		food_prod_kg_dm_per_region = 
			dm_prod_kg_per_animal * no_of_real_animals
	) 
saveRDS(food_prod, file = file.path(filePath2, "food_prod_all_sectors.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

cult_LU_by_sect <- readRDS(file = file.path(filePath2, "cult_LU_by_sect.rds"))
cult_LU_by_sect_sums <- cult_LU_by_sect %>%
	group_by(sector, region) %>%
	summarise(
		cult_area = sum(area)
	)

food_prod <- food_prod %>%
	mutate(product = na_if(product, "NA")) %>%
  	drop_na(product) %>%
  	group_by(sector, region, product) %>%
	summarise(
		no_of_real_animals = sum(no_of_real_animals, na.rm = TRUE),
		food_prod_kg_dm_per_region = sum(food_prod_kg_dm_per_region, na.rm = TRUE)
	)  %>% data.frame()

food_production <- food_prod %>%
	left_join(cult_LU_by_sect_sums, by = c("sector", "region")) %>%
	mutate(
		food_prod_kg_dm_per_ha = food_prod_kg_dm_per_region / cult_area
	)

saveRDS(food_production, file = file.path(filePath2, "food_production.rds"))
write.csv(food_production, file = file.path(filePath2, "food_production.csv"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

