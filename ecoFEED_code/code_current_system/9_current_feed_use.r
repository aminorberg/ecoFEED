rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# feed use: feed consumption in on-farm and industrial feeds =
# grass, cereal, annual legumes and oilseed crop consumption by animals,
# multiplied by the number of the animals

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

animal_diets <- read_excel(master_file_path, sheet = "2_1_Animals_diets")
animal_diets <- animal_diets %>%
	rename(
		feed = Feed,
		dairy_cows = Dairy_cows,
		beef_suckler_cows = Beef_suckler_cows,
		beef_replacement_heifers = Beef_beef_replacement_heifers,
		beef_heifers = Beef_beef_finishing_heifers,
		beef_bulls = Beef_beef_finishing_bulls,
		heifers_from_dairy = Beef_dairy_finishing_heifers,
		bulls_from_dairy = Beef_dairy_finishing_bulls,
		beef_breeding_bulls = Beef_beef_breeding_bulls,
		poultry = Broilers,
    	pork = contains("Pork"),
    	eggs = contains("Egg"),
    	sheep = contains("Sheep")
	) %>%
	pivot_longer(
    	cols = c(dairy_cows, 
    			 heifers_from_dairy, 
    			 bulls_from_dairy, 
    			 beef_suckler_cows, 
    			 beef_replacement_heifers, 
    			 beef_heifers, 
    			 beef_bulls, 
    			 beef_replacement_heifers,
    			 beef_breeding_bulls, 
    			 pork, 
    			 poultry, 
    			 eggs, 
    			 sheep),
    	names_to = "animal",
    	values_to = "feed_consumption_kg"
    	)
saveRDS(animal_diets, file = file.path(filePath2, "animal_diets.rds"))

animal_nos <- readRDS(file = file.path(filePath2, "animal_nos.rds"))

feed_use <- animal_diets %>%
	left_join(animal_nos, by = c("animal"), relationship = "many-to-many")

feed_use <- feed_use %>%
	mutate(
		total_feed_cons_kg = feed_consumption_kg * no_of_real_animals
	) %>%
	filter(feed != "Industrial_total") %>%
	filter(feed != "Industrial_other")

saveRDS(feed_use, file = file.path(filePath2, "feed_use.rds"))
write.csv(feed_use, file = file.path(filePath2, "feed_use.csv"))

# total food consumption per animal (group), based on the realised number of animals,
# ie, after accounting for animal shares

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

