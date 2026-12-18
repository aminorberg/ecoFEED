rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# Standardize herd structure and animal production identifiers, 
# and save prepared RDS-files for later workflow stages
#
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Herd structure (animal shares)

animal_shares <- read_excel(master_file_path, sheet = "2_2_Animals_herd_structures") %>%
	mutate(animal = fct_recode(Animal,
    	dairy_cows = "Dairy_cows",
    	dairy_cull_cows = "Dairy_cull_cows",
    	dairy_surplus_heifers = "Dairy_surplus_heifers",
    	heifers_from_dairy = "Beef_dairy_finishing_heifers",
    	dairy_replacement_heifers = "Dairy_replacement_heifers",
    	bulls_from_dairy = "Beef_dairy_finishing_bulls",
    	beef_suckler_cows = "Beef_suckler_cows",
    	beef_cull_suckler_cows = "Beef_beef_cull_suckler_cows",
    	beef_heifers = "Beef_beef_finishing_heifers",
    	beef_bulls = "Beef_beef_finishing_bulls",
    	beef_replacement_heifers = "Beef_beef_replacement_heifers",
    	beef_breeding_bulls = "Beef_beef_breeding_bulls",
    	pork = "Pork",
    	eggs = "Eggs",
    	poultry = "Broilers",
    	sheep = "Sheep_ewe_incl_replacement_ewes",
    	sheep_lamb = "Sheep_lamb"
	)) %>%
	rename(region = "Region")

# Animal production

animal_production <- read_excel(master_file_path, sheet = "2_4_Animals_production") %>%
	mutate(animal = fct_recode(Animal,
    	dairy_cows = "Dairy_cows",
    	dairy_cull_cows = "Dairy_cull_cows",
    	dairy_surplus_heifers = "Dairy_surplus_heifers",
    	heifers_from_dairy = "Beef_dairy_finishing_heifers",
    	dairy_replacement_heifers = "Dairy_replacement_heifers",
    	bulls_from_dairy = "Beef_dairy_finishing_bulls",
    	beef_suckler_cows = "Beef_suckler_cows",
    	beef_cull_suckler_cows = "Beef_beef_cull_suckler_cows",
    	beef_heifers = "Beef_beef_finishing_heifers",
    	beef_bulls = "Beef_beef_finishing_bulls",
    	beef_replacement_heifers = "Beef_beef_replacement_heifers",
    	beef_breeding_bulls = "Beef_beef_breeding_bulls",
    	pork = "Pork",
    	eggs = "Eggs",
    	poultry = "Broilers",
    	sheep = "Sheep_ewe_incl_replacement_ewes",
    	sheep_lamb = "Sheep_lamb"
	))

animal_production <- animal_production %>%
	mutate(sector = fct_recode(animal,
    	dairy = "dairy_cows",
    	dairy = "dairy_cull_cows",
    	dairy = "dairy_replacement_heifers",
    	dairy = "dairy_surplus_heifers",
    	beef = "heifers_from_dairy",
    	beef = "bulls_from_dairy",
    	beef = "beef_replacement_heifers",
    	beef = "beef_breeding_bulls",
    	beef = "beef_suckler_cows",
    	beef = "beef_cull_suckler_cows",
    	beef = "beef_heifers",
    	beef = "beef_bulls",
    	pork = "pork",
    	eggs = "eggs",
    	poultry = "poultry",
    	sheep = "sheep",
    	sheep = "sheep_lamb"
  	)) %>%
  	select(-Animal)

animal_production <- animal_production %>%
	mutate(Product = fct_collapse(animal,
    		milk = "dairy_cows",
			"NA" = c("dairy_replacement_heifers",
					 "beef_suckler_cows",
					 "beef_replacement_heifers",
					 "beef_breeding_bulls"),
			beef_meat = c("dairy_cull_cows", # dairy sektori
						  "dairy_surplus_heifers", # dairy sektori
						  "heifers_from_dairy", # beef sektori
						  "bulls_from_dairy", # beef sektori
						  "beef_cull_suckler_cows", # beef sektori
						  "beef_heifers", # beef sektori
						  "beef_bulls"), # beef sektori      		
        	pork_meat = "pork",
      		eggs = "eggs",
      		poultry_meat = "poultry",
			sheep_meat = c("sheep",
						   "sheep_lamb")
  	)) %>%
	rename(
    	product = Product,
    	production_kg_per_animal_per_year = "Production in kg"
    )

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

saveRDS(animal_production, file = file.path(filePath2, "animal_production.rds"))
saveRDS(animal_shares, file = file.path(filePath2, "animal_shares.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
