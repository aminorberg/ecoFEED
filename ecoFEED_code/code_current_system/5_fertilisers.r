rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# Matching fertiliser inputs data identifiers with yield data identifiers
#
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Nurtients in feeds (N and P)

N_P_input_fert <- read_excel(master_file_path, sheet = "3_2_Feed_crop_N_and_P_fertil")
N_P_inputs <- N_P_input_fert %>%
	mutate(feed = recode(Crop,
		Wheat = "wheat",
		Rye = "rye",
		Peas = "peas",
		"Faba beans" = "fababean",
		Oats = "oats",
		"Mixed cereals" = "cereal_mix",
		"Silage" = "silage",
		"Clover grass" = "clover_grass",
		"Potatoes" = "potatoes_total",
		"Pasture" = "pasture",
		Flax = "flaxseed",
		Hemp = "hempseed",
		"Barley feed" = "barley",
		"Barley malt" = "barley_malt",
		Rapeseed = "rapeseed",
		Caraway = "caraway",
		.default = "NA"
	)) %>%
	rename(
		region = "Region",
		N_kg_per_ha = "N kg/ha",
		P_kg_per_ha = "P kg/ha"
	)

# duplicating some fertilisation levels for missing plants
N_P_inputs <- N_P_inputs %>%
  bind_rows(
    N_P_inputs %>%
      filter(feed == "rapeseed") %>%   # pick row to duplicate
      mutate(
        feed = "rapeseed_rapa_oleifera"
      )
  )	 %>%
  bind_rows(
    N_P_inputs %>%
      filter(feed == "rapeseed") %>% 
      mutate(
        feed = "rapeseed_napus"
      )
  )	 %>%
  bind_rows(
    N_P_inputs %>%
      filter(feed == "rapeseed") %>% 
      mutate(
        feed = "rapeseed_meal"
      )
  )	 %>%
  bind_rows(
    N_P_inputs %>%
      filter(feed == "hempseed") %>%
      mutate(
      feed = "hempseed_meal"
      )
  )

saveRDS(N_P_inputs, file = file.path(filePath2, "N_P_inputs.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
