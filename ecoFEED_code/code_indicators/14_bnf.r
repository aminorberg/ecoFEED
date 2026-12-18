rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Biological N fixation: for clover silage, faba beans and peas 

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

BNF <- read_excel(master_file_path, sheet = "4_2_Support_BNF") %>%
	rename(
    	clover_grass = contains("Clover"),
    	fababean = contains("Faba"),
    	peas = contains("Pea"),
    	silage = contains("Silage")
    ) %>%
	pivot_longer(
		cols = -BNF,
		names_to = "feed",
		values_to = "value"
		)  %>%
	pivot_wider(
		names_from = BNF,
	values_from = value
		) %>%
	rename(bnf_factor = contains("Factor"))

N_P_in_harvest <- readRDS(file.path(filePath2, "N_P_in_harvest.rds"))

BNF_sectors <- N_P_in_harvest %>%
	filter(feed %in% BNF$feed)  %>%
	left_join(BNF, by = "feed") %>%
	mutate(
		N_fixed = (((alphaCult * N_in_harvest) / NHI) + betaCult) * BGN * bnf_factor
	) %>%
	group_by(sector, region) %>%
  	summarise(
		area_sums = sum(area_sums, na.rm = TRUE),
  		BNF_per_region = sum(N_fixed, na.rm = TRUE)
  	) %>%
	mutate(
  		BNF_per_ha = BNF_per_region / area_sums
	)

saveRDS(BNF_sectors, file.path(filePath2, "BNF_sectors.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
