rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# production and land-use data

cult_LU_by_sect <- readRDS(file = file.path(filePath2, "cult_LU_by_sect.rds"))
cult_LU_sums <- cult_LU_by_sect %>%
	group_by(sector, region) %>%
	summarise(
		cult_area = sum(area, na.rm = TRUE)
	)

food_production <- readRDS(file = file.path(filePath2, "food_production.rds"))

nutritional_values <- readRDS(file = file.path(filePath2, "nutritional_values.rds"))

# Nutrient balance:
# N balance: N input in fertilizers + Biological nitrogen fixation + N input in manure - N output in harvest
# P balance: P input in fertilizers + P input in manure - P output in harvest

LU_ferti_all_sectors <- readRDS(file = file.path(filePath2, "LU_ferti_all_sectors.rds"))
BNF_sectors <- readRDS(file = file.path(filePath2, "BNF_sectors.rds"))

P_N_in_manure_sector_sums <- readRDS(file = file.path(filePath2, "P_N_in_manure_sector_sums.rds"))
N_P_in_harvest <- readRDS(file.path(filePath2, "N_P_in_harvest.rds"))

N_P_in_harvest_tot <- N_P_in_harvest %>%
	group_by(sector, region) %>%
	summarise(
		N_in_harvest_tot = sum(N_in_harvest, na.rm = TRUE),
		P_in_harvest_tot = sum(P_in_harvest, na.rm = TRUE)
	) %>%
	left_join(cult_LU_sums, by = c("region", "sector")) %>%
	mutate(
		N_in_harvest_per_ha = N_in_harvest_tot / cult_area,
		P_in_harvest_per_ha = P_in_harvest_tot / cult_area
	)

nutrient_flows <- LU_ferti_all_sectors %>%
	left_join(BNF_sectors, by = c("region", "sector"))	%>%
	left_join(P_N_in_manure_sector_sums  %>% select(region, 
										sector, 
										N_input_manure_tot_kg,
										P_input_manure_tot_kg,
										N_input_manure_tot_kg_per_ha,
										P_input_manure_tot_kg_per_ha), 
			  by = c("region", "sector")) %>%
	left_join(N_P_in_harvest_tot %>% select(region, 
										sector, 
									 	N_in_harvest_tot,
									 	P_in_harvest_tot,									   
									 	N_in_harvest_per_ha, 
									 	P_in_harvest_per_ha), 
			   by = c("sector", "region"))

nutrient_balance <- nutrient_flows %>%
	mutate(
		N_balance_tot = N_input_in_fert_region + BNF_per_region + N_input_manure_tot_kg - N_in_harvest_tot,
		P_balance_tot = P_input_in_fert_region + P_input_manure_tot_kg - P_in_harvest_tot,
		N_balance_per_ha = N_input_in_fert_region_per_ha + BNF_per_ha + N_input_manure_tot_kg_per_ha - N_in_harvest_per_ha,
		P_balance_per_ha = P_input_in_fert_region_per_ha + P_input_manure_tot_kg_per_ha - P_in_harvest_per_ha
	) %>%
	select(region, sector, N_balance_tot, P_balance_tot, N_balance_per_ha, P_balance_per_ha)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# GHG emissions: CO2eqv kg
	# per ha on-farm area
	# per kg food produced
	# sector totals

all_ghgs_CO2eqv <- readRDS(file.path(filePath2, "all_ghgs_CO2eqv.rds"))

food_production_dm <- food_production %>% 
	group_by(sector, region) %>%
	summarise(
		food_prod_kg_dm_per_region = sum(food_prod_kg_dm_per_region, na.rm = TRUE),
		food_prod_kg_dm_per_ha = sum(food_prod_kg_dm_per_ha, na.rm = TRUE)
	)

all_ghgs_CO2eqv <- all_ghgs_CO2eqv %>% 
	left_join(food_production_dm, c("sector", "region")) %>% 
	mutate(
		all_ghgs_CO2eqv_per_dm_food = all_ghgs_CO2eqv / food_prod_kg_dm_per_region
	)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Food production: protein produced / land-area on farm; total per sector

food_prod_current <- readRDS(file = file.path(filePath2, "food_production.rds"))

food_prod_current_protein <- food_prod_current  %>%
	left_join(nutritional_values %>% select(product, protein_g_per_kg_dm), by = "product") %>%
	mutate(
		food_prod_kg_protein_per_region = (food_prod_kg_dm_per_region * protein_g_per_kg_dm) /1000,
		food_prod_kg_protein_per_ha = (food_prod_kg_dm_per_ha * protein_g_per_kg_dm) /1000
	)
saveRDS(food_prod_current_protein, file.path(filePath2, "food_prod_current_protein.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# common order

regions_order <- unique(c("Finland", rev(unique(food_prod_current_protein$region))))

food_prod_current_all <- food_prod_current_protein %>%
	arrange(sector, match(region, regions_order))

nutrient_balance <- nutrient_balance %>%
	arrange(sector, match(region, regions_order))

nutrient_flows <- nutrient_flows %>%
	arrange(sector, match(region, regions_order))

all_ghgs_CO2eqv <- all_ghgs_CO2eqv %>%
	arrange(sector, match(region, regions_order))


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

write.csv(food_prod_current_all, file.path(filePath2, "food_prod_current_all.csv"))

saveRDS(nutrient_balance, file.path(filePath2, "nutrient_balance.rds"))
write.csv(nutrient_balance, file.path(filePath2, "nutrient_balance.csv"))

saveRDS(nutrient_flows, file.path(filePath2, "nutrient_flows.rds"))
write.csv(nutrient_flows, file.path(filePath2, "nutrient_flows.csv"))

saveRDS(all_ghgs_CO2eqv, file.path(filePath2, "all_ghgs_CO2eqv.rds"))
write.csv(all_ghgs_CO2eqv, file.path(filePath2, "all_ghgs_CO2eqv.csv"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

protein_self_sufficiency <- readRDS(file.path(filePath2, "protein_self_sufficiency.rds"))
land_self_sufficiency <- readRDS(file.path(filePath2, "land_self_sufficiency.rds"))

protein_self_sufficiency <- protein_self_sufficiency %>%
	arrange(sector, match(region, regions_order))

land_self_sufficiency <- land_self_sufficiency %>%
	arrange(sector, match(region, regions_order))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

saveRDS(protein_self_sufficiency, file.path(filePath2, "protein_self_sufficiency.rds"))
write.csv(protein_self_sufficiency, file.path(filePath2, "protein_self_sufficiency.csv"))

saveRDS(land_self_sufficiency, file.path(filePath2, "land_self_sufficiency.rds"))
write.csv(land_self_sufficiency, file.path(filePath2, "land_self_sufficiency.csv"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
