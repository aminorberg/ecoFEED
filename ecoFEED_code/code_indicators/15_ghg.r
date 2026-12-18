rm(list = ls(all = TRUE)) ; gc()

# run the script with subpaths and packages specified
source(file.path("ecoFEED_code", "0_paths_pkgs.r"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

animal_nos <- readRDS(file.path(filePath2, "animal_nos.rds"))
feed_data <- readRDS(file = file.path(filePath2, "feed_data.rds"))

GHG_factors <- read_excel(master_file_path, sheet = "4_1_Support_GHG")
GHG_factors <- GHG_factors[, 1:4]
GHG_factors$factor_value <- as.numeric(GHG_factors$factor_value)

# EF4, volatilisation, N2 loss, EF1 fert/org, GWP_CH4, GWP_N2O
GHG_factors_common <- GHG_factors %>%
	filter(animal == "all") %>%
	pivot_wider(
		names_from = factor_type,
		values_from = factor_value
	)

CH4_manure <- GHG_factors %>%
	filter(factor_type == "CH4_manure") %>%
	pivot_wider(
		names_from = factor_type,
		values_from = factor_value
	)

GHG_factors <- GHG_factors %>%
	filter(animal != "all") %>%
	filter(factor_type != "CH4_manure") %>%
	pivot_wider(
		names_from = factor_type,
		values_from = factor_value
	)

# nutrients in manure
P_N_inputs_manure <- readRDS(file.path(filePath2, "P_N_inputs_manure.rds"))

# N2O emissions from manure on pasture and manure management
# per animal
N20_emissions_from_manure <- P_N_inputs_manure %>%
	left_join(GHG_factors %>% select(-Manure_on_pasture), by = "sector") %>%
	mutate(
		direct_N2O_manure_pasture = N_input_manure_pasture * EF3PRP,
		indirect_N2O_manure_pasture = N_input_manure_pasture * 
									  GHG_factors_common$Frac_GASM * 
									  GHG_factors_common$EF4_factor,
		total_N2O_manure_pasture = direct_N2O_manure_pasture + indirect_N2O_manure_pasture,
		direct_N2O_manure_manag = N_input_manure_manag * EF3_factor,
		indirect_N2O_manure_manag = N_input_manure_manag * 
									GHG_factors_common$Frac_GASMS * 
									GHG_factors_common$EF4_factor,
		total_N2O_manure_manag = direct_N2O_manure_manag + indirect_N2O_manure_manag,
		direct_N2O_from_manure_applic = N_input_manure_manag * 
		   (1 - GHG_factors_common$Frac_GASMS - GHG_factors_common$N2_loss - EF3_factor) *
		   GHG_factors_common$EF1org,
		indirect_N2O_from_manure_applic = N_input_manure_manag * 
		   (1 - GHG_factors_common$Frac_GASMS - GHG_factors_common$N2_loss - EF3_factor) *
		   GHG_factors_common$Frac_GASM *
		   GHG_factors_common$EF4_factor,
		total_N2O_manure_applic = direct_N2O_from_manure_applic + indirect_N2O_from_manure_applic,
		total_N2O_from_manure = total_N2O_manure_pasture + total_N2O_manure_manag + total_N2O_manure_applic
		)
saveRDS(N20_emissions_from_manure, file.path(filePath2, "N20_emissions_from_manure_per_animal.rds"))


# N2O emissions from manure on pasture and manure management
# per sector and region

cult_LU_by_sect_areas <- readRDS(file = file.path(filePath2, "cult_LU_by_sect.rds")) %>%
	group_by(sector, region) %>%
	summarise(
		cult_area = sum(area)
	)

N20_emissions_from_manure_per_sector_region <- N20_emissions_from_manure %>%
	left_join(animal_nos, c("diet_group" = "animal", "sector")) %>%
	mutate(
		sector_total_N2O_from_manure = total_N2O_from_manure * no_of_real_animals
	) %>%
	group_by(sector, region) %>%
	summarise(
		sector_total_N2O_from_manure = sum(sector_total_N2O_from_manure)
	)  %>%
	left_join(cult_LU_by_sect_areas, c("region", "sector")) %>% 
	mutate(cult_area = coalesce(cult_area, 0)) %>%
	mutate(
		sector_total_N2O_from_manure_per_ha = sector_total_N2O_from_manure /cult_area				
	)

# N2O emissions from mineral nitrogen fertilisers
N20_from_ferti <- readRDS(file = file.path(filePath2, "LU_ferti_all_sectors.rds")) %>%
	mutate(
		indirect_N2O_from_ferti_region = N_input_in_fert_region * 
										 GHG_factors_common$Frac_GASF * 
										 GHG_factors_common$EF4_factor,
		indirect_N2O_from_ferti_per_ha = N_input_in_fert_region_per_ha * 
										 GHG_factors_common$Frac_GASF * 
										 GHG_factors_common$EF4_factor,
		direct_N2O_from_ferti_region = N_input_in_fert_region * GHG_factors_common$EF1fert,
		direct_N2O_from_ferti_per_ha = N_input_in_fert_region_per_ha * GHG_factors_common$EF1fert,
		total_N2O_from_ferti_region = direct_N2O_from_ferti_region + indirect_N2O_from_ferti_region,
		total_N2O_from_ferti_per_ha = direct_N2O_from_ferti_per_ha + indirect_N2O_from_ferti_per_ha
	) %>%
	select(sector, region, 
		   indirect_N2O_from_ferti_region, indirect_N2O_from_ferti_per_ha, 
		   direct_N2O_from_ferti_region, direct_N2O_from_ferti_per_ha,
		   total_N2O_from_ferti_region, total_N2O_from_ferti_per_ha)

saveRDS(N20_from_ferti, file.path(filePath2, "N20_from_ferti.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Calculating total N2O emissions across the sources included in the workflow: 
# Add direct emissions from pasture deposition (step 3), 
# total emissions from manure management (step 6), 
# direct emissions from manure application (step 7), 
# and direct emissions from mineral fertiliser application (step 8)

N20_emissions_all_per_sector_region <- N20_emissions_from_manure_per_sector_region  %>%
	left_join(N20_from_ferti, c("sector", "region")) %>%
	mutate(
		total_N2O_from_ferti_region = coalesce(total_N2O_from_ferti_region, 0)
	) %>%
	mutate(
		N20_emissions_all_sources = sector_total_N2O_from_manure + total_N2O_from_ferti_region,
		N20_emissions_all_sources_per_ha = sector_total_N2O_from_manure_per_ha + total_N2O_from_ferti_per_ha,
		CO2eqv_from_N20_emissions = N20_emissions_all_sources * (44/28) * GHG_factors_common$GWP_N2O,
		CO2eqv_from_N20_emissions_per_ha = N20_emissions_all_sources_per_ha * (44/28) * GHG_factors_common$GWP_N2O,
	)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# CH4 emissions from manure management (in CO2eqvs per animal per year, and per region per year)  
CH4_from_manure_manag <- CH4_manure %>%
	left_join(animal_nos %>% filter(!str_detect(animal, "cull")), c("sector", "animal")) %>%	
	mutate(
		CO2eqv_per_ani_per_year = CH4_manure * GHG_factors_common$GWP_CH4,
		CO2eqv_per_year = CO2eqv_per_ani_per_year * no_of_real_animals
	) %>%
	group_by(sector, region) %>%
	summarise(
		CO2eqv_per_year = sum(CO2eqv_per_year, na.rm = TRUE)
	) %>%
	left_join(cult_LU_by_sect_areas, c("region", "sector")) %>% 
	mutate(cult_area = coalesce(cult_area, 0)) %>%
	mutate(
		CO2eqv_per_year_per_ha = CO2eqv_per_year /cult_area,
		CO2eqv_per_year_per_ha = if_else(is.nan(CO2eqv_per_year_per_ha), 
										 0, 
										 CO2eqv_per_year_per_ha)
	)
saveRDS(CH4_from_manure_manag, file.path(filePath2, "CH4_from_manure_manag.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# CH4 from ruminants, per animal per year in CO2eqvs

animal_diets_rumi <- readRDS(file.path(filePath2, "animal_diets.rds")) %>%
	filter(
    	str_detect(animal, "dairy|beef|sheep"),
    	feed_data_key != "NA",
    	!is.na(feed),
    	!feed %in% c("Industrial_total", "Industrial_other")
  	) %>%
  	mutate(
    	sector = if_else(animal %in% c("heifers_from_dairy", "bulls_from_dairy"), "beef",
      	str_extract(animal, "dairy|beef|sheep")
    )) %>%
  	left_join(feed_data, by = c("feed_data_key" = "feed")) %>%
  	left_join(GHG_factors %>% select(-animal), by = "sector")

EF_rumis <- animal_diets_rumi %>%
	mutate(
		EF_CH4_per_animal_per_year =
    		(GE_MJ_per_kg_dm * feed_consumption_kg) *
      		(CH4_conversion_factor_Ym / 100) / 55.65,
    	EF_CO2eqv_per_animal_per_year =
      		EF_CH4_per_animal_per_year * GHG_factors_common$GWP_CH4
  	) %>%
  	group_by(animal, sector) %>%
 	summarise(
		EF_CH4_per_animal_per_year = sum(EF_CH4_per_animal_per_year, na.rm = TRUE),
		EF_CO2eqv_per_animal_per_year = sum(EF_CO2eqv_per_animal_per_year, na.rm = TRUE)
  	)
# NB! these^ results are used for cross-validation with reference values 
# in table #3 in the main text
# data.frame(EF_rumis)

EF_rumis <- EF_rumis %>%
  	left_join(animal_nos, by = c("sector", "animal")) %>%
  	mutate(
		EF_CO2eqv_per_year =
      		EF_CO2eqv_per_animal_per_year * no_of_real_animals
  	) %>%
  	group_by(sector, region) %>%
  	summarise(
    	EF_CO2eqv_per_sector_year = sum(EF_CO2eqv_per_year, na.rm = TRUE)
  	) %>%
  	left_join(cult_LU_by_sect_areas, by = c("sector", "region")) %>%
  	mutate(
    	cult_area = coalesce(cult_area, 0),
    	EF_CO2eqv_per_ha = EF_CO2eqv_per_sector_year / cult_area
  	) %>%
  	select(-cult_area) 
  	
saveRDS(EF_rumis, file.path(filePath2, "EF_rumis.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# COMBINE all GHG emissions together, in CO2eqvs

all_ghgs_CO2eqv <- N20_emissions_all_per_sector_region %>%
	left_join(CH4_from_manure_manag, c("sector", "region")) %>%
	left_join(EF_rumis, c("sector", "region")) %>%
	mutate(
		all_ghgs_CO2eqv = rowSums(pick(CO2eqv_from_N20_emissions, 
								  	   CO2eqv_per_year, 
								  	   EF_CO2eqv_per_sector_year), 
								  na.rm = TRUE),
		all_ghgs_CO2eqv_per_ha = rowSums(pick(CO2eqv_from_N20_emissions_per_ha, 
											  CO2eqv_per_year_per_ha, 
											  EF_CO2eqv_per_ha), 
										 na.rm = TRUE)
	)  %>% 
	select(sector, region, all_ghgs_CO2eqv, all_ghgs_CO2eqv_per_ha)

saveRDS(all_ghgs_CO2eqv, file.path(filePath2, "all_ghgs_CO2eqv.rds"))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
