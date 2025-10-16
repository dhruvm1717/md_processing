# This script processes GCAM electricity generation outputs to IAMC template 
# Developed for the NGFS project, and works for GCAM 5.3
# Adriana Bryant, July 2025

# Code settings -----------------------------------------------------------
# # run settings 
# source("settings.R")

# set lists
state_names <- c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI",
                 "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI",
                 "MN", "MS", "MO", "MT", "NE", "NV", "NH", "NJ", "NM", "NY", "NC",
                 "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD", "TN", "TX", "UT",
                 "VT", "VA", "WA", "WV", "WI", "WY")

EMF_years <- c(2005, 2010, 2015, 2020, 2021, 2025, 2030, 2035, 2040, 2045, 2050)

long_columns <- c("scenario","region","var","year","value")


# Mapping files -----------------------------------------------------------


# read in mapping files
template <- read.csv(paste0(map_dir, "/usa_iamc_template.csv"))
elec_gen_map <- read.csv(paste0(map_dir, "/elec_gen_map_core.csv"), skip = 1) %>%
  gather_map()
elec_tech_map <- read.csv(paste0(map_dir, "/A23.elecS_tech_mapping.csv"), skip = 6)
elec_tech_map2 <- read.csv(paste0(map_dir, "/electech.csv"))
elec_sector_map <- read.csv(paste0(map_dir, "/electricity_sectors.csv"))
elec_gen_map_new <- read.csv(file.path(map_dir, "new_elec_gen_map.csv")) %>% 
  mutate(technology = gsub(",depth=1", "", technology ))%>%
  select(-c(X))
grid_mapping <- read.csv(file.path(map_dir, "states_grid_region.csv"), comment.char = "#")



elec_own_use <- read.csv(file.path(data_dir, 'L2235.TechCoef_elecownuse_FERC_USA.csv')) %>% 
  rename(grid_region = region, Year = year) %>% 
  select(grid_region, Year, coefficient)

# function to sum up state values to get usa value
state_to_us <- function(data){
  data %>%
    dplyr::filter(region %in% c(state_names, "USA")) %>%
    dplyr::group_by(scenario, var, year) %>%
    dplyr::summarise(value = sum(value, na.rm = T)) %>%
    ungroup() %>%
    dplyr::mutate(region = "USA") %>%
    return()
}

# GCAM RESULTS -----------------------------------------------------------------

## Rgcam workflow ----------------------------------------------------------


## database pull - will not upload db to github repo, get zipped from gdrive
# make connection to db

# how to load rgcam pacakge
# to isntall rgcam for the first time 
# install devtools() package
# then run this line 
## devtools::install_github('JGCRI/rgcam', build_vignettes=TRUE) 
# library(rgcam)
# 
# # project analysis dataframe
# # only change this when you dont want save any previous dbs for comparison purposes
# prj_dat <- 'src/db/elec_gen.dat'
# 
# 
# # Here you load the db you want to analyze or add to the current project analysis
# conn_dmd <- localDBConn('src/db', c('database_basexdb_262'))
# 
# # specify the scenario name as written in the configuration file
# scenario_name <- 'AP_Run262_execandlegisrollback_cpolstates'
# 
# 
# # load in query/batch queries you want to analyze (created .xml query from mainqueries.xml for all gcam-usa regions)
# query <- paste0(run_dir,'/batch_query_usaiamc.xml')
# 
# 
# # adds new scenario to the project .dat 
# prj <- addScenario(conn_dmd, 
#                        prj_dat, 
#                        scenario_name, 
#                        query, 
#                        clobber = TRUE)
# 
# query_xml <- read_xml(paste0(run_dir,'/batch_query_usaiamc.xml'))
# xml_structure(query_xml)
# 
# 
# # lists all scenarios in project .dat 
# scenarios <- listScenarios(prj)
# scenarios
# 
# 
# # list queries
# listQueries(prj, "AP_Run262_execandlegisrollback_cpolstates")
# 
# 
# # if you want to get rid of scenario in project .dat 
# #prj_dmd <- dropScenarios(prj,'AP_Run240_EA_solarwind')
# 
# 
# 
# #define current policy scenarios
# cm_scenarios <- c("AP_Run262_execandlegisrollback_cpolstates")
# 
# #define reference scenario
# ref_scen = "AP_Run262_execandlegisrollback_cpolstates"
# 

# ==============================================================================================

# Secondary Energy
# ==============================================================================================
# code adapated from GCAM_EMF37_reporting.R 
  # Contact Kiara Ordonoz Olazabal or Alicia Zhoa for processing clarification

# Fraction of refined liquids attributable to oil and bio
getQuery(prj, "refined liquids production by subsector") %>%
  dplyr::group_by(scenario,year) %>%
  dplyr::summarise(value = sum(value, na.rm = T)) %>%
  ungroup() %>%
  dplyr::rename(tot=value) %>%
  dplyr::filter(year %in% EMF_years) -> year_tots

getQuery(prj, "refined liquids production by subsector") %>%
  dplyr::group_by(scenario,region,sector,year) %>%
  dplyr::summarise(value=sum(value, na.rm = T)) %>%
  ungroup() %>%
  dplyr::left_join(year_tots, by=c("scenario","year")) %>%
  dplyr::mutate(value = value/tot) %>%
  dplyr::filter(year %in% EMF_years) %>%
  dplyr::rename(fracs = value) %>%
  dplyr::select(scenario,region,sector,year,fracs) -> liq_fracs
liq_fracs %>% dplyr::filter(grepl("oil",sector)) -> oil_fracs
liq_fracs %>% dplyr::filter(grepl("biomass",sector)) -> bio_fracs


# Within gas ccs retrofit sector, determine share of retrofit vs. no retrofit for each scenario
getQuery(prj, "gas CCS outputs")%>%
  rename(subsector_1 = subsector...6)%>%
  rename(subsector = subsector...5)%>%
  #rename(subsector_1 = subsector...4) %>%
  select(-sector, -subsector_1, -output) %>%
  group_by(scenario, region, year) %>%
  mutate(share = value/sum(value),
         share = ifelse(is.na(share), 0, share)) %>%
  #rename(subsector = subsector...6)%>%
  select(-value) -> CCS_retrofit_share
# Filter for gas generation

getQuery(prj, "elec gen by gen tech (cogen only)") %>%
  filter(region %in% c(state_names, "USA"),
         year >1990 & year <= 2055) %>%
  select(-c(technology)) %>% 
  rename(technology = subsector) -> elec_gen_cogen
  

getQuery(prj, "elec gen by gen tech and cooling tech (no cogen)") %>%
  rename(subsector_1 = subsector...5) %>%
  rename(subsector = subsector...6) %>%
  select(-technology) %>%
  mutate(technology = gsub(",depth=1", "", subsector_1 ))%>%
  select(-subsector_1, -sector, -subsector)  %>%
  bind_rows(elec_gen_cogen) %>% 
  group_by(Units, scenario, region, year, technology) %>% 
  summarise(value = sum(value)) %>%
  filter(technology %in% c("gas_base_CC", "gas_int_CC", "gas_subpeak_CC",
                           "gas_peak_CC")) %>%
  group_by(scenario, region, year, technology) %>%
  summarize(value = sum(value, na.rm = T)) %>%
  ungroup()  -> gas_original
# Most runs have gas CCS retrofits applied to base load and intermediate load, so filter for those two subsectors
# gas_original %>%
#   filter(
#          technology %in% c("gas_base_CC", "gas_int_CC")) %>%
#   group_by(scenario, region, year, technology) %>%
#   summarize(value = sum(value, na.rm = T)) %>%
#   ungroup()  -> gas_baseint_retrofit
# Run 193 only has baseload gas CCS, so treat it differently
gas_original %>%
  filter(
         technology %in% c("gas_base_CC")) %>%
  group_by(scenario, region, year, technology) %>%
  summarize(value = sum(value, na.rm = T)) %>%
  ungroup()  -> gas_base_retrofit
# Combine the two variables for the total gas subsectors that we need to apply retrofits to
gas_base_retrofit -> gas_retrofit
# Also create a variable for the remaining gas subsectors that don't have retrofit technology applied
gas_original%>%
  filter(technology %in% c("gas_subpeak_CC",
                           "gas_peak_CC", "gas_int_CC")) -> gas_remaining

# Apply retrofit shares to applicable gas subsectors
gas_retrofit %>%
  left_join(CCS_retrofit_share %>%
              filter(subsector == "retrofit")) %>%
  mutate(share = ifelse(is.na(share), 0, share),
         value = value*share,
         technology = gsub("CC", "CC_CCS", technology)) %>%
  select(scenario, region, year,technology, value) -> elec_gen_gasCCS
# Apply no retrofit shares to applicable gas subsectors
gas_retrofit%>%
  left_join(CCS_retrofit_share %>%
              filter(subsector == "no retrofit")) %>%
  mutate(share = ifelse(is.na(share), 1, share),
         value = value*share) %>%
  select(scenario, region, year,technology, value) %>%
  # bind to gas sectors that don't have retrofits
  full_join(gas_remaining) -> elec_gen_gas
# Calculate electricity generation, but filter out gas subsectors, and sub in the new variables from above
getQuery(prj, "elec gen by gen tech and cooling tech (no cogen)") %>%
  rename(subsector=subsector...5,
         subsector_1=subsector...6) %>%
  filter(region %in% c(state_names, "USA"),
         year >1990 & year <= 2055) %>%
  select(-technology) %>%
  mutate(technology = gsub(",depth=1", "", subsector_1 )) %>%
  select(-subsector_1, -sector, -subsector)%>%
  bind_rows(elec_gen_cogen) %>% 
  group_by(Units, scenario, region, year, technology) %>% 
  summarise(value = sum(value)) %>%
  filter(!technology %in% c( "gas_base_CC",
                             "gas_int_CC", "gas_subpeak_CC", "gas_peak_CC"))  %>%
  full_join(elec_gen_gasCCS) %>%
  full_join(elec_gen_gas) %>%
  left_join(elec_tech_map2, by = "technology") %>%
  #  full_join(getQuery(prj, "elec gen by gen tech") %>%
  #              filter(region %in% c(state_names, "USA"),
  #                     year >1990 & year <= 2055,
  #                     !grepl("cogen", technology)) %>%
  #              left_join(elec_tech_map2, by = "technology"))%>%
  mutate(sector = gsub("grid_storage", "storage", sector),
         sector = gsub("battery", "storage", sector),
         sector = gsub("refined liquids", "other", sector)) %>%
  group_by(scenario, sector, region, year) %>%
  summarise(value = sum(value, na.rm = T)) %>%
  ungroup() -> elec_gen
#Extract only gas values to join with the rest of the mapping file
elec_gen%>%
  #Modify the dataframe so it matches the mapping file
  mutate(region = "USA")%>%
  filter(sector=="gas CCS"|sector=="gas")%>%
  dplyr::filter(!is.na(value)) %>%
  mutate(sector = case_when(
    sector == "gas CCS" ~ "Secondary Energy|Electricity|Gas|w CCS",
    sector == "gas" ~ "Secondary Energy|Electricity|Gas|w/o CCS"))%>%
  mutate(var=sector)%>%
  select(-sector)%>%
  dplyr::group_by(scenario, region, year, var) %>%
  dplyr::summarise(value = sum(value, na.rm = T)) %>%
  ungroup() ->gas_elec_gen

elec_gen_cogen <- getQuery(prj, "elec gen by gen tech (cogen only)") %>%
  filter(region %in% c(state_names, "USA"),
         year >1990 & year <= 2055)

# Electricity generation
getQuery(prj, "elec gen by gen tech and cooling tech (no cogen)") %>%
  filter(region %in% (state_names))%>%
  rename(subsector = subsector...5)%>%
  #rename(other = technology)%>%i
  select(-technology, sector)%>%
  rename(technology = subsector...6)%>%
  mutate(technology = gsub(",depth=1", "", technology))%>%
  bind_rows(elec_gen_cogen) %>% 
  dplyr::left_join(elec_gen_map_new, by = c("subsector", "technology"))%>%
  dplyr::filter(!is.na(var)) %>%
  #dplyr::mutate(value = value * unit_conv) %>%
  dplyr::group_by(scenario, region, year, var,technology) %>%
  dplyr::summarise(value = sum(value, na.rm = T)) %>%
  ungroup() %>%
  dplyr::left_join(oil_fracs,by=c("scenario","year","region")) %>%
  dplyr::mutate(value = ifelse(grepl("Oil",var), value * fracs, value)) %>%
  dplyr::select(-fracs,-sector) %>%
  dplyr::left_join(bio_fracs, by=c("scenario","year","region")) %>%
  dplyr::mutate(value = ifelse(grepl("refined liquids",technology) & grepl("Biomass", var),
                               value * fracs, value)) %>%
  #There seems to be an issue with this previous part of the code
  dplyr::select(long_columns)%>%
  #Adding up
  dplyr::group_by(scenario, region, year, var) %>%
  dplyr::summarise(value = sum(value, na.rm = T)) %>%
  ungroup() ->  elec_gen_tech_clean

state_to_us(elec_gen_tech_clean) -> elec_gen_tech_clean_usa
#Add adjusted gas
elec_gen_tech_clean_usa%>%
  filter(!grepl(".*Gas.*", var))%>%
  bind_rows(gas_elec_gen) -> elec_gen_tech_clean_usa

#Error: "elec gen by gen tech" returned no results.
#Replacing it with "elec gen by gen tech and cooling tech (incl cogen)


bind_rows(elec_gen_tech_clean)%>%
  dplyr::filter(year %in% EMF_years)%>%
  #dplyr::mutate(region = gsub("Global", "World", region)) %>%
  dplyr::rename(c(Year = year, Region=region, Variable=var) ) %>%
  left_join(grid_mapping, by = join_by(Region == state)) %>%
  left_join(elec_own_use, by = join_by(grid_region, Year)) %>%
  mutate(value = value/coefficient) %>%
  select(-c(grid_region, coefficient))->
  gcam_elec_gen_raw 



write.csv(gcam_elec_gen_raw, file.path(data_dir, 'gcam_elec_gen_clean.csv'))

#Quick export
# write.csv(GCAM_DATA, paste0(out_dir, "/GCAM_DATA.csv"))

