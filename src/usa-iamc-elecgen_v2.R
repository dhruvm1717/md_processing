elec_gen_processing_env <- new.env()
source(file.path(src_dir, 'elec-gen-processing.R'), local = elec_gen_processing_env)

rm(elec_gen_processing_env)

gcam_elec_gen_raw <-
  read.csv(file.path(data_dir, 'gcam_elec_gen_clean.csv')) %>%
  rename(var=Variable) %>%
  rename(year=Year) %>%
  rename(region=Region)

grid_mapping <- read.csv(file.path(map_dir, "states_grid_region.csv"), comment.char = "#")

# Start year for harmonized datasets
starty <- 1990 - 1 # can be adjusted for even shorter or longer historic time series in IAMC format


# energy: elec - EMBER --------------------------------------------------
# https://ember-climate.org/data-catalogue/monthly-electricity-data/
# - monthly_full_release_long_format-4.csv
# - yearly_full_release_long_format.csv

ember = read.csv(file.path(data_dir, "us_yearly_full_release_long_format_2024.csv"))
emberm = read.csv(file.path(data_dir, "us_monthly_full_release_long_format_2025.csv"))

#create output in convenient cap (capacity), geny and genm (generation) formats (to be used in VRE-Eff script)
egeny <- ember |>
  filter(State.type == "state",
         Category == "Electricity generation",
         Unit == "GWh",
         Subcategory == 'Fuel') |>
  select(State,State.code,Year,Category,Variable,Value,Unit) |>
  rename(region=State,iso=State.code,year=Year,variable =Category,
         fuel=Variable,value=Value,unit=Unit) %>%
  mutate(fuel=case_when(
    fuel=="Total Generation" ~ "Total",
    .default=fuel
  ))

egenm <- emberm |>
  filter(State.type == "state",
         Category == "Electricity generation",
         Subcategory == "Fuel",
         Unit == "GWh") |>
  select(State,State.code,Date,Category,Variable,Value,Unit) |>
  rename(region=State,iso=State.code,year=Date,variable =Category,
         fuel=Variable,value=Value,unit=Unit) |>
  mutate(year=as.double(gsub("-",".",substr(as.Date.character(year),1,7))))|>
  mutate(fuel=case_when(
    fuel=="Total Generation" ~ "Total",
    .default=fuel
  )) %>%
  separate(year, into = c("year", "month"), sep = "\\.", convert = TRUE)


synthetic_2025 <- egenm %>%
  filter(year == 2025 | (year == 2024 & month > 4)) %>%
  mutate(year = 2025) %>%
  group_by(region, iso, year, variable, fuel, unit) %>%
  summarise(value = sum(value))

egeny <- bind_rows(egeny, synthetic_2025)

###### EMBER ######

dat_egeny <- egeny |> filter(year >  starty)|> select (-variable,-region)|>
  mutate(fuel = case_when(
    fuel=="Other Fossil" ~ "Secondary Energy|Electricity|Other Fossil",
    fuel=="Other Renewables" ~ "Secondary Energy|Electricity|Geothermal",
    fuel=="Bioenergy" ~ "Secondary Energy|Electricity|Biomass",
    fuel=="Coal" ~ "Secondary Energy|Electricity|Coal",
    fuel=="Gas" ~ "Secondary Energy|Electricity|Gas",
    fuel=="Hydro" ~ "Secondary Energy|Electricity|Hydro",
    fuel=="Nuclear" ~ "Secondary Energy|Electricity|Nuclear",
    fuel=="Solar" ~ "Secondary Energy|Electricity|Solar",
    fuel=="Wind" ~ "Secondary Energy|Electricity|Wind",
    fuel=="Total" ~ "Secondary Energy|Electricity",
    .default="NA"
  ))|> filter(fuel!="NA")|>
  mutate(model="EMBER",scenario="historical",value=value/(ej2twh*1000))|>
  rename(variable=fuel)|>mutate(unit="EJ/yr")

total_per_state_year <- dat_egeny %>%
  group_by(iso, year) %>%
  summarise(total_value = sum(value, na.rm = TRUE))

# Calculate the share in Total for each fuel type and create a new dataframe
dat_egeny_shares <- dat_egeny %>%
  inner_join(total_per_state_year, by = c("iso", "year")) %>%
  mutate(value = (value / total_value) * 100,
         variable = paste(variable, "Share", sep = "|"),
         unit = "percentage",
         model = "EMBER",
         scenario = "historical") %>%
  select(iso, year, variable, value, unit,model,scenario)

#testing to make sure shares =100% for each state in each period
# test <- dat_egeny_shares %>%
#   group_by(iso,year) %>%
#   summarise(value=sum(value))

egeny_solar_wind <- dat_egeny_shares %>%
  filter(variable %in% c("Secondary Energy|Electricity|Wind|Share", "Secondary Energy|Electricity|Solar|Share")) %>%
  group_by(iso, year, unit, model, scenario) %>%
  summarise(value = sum(value)) %>%
  mutate(variable = "Secondary Energy|Electricity|Solar+Wind|Share") %>%
  ungroup()

dat_egeny_shares <-  rbind(dat_egeny_shares,egeny_solar_wind)

dat_egeny <- dat_egeny %>% filter(year > starty)

dat_egeny %>%
  filter(variable != 'Secondary Energy|Electricity') %>%
  filter(iso != 'PR') %>%
  group_by(iso,year,variable) %>%
  summarise(value=sum(value)) %>%
  mutate(variable = factor(variable,list.tech,levels=list.tech)) -> dat_egeny

dat_egeny%>%
  mutate(variable = case_when(
    variable=="Secondary Energy|Electricity|Biomass"~"Biomass",
    variable=="Secondary Energy|Electricity|Coal"~"Coal",
    variable=="Secondary Energy|Electricity|Gas"~"Gas",
    variable=="Secondary Energy|Electricity|Hydro"~"Hydro",
    variable=="Secondary Energy|Electricity|Nuclear"~"Nuclear",
    variable=="Secondary Energy|Electricity|Solar"~"Solar",
    variable=="Secondary Energy|Electricity|Wind"~"Wind",
    variable=="Secondary Energy|Electricity|Other Fossil"~"Oil",
    variable=="Secondary Energy|Electricity|Geothermal"~"Geothermal")) %>%
  rename(var = variable) %>%
  mutate(var = factor(var, levels = order_vars)) %>%
  group_by(year, var) %>% summarise(value = sum(value)) %>%
  ggplot(aes(x=year,y=value, fill=var, pattern_color = var, pattern = var)) +
  geom_col_pattern( position = "stack",
                    stat = "identity", size = 0.2,
                    pattern_angle = 30,
                    pattern_density = 0.025,
                    pattern_spacing = 0.03,
                    pattern_key_scale_factor = 0.6) +
  fillScaleTech +
  patternScaleTech +
  patternColorScaleTech +
  labs(title = "USA Electricity Generation Total", y = "Electricity Generation (EJ)") +
  theme(axis.text.x = element_text(angle = 90),
        strip.text.x = element_text(face = "bold"),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 12, "bold"),
        axis.title = element_text(size = 12, 'bold'),
        axis.text = element_text(size = 12),
        plot.title = element_text(size = 12, 'bold'),
        plot.subtitle = element_text(size = 12),
        strip.text = element_text(size = 12)) +
  theme_bw()



# GCAM data  -------------------------------------------------

gcam_elec_gen <- gcam_elec_gen_raw %>%
  filter(!var %in% c('Secondary Energy|Electricity'))

# gcam_elec_gen_ccs <- gcam_elec_gen %>%
#  filter(var %in% c('Secondary Energy|Electricity|Biomass','Secondary Energy|Electricity|Biomass|w/o CCS','Secondary Energy|Electricity|Coal',
#                     'Secondary Energy|Electricity|Coal|w/o CCS','Secondary Energy|Electricity|Oil',
#                    'Secondary Energy|Electricity|Oil|w/o CCS')) %>%
#   pivot_longer(cols= `1990`:`2035`,
#                values_to = "value") %>%
#   rename(year=name) %>%
#   pivot_wider(names_from = var, values_from = value) %>%
#   group_by(scenario, region,year) %>%
#   mutate(`Secondary Energy|Electricity|Biomass` = `Secondary Energy|Electricity|Biomass`+`Secondary Energy|Electricity|Biomass|w/o CCS`) %>%
#   mutate(`Secondary Energy|Electricity|Coal` = `Secondary Energy|Electricity|Coal`+`Secondary Energy|Electricity|Coal|w/o CCS`) %>%
#   mutate(`Secondary Energy|Electricity|Oil` = `Secondary Energy|Electricity|Oil`+`Secondary Energy|Electricity|Oil|w/o CCS`) %>%
#   select(`Secondary Energy|Electricity|Biomass`,`Secondary Energy|Electricity|Coal`,`Secondary Energy|Electricity|Oil`) %>%
#   pivot_longer(cols=`Secondary Energy|Electricity|Biomass`:`Secondary Energy|Electricity|Oil`,
#                values_to = "value") %>%
#   pivot_wider(names_from = year, values_from=value) %>%
#   rename(var=name)



gcam_elec_gen.a <- gcam_elec_gen %>%
  filter(var %in% c('Secondary Energy|Electricity|Biomass|w/o CCS',
                    'Secondary Energy|Electricity|Biomass|w/ CCS',
                    'Secondary Energy|Electricity|Coal|w CCS',
                    'Secondary Energy|Electricity|Coal|w/o CCS',
                    'Secondary Energy|Electricity|Gas|w CCS',
                    'Secondary Energy|Electricity|Gas|w/o CCS',
                    'Secondary Energy|Electricity|Geothermal',
                    'Secondary Energy|Electricity|Hydro',
                    'Secondary Energy|Electricity|Nuclear',
                    'Secondary Energy|Electricity|Oil|w/ CCS',
                    'Secondary Energy|Electricity|Oil|w/o CCS',
                    'Secondary Energy|Electricity|Solar',
                    'Secondary Energy|Electricity|Wind')) %>%
  mutate(var = case_when(
    var == 'Secondary Energy|Electricity|Biomass|w/o CCS' ~ "Biomass",
    var == 'Secondary Energy|Electricity|Biomass|w/ CCS' ~ "Biomass w/ CCS",
    var == 'Secondary Energy|Electricity|Coal|w CCS' ~ 'Coal w/ CCS',
    var == 'Secondary Energy|Electricity|Coal|w/o CCS' ~ "Coal",
    var == 'Secondary Energy|Electricity|Gas|w CCS' ~ "Gas w/ CCS",
    var == 'Secondary Energy|Electricity|Gas|w/o CCS'~"Gas",
    var == 'Secondary Energy|Electricity|Geothermal'~ "Geothermal",
    var == 'Secondary Energy|Electricity|Hydro'~"Hydro",
    var == 'Secondary Energy|Electricity|Nuclear'~"Nuclear",
    var == 'Secondary Energy|Electricity|Oil|w/ CCS'~"Oil w/ CCS",
    var == 'Secondary Energy|Electricity|Oil|w/o CCS'~"Oil",
    var == 'Secondary Energy|Electricity|Solar'~"Solar",
    var == 'Secondary Energy|Electricity|Wind'~"Wind"))

# pivot_longer(cols = `1990`:`2035`,
  #              values_to="value") %>%
  # rename(year=name)

gcam_elec_gen_final <- gcam_elec_gen.a %>%
  # change here to use the check discrepencies code below
  mutate(var = as.factor(var)) %>%
  mutate(region = as.factor(region)) %>%
  mutate(year = as.numeric(year))

gcam_elec_gen_final %>%
  mutate(var=factor(var,list_elecgen)) %>%
ggplot(aes(y=value,x=year,fill=var)) +
  geom_area() +
  facet_wrap(~region,scales="free")

dat_egeny_final <- dat_egeny %>%
  filter(!variable %in% c("Secondary Energy|Electricity")) %>%
    mutate(variable = case_when(
    variable=="Secondary Energy|Electricity|Biomass"~"Biomass",
    variable=="Secondary Energy|Electricity|Coal"~"Coal",
    variable=="Secondary Energy|Electricity|Gas"~"Gas",
    variable=="Secondary Energy|Electricity|Hydro"~"Hydro",
    variable=="Secondary Energy|Electricity|Nuclear"~"Nuclear",
    variable=="Secondary Energy|Electricity|Solar"~"Solar",
    variable=="Secondary Energy|Electricity|Wind"~"Wind",
    variable=="Secondary Energy|Electricity|Other Fossil"~"Oil",
    variable=="Secondary Energy|Electricity|Geothermal"~"Geothermal")) %>%
  rename(var = variable) %>%
  rename(region=iso) %>%
  mutate(scenario="historical") %>%
  select(scenario,region,var,year,value)

elec_gen <- bind_rows(gcam_elec_gen_final,dat_egeny_final) %>%
  mutate(var = factor(var,list_elecgen))


elec_gen_vert <- elec_gen %>%
  group_by(region) %>%
  summarise(year=2023)

all_vars <- elec_gen %>% distinct(var) %>% pull(var)

order_vars <- rev(c('Coal', 'Coal w/ CCS', 'Oil', 'Gas', 'Oil w/ CCS', 'Gas w/ CCS', 'Hydro',
                'Nuclear', 'Biomass', 'Biomass w/ CCS', 'Wind', 'Solar', 'Geothermal'))

elec_gen <- elec_gen %>%
  select(-X) %>%
  mutate(var = factor(var, levels = order_vars)) # all_vars = full tech list

elec_gen_by_gridregion <- elec_gen %>%
  left_join(grid_mapping, by = join_by(region == state)) %>%
  group_by(scenario, year, var, grid_region) %>%
  summarize(value = sum(value), .groups = "drop")

elec_gen_usa_tot <- elec_gen %>%
  group_by(scenario, year, var) %>%
  summarize(value = sum(value), .groups = "drop")

# check for discrepencies in 2020 have to change above from 2020 to 2015
# elecgen_gcam_discrep <- elec_gen%>%
#   filter(year==2020) %>%
#   mutate(scenario = as.factor(scenario)) %>%
#   filter(scenario %in% c('historical','AP_BAU_nocafe')) %>%
#   pivot_wider(names_from=scenario,values_from = value) %>%
#   replace(is.na(.), 0) %>%
#   group_by(region,var) %>%
#   select(-year) %>%
#   mutate(discrepency = historical-`AP_BAU_nocafe`) %>%
#   mutate(discrepency_perc = (historical-discrepency)/historical) %>%
#   arrange(region,var) %>%
#   replace(is.na(.), 0)
# write.csv(elecgen_gcam_discrep,'output/elecgen_discrepencies.csv')

# 2021 Differencing between historical and model values, ranking states by magnituded difference and assigning weighted average ranks

hist_elec_gen_2021 <- elec_gen %>%
  filter(scenario == "historical", year == 2021) %>%
  select(year, var, region, hist_value = value)

total_2021_usa <- hist_elec_gen_2021 %>%
  summarise(total = sum(hist_value)) %>%
  pull(total)

total_2021_by_var <- hist_elec_gen_2021 %>%
  group_by(var) %>%
  summarise(total = sum(hist_value)) %>%
  mutate(frac = total/total_2021_usa)

weights_2021 <- setNames(total_2021_by_var$frac, total_2021_by_var$var)

# large_states_2021 <- hist_elec_gen_2021 %>%
#   group_by(region) %>%
#   summarise(hist_value = sum(hist_value)) %>%
#   mutate(percent_of_total = hist_value/total_2021_usa) %>%
#   slice_max(order_by = percent_of_total, n = 20) %>%
#   mutate(is.large = T) %>%
#   select(region, is.large)

elec_gen_diff_2021 <- elec_gen %>%
  filter(year == 2021) %>%
  full_join(hist_elec_gen_2021, by = c('year', 'region', 'var')) %>%
  mutate(
    value = replace_na(value, 0),       # scenario value (if missing → 0)
    hist_value = replace_na(hist_value, 0),
    diff_from_hist = value - hist_value,
    percent_diff_from_hist = (diff_from_hist-hist_value)/hist_value
  )
  # left_join(large_states, by = join_by(region))

flagging_2021 <- elec_gen_diff_2021 %>%
  filter(scenario != "historical") %>%
  select(scenario, region, var, diff_from_hist) %>%
  pivot_wider(names_from = var, values_from = diff_from_hist) %>%
  group_by(scenario) %>%
  mutate(across(where(is.numeric), ~rank(abs(.x), na.last = "keep"))) %>%
  rowwise() %>%
  mutate(weighted_avg_rank = weighted.mean(
    c_across(all_of(names(weights_2021))),
    w = weights_2021,
    na.rm = TRUE
  )) %>%
  ungroup()

ranking_2021 <- flagging_2021 %>%
  group_by(region) %>%
  summarise(weighted_avg_rank = mean(weighted_avg_rank)) %>%
  arrange(weighted_avg_rank)

region_order_2021 <- rev(ranking_2021$region)


# 2025 Differencing between historical and model values, ranking states by magnituded difference and assigning weighted average ranks


hist_elec_gen_2025 <- elec_gen %>%
  filter(scenario == "historical", year == 2025) %>%
  select(year, var, region, hist_value = value)

total_2025_usa <- hist_elec_gen_2025 %>%
  summarise(total = sum(hist_value)) %>%
  pull(total)

total_2025_by_var <- hist_elec_gen_2025 %>%
  group_by(var) %>%
  summarise(total = sum(hist_value)) %>%
  mutate(frac = total/total_2025_usa)

weights_2025 <- setNames(total_2025_by_var$frac, total_2025_by_var$var)

# large_states_2025 <- hist_elec_gen_2025 %>%
#   group_by(region) %>%
#   summarise(hist_value = sum(hist_value)) %>%
#   mutate(percent_of_total = hist_value/total_2025_usa) %>%
#   slice_max(order_by = percent_of_total, n = 20) %>%
#   mutate(is.large = T) %>%
#   select(region, is.large)

elec_gen_diff_2025 <- elec_gen %>%
  filter(year == 2025) %>%
  full_join(hist_elec_gen_2025, by = c('year', 'region', 'var')) %>%
  mutate(
    value = replace_na(value, 0),       # scenario value (if missing → 0)
    hist_value = replace_na(hist_value, 0),
    diff_from_hist = value - hist_value,
    percent_diff_from_hist = (diff_from_hist-hist_value)/hist_value
  )
  # left_join(large_states, by = join_by(region))

flagging_2025 <- elec_gen_diff_2025 %>%
  filter(scenario != "historical") %>%
  select(scenario, region, var, diff_from_hist) %>%
  pivot_wider(names_from = var, values_from = diff_from_hist) %>%
  group_by(scenario) %>%
  mutate(across(where(is.numeric), ~rank(abs(.x), na.last = "keep"))) %>%
  rowwise() %>%
  mutate(weighted_avg_rank = weighted.mean(
    c_across(all_of(names(weights_2025))),
    w = weights_2025,
    na.rm = TRUE
  )) %>%
  ungroup()

ranking_2025 <- flagging_2025 %>%
  group_by(region) %>%
  summarise(weighted_avg_rank = mean(weighted_avg_rank)) %>%
  arrange(weighted_avg_rank)

region_order_2025 <- rev(ranking_2025$region)   # in the desired order


elec_gen <- elec_gen %>%
  mutate(
    region_2021order = factor(region, levels = region_order_2021),
    region_2025order = factor(region, levels = region_order_2025),
    scenario = fct_relevel(scenario, "historical")
  )

write.csv(flagging_2021, file.path(output_path, "flagging_regions_2021.csv"))
write.csv(flagging_2025, file.path(output_path, "flagging_regions_2025.csv"))


# Plotting elec gen for all regions --------------------------------------------

width_per_scen <- 4

#Plot by region, scenario
walk(unique(elec_gen$region), function(reg) {

  # Make a list of plots, one per scenario
  plot_list <- map(scenarios, function(scn) {

    # Find the earliest modeled year for this scenario in this region
    start_year <- scenario_base_year_df %>%
      filter(scenario == scn) %>%
      pull(base_year)

    # Historical data
    p <- ggplot() +
      geom_area_pattern(
        data = elec_gen %>%
          filter(region == reg,
                 scenario == "historical"),
        aes(x = year, y = value, fill = var,
            pattern_color = var, pattern = var),
        position = "stack",
        alpha = 1,
        stat = "identity", size = 0.2,
        pattern_angle = 30,
        pattern_density = 0.025,
        pattern_spacing = 0.03,
        pattern_key_scale_factor = 0.6) +
      # Scenario data
      geom_col_pattern(
        data = elec_gen %>%
          filter(region == reg,
                 scenario == scn,
                 year >= start_year,
                 year <= 2035),
        aes(x = year+1, y = value, fill = var,
            pattern_color = var, pattern = var),
        position = "stack",
        alpha = 0.75,
        stat = "identity", size = 0.2,
        pattern_angle = 30,
        pattern_density = 0.025,
        pattern_spacing = 0.03,
        pattern_key_scale_factor = 0.6,
        width = 2, colour = 'white', linewidth = 0.5) +
      fillScaleTech +
      patternScaleTech +
      patternColorScaleTech +
      labs(title = scn, y = "Electricity Generation (EJ)") +
      geom_vline(xintercept = start_year, linetype = 2, colour = 'red') +
      theme(axis.text.x = element_text(angle = 90),
            strip.text.x = element_text(face = "bold"),
            legend.text = element_text(size = 12),
            legend.title = element_text(size = 12, "bold"),
            axis.title = element_text(size = 12, 'bold'),
            axis.text = element_text(size = 12),
            plot.title = element_text(size = 12, 'bold'),
            plot.subtitle = element_text(size = 12),
            strip.text = element_text(size = 12))

    p

  })

  # Combine plots for this region
  p_all <- wrap_plots(plotlist = plot_list, guides = "collect") +
    plot_annotation(
      title = "Electricity Generation by Technology",
      subtitle = reg
    )

  # Save

  temp_dir <- file.path(plot_path, 'by_state')
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)

  ggsave(
    file.path(temp_dir, paste0(reg,"_elecgen_by_tech.jpeg")),
    p_all, width = (2+width_per_scen*nscenarios), height = 6
  )

})

#Plot by grid region, scenario
walk(unique(elec_gen_by_gridregion$grid_region), function(reg) {

  # Make a list of plots, one per scenario
  plot_list <- map(scenarios, function(scn) {

    # Find the earliest modeled year for this scenario in this region
    start_year <- scenario_base_year_df %>%
      filter(scenario == scn) %>%
      pull(base_year)

    # Historical data
    p <- ggplot() +
      geom_area_pattern(
        data = elec_gen_by_gridregion %>%
          filter(grid_region == reg,
                 scenario == "historical"),
        aes(x = year, y = value, fill = var,
            pattern_color = var, pattern = var),
        position = "stack",
        alpha = 1,
        stat = "identity", size = 0.2,
        pattern_angle = 30,
        pattern_density = 0.025,
        pattern_spacing = 0.03,
        pattern_key_scale_factor = 0.6
      ) +
      # Scenario data
      geom_col_pattern(
        data = elec_gen_by_gridregion %>%
          filter(grid_region == reg,
                 scenario == scn,
                 year >= start_year,
                 year <= 2035),
        aes(x = year, y = value, fill = var,
            pattern_color = var, pattern = var),
        position = "stack",
        alpha = 0.5,
        stat = "identity", size = 0.2,
        pattern_angle = 30,
        pattern_density = 0.025,
        pattern_spacing = 0.03,
        pattern_key_scale_factor = 0.6,
        colour = 'white', linewidth = 0.5
      ) +
      fillScaleTech +
      patternScaleTech +
      patternColorScaleTech +
      labs(title = "Electricity Generation",
           subtitle = scn,
           y = "Electricity Generation (EJ)") +
      geom_vline(xintercept = start_year, linetype = 2, colour = 'red') +
      theme(axis.text.x = element_text(angle = 90),
            strip.text.x = element_text(face = "bold"),
            legend.text = element_text(size = 12),
            legend.title = element_text(size = 12, "bold"),
            axis.title = element_text(size = 12, 'bold'),
            axis.text = element_text(size = 12),
            plot.title = element_text(size = 12, 'bold'),
            plot.subtitle = element_text(size = 12),
            strip.text = element_text(size = 12))

    p

  })

  # Combine plots for this region
  p_all <- wrap_plots(plotlist = plot_list, guides = "collect") +
    plot_annotation(
      title = "Electricity Generation by Technology",
      subtitle = reg
    )

  # Save

  temp_dir <- file.path(plot_path, 'by_gridregion')
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)

  ggsave(
    file.path(temp_dir, paste0(reg,"_elecgen_by_tech.jpeg")),
    p_all, width = (2+width_per_scen*nscenarios), height = 6
  )

})

#Plot by scenario, faceted by grid-region and region
walk(scenarios, function(scn){

  start_year <- scenario_base_year_df %>%
    filter(scenario == scn) %>%
    pull(base_year)


  elec_gen_plot <- elec_gen %>%
    filter(
      (scenario == "historical") |
        (scenario == scn & year >= start_year & year <= 2035)
    ) %>%
    mutate(alpha_val = if_else(scenario == "historical", 1, 0.5))

  elec_gen_by_gridregion_plot <- elec_gen_by_gridregion %>%
    filter(
      (scenario == "historical") |
        (scenario == scn & year >= start_year & year <= 2035)
    ) %>%
    mutate(alpha_val = if_else(scenario == "historical", 1, 0.5))

  p2 <- ggplot() +
    geom_area_pattern(
      data = elec_gen_usa_tot %>%
        filter(scenario == "historical"),
      aes(x = year, y = value, fill = var,
          pattern_color = var, pattern = var),
      position = "stack",
      alpha = 1,
      stat = "identity", size = 0.2,
      pattern_angle = 30,
      pattern_density = 0.025,
      pattern_spacing = 0.03,
      pattern_key_scale_factor = 0.6
    ) +
    # Scenario data
    geom_col_pattern(
      data = elec_gen_usa_tot %>%
        filter(scenario == scn,
               year >= start_year,
               year <= 2035),
      aes(x = year, y = value, fill = var,
          pattern_color = var, pattern = var),
      position = "stack",
      alpha = 0.5,
      stat = "identity", size = 0.2,
      pattern_angle = 30,
      pattern_density = 0.025,
      pattern_spacing = 0.03,
      pattern_key_scale_factor = 0.6,
      colour = 'white', linewidth = 0.5
    ) +
    fillScaleTech +
    patternScaleTech +
    patternColorScaleTech +
    labs(title = scn, y = "Electricity Generation (EJ)") +
    geom_vline(xintercept = start_year, linetype = 2, colour = 'red') +
    theme(axis.text.x = element_text(angle = 90),
          strip.text.x = element_text(face = "bold"),
          legend.text = element_text(size = 12),
          legend.title = element_text(size = 12, "bold"),
          axis.title = element_text(size = 12, 'bold'),
          axis.text = element_text(size = 12),
          plot.title = element_text(size = 12, 'bold'),
          plot.subtitle = element_text(size = 12),
          strip.text = element_text(size = 12))

  ggsave(file.path(plot_path, paste0("usa_tot_elec_gen",scn,".jpeg")),
         p2, width = 10, height = 10)

  # p2 <- ggplot() +
  #   geom_area_pattern(
  #     data = elec_gen_by_gridregion %>%
  #       filter(scenario == "historical"),
  #     aes(x = year, y = value, fill = var,
  #         pattern_color = var, pattern = var),
  #     position = "stack",
  #     alpha = 1,
  #     stat = "identity", size = 0.2,
  #     pattern_angle = 30,
  #     pattern_density = 0.025,
  #     pattern_spacing = 0.03,
  #     pattern_key_scale_factor = 0.6
  #   ) +
  #   # Scenario data
  #   geom_col_pattern(
  #     data = elec_gen_by_gridregion %>%
  #       filter(scenario == scn,
  #              year >= start_year,
  #              year <= 2035),
  #     aes(x = year, y = value, fill = var,
  #         pattern_color = var, pattern = var),
  #     position = "stack",
  #     alpha = 0.5,
  #     stat = "identity", size = 0.2,
  #     pattern_angle = 30,
  #     pattern_density = 0.025,
  #     pattern_spacing = 0.03,
  #     pattern_key_scale_factor = 0.6,
  #     colour = 'white', linewidth = 0.5
  #   ) +
  #   fillScaleTech +
  #   patternScaleTech +
  #   patternColorScaleTech +
  #   labs(title = "Electricity Generation by Technology",
  #        subtitle = scn, y = "Electricity Generation (EJ)") +
  #   geom_vline(xintercept = start_year, linetype = 2, colour = 'red') +
  #   facet_wrap(vars(grid_region), scales = 'free') +
  #   theme(
  #     legend.text = element_text(size = 20),
  #     legend.title = element_text(size = 20, face = 'bold'),
  #     axis.title = element_text(size = 20),
  #     plot.title = element_text(size = 25, face = 'bold'),
  #     plot.subtitle = element_text(size = 20),
  #     strip.text = element_text(size = 20, face = 'bold')
  #   )
  #
  #
  #
  # ggsave(file.path(plot_path, paste0("all_gridregion_elec_gen",scn,".jpeg")),
  #        p2, width = 20, height = 20)


  p2 <- ggplot() +
    geom_area_pattern(
      data = elec_gen %>%
        filter(scenario == "historical", region == 'MD'),
      aes(x = year, y = value, fill = var,
          pattern_color = var, pattern = var),
      position = "stack",
      alpha = 1,
      stat = "identity", size = 0.2,
      pattern_angle = 30,
      pattern_density = 0.025,
      pattern_spacing = 0.03,
      pattern_key_scale_factor = 0.6
    ) +
    # Scenario data
    geom_col_pattern(
      data = elec_gen %>%
        filter(scenario == scn,
               region == 'MD',
               year >= start_year,
               year <= 2035),
      aes(x = year, y = value, fill = var,
          pattern_color = var, pattern = var),
      position = "stack",
      alpha = 0.5,
      stat = "identity", size = 0.2,
      pattern_angle = 30,
      pattern_density = 0.025,
      pattern_spacing = 0.03,
      pattern_key_scale_factor = 0.6,
      colour = 'white', linewidth = 0.5
    ) +
    fillScaleTech +
    patternScaleTech +
    patternColorScaleTech +
    labs(title = "Electricity Generation by Technology",
         subtitle = scn, y = "Electricity Generation (EJ)") +
    geom_vline(xintercept = start_year, linetype = 2, colour = 'red') +
    theme(
      legend.text = element_text(size = 20),
      legend.title = element_text(size = 20, face = 'bold'),
      axis.title = element_text(size = 20),
      plot.title = element_text(size = 25, face = 'bold'),
      plot.subtitle = element_text(size = 20),
      strip.text = element_text(size = 20, face = 'bold')
    )


  ggsave(file.path(plot_path, paste0("MD_elec_gen",scn,".jpeg")),
         p2, width = 10, height = 10)

})


p <- elec_gen %>%
  filter(year == 2021, region != 'DC') %>%
  mutate(var = factor(var, levels = order_vars)) %>%
  ggplot(aes(x = scenario, y = value, fill = var,
             pattern = var, pattern_color = var)) +
  geom_col_pattern(
    position = position_stack(reverse = FALSE),
    alpha = 1,
    stat = "identity",
    size = 0.2,
    pattern_angle = 30,
    pattern_density = 0.025,
    pattern_spacing = 0.03,
    pattern_key_scale_factor = 0.6
  ) +
  fillScaleTech +
  patternScaleTech +
  patternColorScaleTech +
  labs(title = "Historical vs Model Elec Gen Projections for 2021",
       y = "Electricity Generation (EJ)") +
  facet_wrap(vars(region_2021order), scales = 'free_y') +
  theme(axis.text.x = element_text(angle = 90),
        legend.text = element_text(size = 20),
        legend.title = element_text(size = 20, face = 'bold'),
        axis.title = element_text(size = 20, face = 'bold'),
        axis.text = element_text(size = 20),
        plot.title = element_text(size = 25, face = 'bold'),
        plot.subtitle = element_text(size = 20),
        strip.text = element_text(size = 20, face = 'bold')
  )


ggsave(file.path(plot_path, paste0("2021_historical_vs_model_elec_gen.jpeg")),
       p, width = 20, height = 20)

p <- elec_gen %>%
  filter(year == 2021) %>%
  group_by(scenario, year, var) %>%
  summarise(value = sum(value)) %>%
  ggplot() +
  geom_col_pattern(
    aes(x = scenario, y = value, fill = var,
        pattern_color = var, pattern = var),
    position = "stack",
    alpha = 1,
    stat = "identity", size = 0.2,
    pattern_angle = 30,
    pattern_density = 0.025,
    pattern_spacing = 0.03,
    pattern_key_scale_factor = 0.6
  ) +
  fillScaleTech +
  patternScaleTech +
  patternColorScaleTech +
  labs(title = "Historical verses Model Elec Gen Projections for 2021",
       y = "Electricity Generation (EJ)") +
  theme(axis.text.x = element_text(angle = 90),
        strip.text.x = element_text(face = "bold"),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 12, "bold"),
        axis.title = element_text(size = 12, 'bold'),
        axis.text = element_text(size = 12),
        plot.title = element_text(size = 12, 'bold'),
        plot.subtitle = element_text(size = 12),
        strip.text = element_text(size = 12))

ggsave(file.path(plot_path, paste0("2021_historical_vs_model_elec_gen_USA.jpeg")),
       p, width = 5, height = 10)


p <- elec_gen %>%
  filter(year == 2025) %>%
  mutate(var = factor(var, levels = order_vars)) %>%
  ggplot(aes(x = scenario, y = value, fill = var,
             pattern = var, pattern_color = var)) +
  geom_col_pattern(
    position = position_stack(reverse = FALSE),
    alpha = 1,
    stat = "identity",
    size = 0.2,
    pattern_angle = 30,
    pattern_density = 0.025,
    pattern_spacing = 0.03,
    pattern_key_scale_factor = 0.6
  ) +
  fillScaleTech +
  patternScaleTech +
  patternColorScaleTech +
  labs(title = "Historical vs Model Elec Gen Projections for 2025",
       y = "Electricity Generation (EJ)") +
  facet_wrap(vars(region_2025order), scales = 'free_y') +
  theme(axis.text.x = element_text(angle = 90),
        legend.text = element_text(size = 20),
        legend.title = element_text(size = 20, face = 'bold'),
        axis.title = element_text(size = 20, face = 'bold'),
        axis.text = element_text(size = 20),
        plot.title = element_text(size = 25, face = 'bold'),
        plot.subtitle = element_text(size = 20),
        strip.text = element_text(size = 20, face = 'bold')
        )

ggsave(file.path(plot_path, paste0("2025_historical_vs_model_elec_gen.jpeg")),
       p, width = 20, height = 20)



p <- elec_gen %>%
  filter(year == 2025) %>%
  group_by(scenario, year, var) %>%
  summarise(value = sum(value)) %>%
  ggplot() +
  geom_col_pattern(
    aes(x = scenario, y = value, fill = var,
        pattern_color = var, pattern = var),
    position = "stack",
    alpha = 1,
    stat = "identity", size = 0.2,
    pattern_angle = 30,
    pattern_density = 0.025,
    pattern_spacing = 0.03,
    pattern_key_scale_factor = 0.6
  ) +
  fillScaleTech +
  patternScaleTech +
  patternColorScaleTech +
  labs(title = "Historical verses Model Elec Gen Projections for 2025",
       y = "Electricity Generation (EJ)") +
  theme(axis.text.x = element_text(angle = 90),
        strip.text.x = element_text(face = "bold"),
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 12, "bold"),
        axis.title = element_text(size = 12, 'bold'),
        axis.text = element_text(size = 12),
        plot.title = element_text(size = 12, 'bold'),
        plot.subtitle = element_text(size = 12),
        strip.text = element_text(size = 12))

ggsave(file.path(plot_path, paste0("2025_historical_vs_model_elec_gen_USA.jpeg")),
       p, width = 5, height = 10)


# After this todo: Adriana

# # units are in EJ
# elec_gen %>%
#   filter(year<2040) %>%
#   filter(region != 'PR') %>%
#   filter(scenario %in% c('Version6','historical')) %>%
#   mutate(var = factor(var,list_elecgen)) %>%
#   ggplot(aes(x = year, y = value, fill = var)) +
#   geom_area(position = "stack", stat="identity") +
#   geom_area_pattern(aes(x=year, y = value, fill = var,
#                        pattern_color = var, pattern = var),
#                        position = "stack",
#                    alpha = .9,
#                    stat = "identity", size = 0.2,
#                    pattern_angle = 30,
#                    pattern_density = 0.025,
#                    pattern_spacing = 0.03,
#                    pattern_key_scale_factor = 0.6) +
#   fillScaleTech +
#   patternScaleTech +
#   patternColorScaleTech +
#   facet_wrap(~region,scales="free") +
#   geom_vline(data=elec_gen_vert,aes(xintercept=year),linetype="dashed",color="red") +
#   labs(title = "Electricity Generation for all regions")
#
# ggsave(file.path(fig_dir, "elecgenfigure1.png"), height=15,width=20)
#
# write.csv(elec_gen, file.path(out_dir, 'elecgen_clean.csv'))
#
# # geom_pattern resources https://coolbutuseless.github.io/package/ggpattern/articles/geom-gallery-array.html#geom_density_pattern
#
#
#
# # plotting select regions with discrepencies ------------------------------
#
# # units are in EJ
#
# elec_gen_vert <- elec_gen %>%
#   group_by(region) %>%
#   summarise(year=2023)  %>%
#   filter(region %in% c('CA','FL','IN','NY','OK','PA','TX','UT','WV','WY'))
#
# elec_gen %>%
#   filter(year<2040) %>%
#   filter(scenario %in% c('Cpol','historical')) %>%
#   filter(region %in% c('CA','FL','IN','NY','OK','PA','TX','UT','WV','WY')) %>%
#   mutate(var = factor(var,list_elecgen)) %>%
#   ggplot(aes(x = year, y = value, fill = var)) +
#   #geom_area(position = "stack", stat="identity") +
#   geom_area_pattern(aes(x=year, y = value, fill = var,
#                         pattern_color = var, pattern = var),
#                     position = "stack",
#                     alpha = .9,
#                     stat = "identity", size = 0.2,
#                     pattern_angle = 30,
#                     pattern_density = 0.025,
#                     pattern_spacing = 0.03,
#                     pattern_key_scale_factor = 0.6) +
#   fillScaleTech +
#   patternScaleTech +
#   patternColorScaleTech +
#   facet_wrap(~region) +
#   geom_vline(data=elec_gen_vert,aes(xintercept=year),linetype="dashed",color="red")
#
#
#
# # bar plot comparing historical 2020 vs gcam 2020 -------------------------
# gcam_elec_gen_historical <- gcam_elec_gen.a %>%
#   filter(year == 2020 & scenario != 'historical') %>%
#   mutate(year=as.numeric(year))
#
# elec_gen %>%
#   bind_rows(gcam_elec_gen_historical) %>%
#   filter(year==2020) %>%
#   filter(scenario %in% c('Cpol','historical')) %>%
#   #filter(region %in% c('CA','FL','IN','NY','OK','PA','TX','UT','WV','WY')) %>%
#   mutate(scenario = factor(scenario,levels=c('historical','Cpol_elecpriceadj')))  %>%
#   mutate(var = factor(var,list_elecgen)) %>%
#   ggplot(aes(x = scenario, y = value, fill = var)) +
#   #geom_area(position = "stack", stat="identity") +
#   geom_bar_pattern(aes(x=scenario, y = value, fill = var,
#                         pattern_color = var, pattern = var),
#                     position = "stack",
#                     alpha = .9,
#                     stat = "identity", size = 0.2,
#                     pattern_angle = 30,
#                     pattern_density = 0.025,
#                     pattern_spacing = 0.03,
#                     pattern_key_scale_factor = 0.6) +
#   fillScaleTech +
#   patternScaleTech +
#   patternColorScaleTech +
#   facet_wrap(~region,scales="free_y") +
#  # scale_alpha_manual(values = c("historical" = 0.4, "BAU" = 1, "CPol_Run188" = 1, "Run192" = 1)) +
#   theme(axis.text.x = element_text(angle = 90))
#
#
# # comparison of 2015 calibrated year to historical seds  ------------------------------------------------------
#
# gcam_elec_gen_historical <- gcam_elec_gen.a %>%
#   filter(year == 2015 & scenario != 'historical') %>%
#   mutate(year=as.numeric(year))
#
# elec_gen %>%
#   bind_rows(gcam_elec_gen_historical) %>%
#   filter(year==2015) %>%
#   filter(scenario %in% c('historical','Cpol')) %>%
#   #filter(region %in% c('CA','FL','IN','NY','OK','PA','TX','UT','WV','WY')) %>%
#   mutate(scenario = factor(scenario,levels=c('historical','Cpol_elecpriceadj'))) %>%
#   mutate(var = factor(var,list_elecgen)) %>%
#   ggplot(aes(x = scenario, y = value, fill = var)) +
#   #geom_area(position = "stack", stat="identity") +
#   geom_bar_pattern(aes(x=scenario, y = value, fill = var,
#                        pattern_color = var, pattern = var),
#                    position = "stack",
#                    alpha = .9,
#                    stat = "identity", size = 0.2,
#                    pattern_angle = 30,
#                    pattern_density = 0.025,
#                    pattern_spacing = 0.03,
#                    pattern_key_scale_factor = 0.6) +
#   fillScaleTech +
#   patternScaleTech +
#   patternColorScaleTech +
#   facet_wrap(~region) +
#   # scale_alpha_manual(values = c("historical" = 0.4, "BAU" = 1, "CPol_Run188" = 1, "Run192" = 1)) +
#   theme(axis.text.x = element_text(angle = 90))
#
# # comparison by grid region  ------------------------------------------------------
# region_mapping <- read.csv('src/states_grid_region.csv') %>%
#   rename(region=state)
#
#
# elec_gen_region <- merge(elec_gen,region_mapping,by="region",all.x=TRUE) %>%
#   filter(region != 'PR') %>%
#   select(region,scenario,var,year,value,grid_region) %>%
#   group_by(var,year,scenario,grid_region) %>%
#   summarise(value=sum(value))
#
# elec_gen_region_vert <- elec_gen_region %>%
#   group_by(grid_region) %>%
#   summarise(year=2023)
#
#
# elec_gen_region %>%
#   filter(scenario %in% c('historical','Cpol')) %>%
#   mutate(var = factor(var,list_elecgen)) %>%
#   ggplot(aes(x = year, y = value, fill = var)) +
#   #geom_area(position = "stack", stat="identity") +
#   geom_area_pattern(aes(x=year, y = value, fill = var,
#                         pattern_color = var, pattern = var),
#                     position = "stack",
#                     alpha = .9,
#                     stat = "identity", size = 0.2,
#                     pattern_angle = 30,
#                     pattern_density = 0.025,
#                     pattern_spacing = 0.03,
#                     pattern_key_scale_factor = 0.6) +
#   fillScaleTech +
#   patternScaleTech +
#   patternColorScaleTech +
#   facet_wrap(~grid_region) +
#   geom_vline(data=elec_gen_region_vert,aes(xintercept=year),linetype="dashed",color="red")
# ggsave("figures/elecgenfigure_gridregion.png",height=30,width=40)
#
#
#
# # 2023 historical vs 2025 projected ---------------------------------------
#
# elec_gen %>%
#   filter(year %in% c(2023,2025)) %>%
#   filter(scenario %in% c('historical','Cpol')) %>%
#   #filter(region %in% c('CA','FL','IN','NY','OK','PA','TX','UT','WV','WY')) %>%
#   mutate(scenario = factor(scenario,levels=c('historical','Cpol_elecpriceadj'))) %>%
#   mutate(var = factor(var,list_elecgen)) %>%
#   ggplot(aes(x = scenario, y = value, fill = var)) +
#   #geom_area(position = "stack", stat="identity") +
#   geom_bar_pattern(aes(x=scenario, y = value, fill = var,
#                        pattern_color = var, pattern = var),
#                    position = "stack",
#                    alpha = .9,
#                    stat = "identity", size = 0.2,
#                    pattern_angle = 30,
#                    pattern_density = 0.025,
#                    pattern_spacing = 0.03,
#                    pattern_key_scale_factor = 0.6) +
#   fillScaleTech +
#   patternScaleTech +
#   patternColorScaleTech +
#   facet_wrap(~region,scales="free_y") +
#   # scale_alpha_manual(values = c("historical" = 0.4, "BAU" = 1, "CPol_Run188" = 1, "Run192" = 1)) +
#   theme(axis.text.x = element_text(angle = 90))
#


#### Comparing ELectricity Generation Predictions ####################

elec_projections <- read.csv(file.path(data_dir, "national_elec_demand_projections.csv"))

elec_projections <- elec_projections %>%
  pivot_longer(cols = starts_with("X"),
               names_to = "year",
               names_prefix = "X",
               values_to = "value",
               values_drop_na = T) %>%
  filter(!is.na(value), value != "") %>%
  mutate(value = as.numeric(sub(",", "", value, fixed = TRUE)),
         value = value/ej2twh,
         year = as.integer(year))

tot_elec_gen <- elec_gen %>%
  mutate(year = as.integer(year)) %>%
  group_by(scenario, year) %>%
  summarise(value = sum(value))

ggplot() +
  geom_line(data = elec_projections %>% filter(year <= 2035),
            aes(x = year, y = value, group = Source),
            colour = "black", linetype = 2, size = 0.6, alpha = 0.6) +
  geom_line(data = tot_elec_gen %>% filter(year >= 2025, scenario != 'historical'),
            aes(x = year, y = value, colour = scenario),
            size = 1.5) +
  ylim(10, NA) +
  scale_x_continuous(breaks = seq(2025, 2035, 5)) +
  theme_bw() +
  labs(title = 'All-In Scenario Electricity Generation Projections Compared to Projections From Other Sources',
       x = 'Year',
       y = 'Electricity Generation (EJ)')

ggsave(file.path(plot_path, 'projection_comparison.jpeg'), width = 10, height = 10)

