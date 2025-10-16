# script for historical electricity demand in the US
## Stephanie Vo, June 2025

# HISTORICAL DATA --------------------------------------------------------------

# Data sources: SEDS https://catalog.data.gov/dataset/state-energy-data-system-seds
# SEDS documentation guide: https://www.eia.gov/state/seds/sep_use/notes/use_guide.pdf
# SEDS electricity documentation: https://www.eia.gov/state/seds/sep_use/notes/use_elec.pdf
## ESACP	Electricity consumed by (sales to ultimate customers in) the transportation sector
## ESCCP	Electricity consumed by (sales to ultimate customers in) the commercial sector
## ESICP	Electricity consumed by (sales to ultimate customers in) the industrial sector
## ESRCP	Electricity consumed by (sales to ultimate customers in) the residential sector
## ESTCP	Electricity total consumption (electricity sales to ultimate customers)
## ESTXP	Electricity total end-use consumption (electricity sales to ultimate customers)
## Units  Million kilowatthours

# Consumption of electricity by light duty vehicles
## PHVHP	Electricity consumed for plug-in hybrid electric vehicle (PHEV) use
## BTVHP	Electricity consumed for battery electric vehicle (BEV) use
## ESVHP	Electricity consumed for electric vehicle (EV) use

# IAMC definitions
## Final Energy|Transportation|Electricity	Final energy consumption by the transportation sector excluding international aviation and shipping (see 'Bunkers') of electricity
## Final Energy|Commercial|Electricity	    Final energy consumption by the commercial sector of electricity
## Final Energy|Industry|Electricity	      Final energy consumption by the industrial sector excluding non-energy use (e.g.feedstocks) of electricity
## Final Energy|Residential|Electricity	    Final energy consumption by the residential sector of electricity
## Final Energy|Electricity	                Final energy consumption of electricity (including on-site solar PV), excluding transmission/distribution losses

msn_target <- c("ESACP", "ESCCP", "ESICP", "ESRCP", "ESTCP", "ESTXP") # set codes of interest

startyr <- 1990 - 1 # set start year of interest

# SEDS data
seds <- read.csv("data/Complete_SEDS.csv") %>%
  filter(MSN %in% msn_target) %>% # filter codes of interest
  filter(Year > startyr) %>%
  mutate(MSN = case_when(
    MSN =="ESACP" ~ "Final Energy|Transportation|Electricity",
    MSN =="ESCCP" ~ "Final Energy|Commercial|Electricity",
    MSN =="ESICP" ~ "Final Energy|Industry|Electricity",
    MSN =="ESRCP" ~ "Final Energy|Residential|Electricity",
    MSN =="ESTCP" ~ "Final Energy|Electricity",
    MSN =="ESTXP" ~ "Final Energy|End Use|Electricity")) %>% # NOT ACTUAL IAMC FORMAT - just trying to differentiate total ??
  rename_at('StateCode', ~'region') %>%
  rename_at('Year', ~'year') %>%
  rename_at('Data', ~'value') %>%
  mutate(scenario = "historical") %>%
  filter(MSN != "Final Energy|Electricity") %>%
  filter(MSN != "Final Energy|End Use|Electricity") %>%
  mutate(MSN = case_when(
    MSN == "Final Energy|Transportation|Electricity" ~ "Transportation",
    MSN == "Final Energy|Commercial|Electricity" ~ "Buildings",
    MSN == "Final Energy|Industry|Electricity" ~ "Industry",
    MSN == "Final Energy|Residential|Electricity" ~ "Buildings")) %>%
  rename_at('MSN', ~'input') %>%
  group_by(scenario, region, input, year) %>%
  summarise(value = sum(value)) %>%
  ungroup() %>%
  mutate(value = value / 277000) %>% # change million kwh to ej
  filter(region != "US")

last_hist_year <- max(seds$year)



# ggplot(seds) +
#   geom_line(aes(x = year, y = value, color = MSN)) +
#   facet_wrap(~region, scales = "free_y")
#   # can use palette from settings, just change MSN name



# GCAM RESULTS -----------------------------------------------------------------

fin_en_gcam <- getQuery(prj, "elec consumption by demand sector") %>%
  filter(!(year %in% c(2065, 2080, 2095))) %>%
  mutate(input = case_when(
    input =="elect_td_bld" ~ "Buildings",
    input =="elect_td_ind" ~ "Industry",
    input =="elect_td_trn" ~ "Transportation")) %>%
  mutate(across(year, as.numeric)) %>%
  mutate(across(value, as.numeric)) %>%
  group_by(scenario, region, input, year) %>%
  summarise(value = sum(value)) %>%
  ungroup()

# ggplot(fin_en, aes(x = year, y = value, color = input, linetype = scenario)) +
#   geom_line(position = "stack") +
#   facet_wrap(~region, scales = "free_y") +
#   scale_color_manual(values = sector.color) +
#   theme_minimal() +
#   theme(axis.text.x = element_text(angle = 90))



# COMBINED RESULTS -------------------------------------------------------------

# combine seds (historical) & gcam current policies - graph trends
mod_years_state <- seq(2015, 2035)
mod_years_nat <- seq(2010, 2035)

# state-by-state elec consump
fin_en <- seds %>%
  bind_rows(fin_en_gcam) %>%
  rename_at('input', ~'sector') %>%
  filter(year %in% mod_years_state) %>%
  mutate(sector = factor(sector, levels = list.co2sector),
         scenario = fct_relevel(scenario, "historical"))

# discrepencies


ggplot(fin_en, aes(x = year, y = value)) +
  geom_line(aes(color = sector, linetype = scenario)) +
  facet_wrap(, scales = "free_y") +
  scale_color_manual(values = sector.color) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90),
        legend.position = 'bottom',
        strip.text.x = element_text(face = "bold")) +
  labs(x = "Year", y = "EJ", title = "Electricity consumption by demand sector") +
  geom_vline(xintercept = 2021, colour = 'red', linetype = 2)

ggsave(file.path(plot_path, "elec_consump_states.jpeg"), width = 10, height = 7.5)


# national elec consump by sector
fin_en %>%
  filter(year %in% mod_years_nat) %>%
  group_by(scenario, sector, year) %>%
  summarise(value = sum(value)) %>%
  ggplot(aes(x = year, y = value)) +
    geom_line(aes(color = sector, linetype = scenario), linewidth = 1) +
  facet_grid(rows = vars(sector), scales = "free_y") +
  ylim(0, NA) +
  scale_color_manual(values = sector.color) +
  theme(axis.text.x = element_text(angle = 90),
        legend.position = 'bottom',
        strip.text.x = element_text(face = "bold")) +
  labs(x = "Year", y = "EJ", title = "US electricity consumption by demand sector") +
  geom_vline(xintercept = 2021, colour = 'red', linetype = 2)

ggsave(file.path(plot_path, "elec_consump_us.jpeg"), width = 10, height = 7.5)


# national elec consump (total)
fin_en %>%
  filter(year %in% mod_years_nat) %>%
  group_by(scenario, year) %>%
  summarise(value = sum(value)) %>%
  ggplot(aes(x = year, y = value)) +
  geom_line(aes(linetype = scenario), linewidth = 1) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90),
        legend.position = 'bottom',
        strip.text.x = element_text(face = "bold")) +
  labs(x = "Year", y = "EJ", title = "US electricity consumption (all demand sectors)") +
  ylim(0, NA) +
  geom_vline(xintercept = 2021, colour = 'red', linetype = 2)


ggsave(file.path(plot_path, "elec_consump_us_total.jpeg"),
       width = 10, height = 7.5)


# compare 2023 levels

fin_en %>%
  filter((scenario == 'historical' & year == 2023) |
           (year == 2025)) %>%
  ggplot(aes(x = scenario, y = value, fill = sector)) +
  geom_col() +
  scale_fill_manual(values = sector.color) +
  theme_minimal() +
  theme(
    legend.position = 'bottom',
    axis.text.x = element_text(angle = 90),
    strip.text.x = element_text(face = "bold"),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 12, face = "bold"),
    plot.subtitle = element_text(size = 12),
    strip.text = element_text(size = 12)
  )+
  labs(x = '', y = "EJ",
     title = "USA 2023 Historical verses 2025 modeled Electricity Consumption by Sector")

ggsave(file.path(plot_path, "USA_historical_comparison_elec_demand_by_sector_2023.jpeg"),
       width = 7.5, height = 10)


fin_en %>%
  filter((scenario == 'historical' & year == 2023) |
           (year == 2025)) %>%
  ggplot(aes(x = scenario, y = value, fill = sector)) +
  geom_col() +
  scale_fill_manual(values = sector.color) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90),
        legend.position = 'bottom',
        strip.text.x = element_text(face = "bold")) +
  facet_wrap(vars(region_2021order), scale = 'free_y') +
  labs(x = '', y = "EJ",
       title = "2023 Historical verses 2025 modeled Electricity Consumption by Sector")

ggsave(file.path(plot_path, "historical_comparison_elec_demand_by_sector_2023.jpeg"),
       width = 20, height = 20)


fin_en %>%
  filter((scenario == 'historical' & year == 2021) |
           (year == 2021)) %>%
  ggplot(aes(x = scenario, y = value, fill = sector)) +
  geom_col() +
  scale_fill_manual(values = sector.color) +
  theme_minimal() +
  theme(
    legend.position = 'bottom',
    axis.text.x = element_text(angle = 90),
    strip.text.x = element_text(face = "bold"),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12, face = "bold"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 12),
    plot.title = element_text(size = 12, face = "bold"),
    plot.subtitle = element_text(size = 12),
    strip.text = element_text(size = 12)
  ) +
  labs(x = '', y = "EJ",
       title = "USA 2021 Historical verses 2021 modeled Electricity Consumption by Sector")


ggsave(file.path(plot_path, "USA_historical_comparison_elec_demand_by_sector_2021.jpeg"),
       width = 7.5, height = 10)


fin_en %>%
  filter((scenario == 'historical' & year == 2021) |
           (year == 2021)) %>%
  ggplot(aes(x = scenario, y = value, fill = sector)) +
  geom_col() +
  scale_fill_manual(values = sector.color) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90),
        legend.position = 'bottom',
        strip.text.x = element_text(face = "bold")) +
  facet_wrap(vars(region_2021order), scale = 'free_y') +
  labs(x = '', y = "EJ",
       title = "2021 Historical verses 2021 modeled Electricity Consumption by Sector")

ggsave(file.path(plot_path, "historical_comparison_elec_demand_by_sector_2021.jpeg"),
       width = 20, height = 20)

  #Compare Base Years

# walk(scenarios, function(scen) {
#   scenario_base_year_df %>%
#     filter(scenario == scen) %>%
#     pull(base_year) -> start_year
#
#   filtered_df <- fin_en %>%
#     filter(scenario %in% c("historical", scen)) %>%
#     mutate(Sector = factor(sector, levels = list.co2sector))
#
#   filtered_df_by <- fin_en %>%
#     filter(scenario %in% c("historical", scen), year == start_year) %>%
#     mutate(Sector = factor(sector, levels = list.co2sector))
#
#   p <- ggplot(filtered_df_by, aes(x = scenario, y = value, fill = sector)) +
#     geom_col() +
#     scale_fill_manual(values = sector.color) +
#     theme_minimal() +
#     theme(legend.position = 'bottom',
#           strip.text.x = element_text(face = "bold")) +
#     labs(x = "", y = "EJ",
#          title = "Electricity Consumption by Sector",
#          subtitle = paste(base_year, scen))
#
#   ggsave(file.path(plot_path,
#                    paste0(scen, base_year,
#                           "USA_historical_comparison_elec_demand_by_sector.jpeg")),
#          plot = p,
#          height = 12, width = 7.5)
#
#   p_faceted <- ggplot(filtered_df, aes(x = scenario, y = value, fill = sector)) +
#     geom_col() +
#     scale_fill_manual(values = sector.color) +
#     theme_minimal() +
#     theme(axis.text.x = element_text(angle = 90),
#           legend.position = 'bottom',
#           strip.text.x = element_text(face = "bold")) +
#     facet_wrap(vars(region_2021order), scale = 'free_y') +
#     labs(x = "", y = "EJ",
#          title = "Electricity Consumption by Sector",
#          subtitle = paste(base_year, scen))
#
#
#   ggsave(file.path(plot_path,
#                    paste0(scen, base_year,
#                           "_historical_comparison_elec_demand_by_sector.jpeg")),
#          plot = p_faceted,
#          height = 20, width = 20)
#
#   p_timeseries <-
#     ggplot() +
#     geom_area(data = fin_en %>% filter(scenario == "historical"),
#               aes(x = year, y = value, fill = sector)) +
#     geom_col(data = fin_en %>% filter(scenario == scen),
#              aes(x = year, y = value, fill = sector),
#              alpha = 0.6) +
#     scale_fill_manual(values = sector.color) +
#     facet_wrap(~region_2021order, scales = "free") +
#     geom_vline(xintercept = start_year, linetype = "dashed", color = "red") +
#     labs(title = "Electricity Demand by Economic Sector",
#          subtitle = scenario,
#          y = "Demand")
#
#   ggsave(file.path(plot_path,
#                    paste0(scen, base_year,
#                           "_historical_comparison_elec_demand_by_sector_timeseries.jpeg")),
#          plot = p_timeseries,
#          height = 20, width = 20)
#   })



# TRANSPORTATION SECTOR --------------------------------------------------------
## PHVHP	Electricity consumed for plug-in hybrid electric vehicle (PHEV) use
## BTVHP	Electricity consumed for battery electric vehicle (BEV) use
## ESVHP	Electricity consumed for electric vehicle (EV) use
## ESVHP = PHVHP + BTVHP

msn_target2 <- c("PHVHP","BTVHP", "ESVHP")

seds_ev <- read.csv("data/Complete_SEDS.csv") %>%
  filter(MSN %in% msn_target2) %>% # filter codes of interest
  filter(Year > startyr) %>%
  mutate(MSN = case_when(
    MSN =="PHVHP" ~ "PHEV",
    MSN =="BTVHP" ~ "BEV",
    MSN == "ESVHP" ~ "EV")) %>%
  rename_at('StateCode', ~'region') %>%
  rename_at('Year', ~'year') %>%
  rename_at('Data', ~'value') %>%
  mutate(scenario = "historical") %>%
  mutate(value = value / 277000) # change million kwh to ej

ggplot(seds_ev) +
  geom_line(aes(x = year, y = value, color = MSN)) +
  facet_wrap(~region, scales = "free_y")

trn_ld <- getQuery(prj,"elec consumption by demand sector") %>%
  filter(str_detect(sector, "LDV")) %>% # filter only for light duty in results to match seds data
  group_by(scenario,region,year) %>%
  summarise(value = sum(value))

trn_ld2 <- getQuery(prj,"transport final energy by mode and fuel") %>%
  filter(input == "elect_td_trn") %>%
  filter(str_detect(sector, "LDV")) %>%
  group_by(scenario,region,year) %>%
  summarise(value = sum(value))

seds_ev_state <- seds_ev %>%
  filter(MSN == "EV") %>%
  filter(region != "US") %>%
  select(-c(MSN, Data_Status)) %>%
  bind_rows(trn_ld)  %>%
  filter(year %in% mod_years_state)

ggplot(seds_ev_state, aes(x = year, y = value)) +
  geom_line(aes(color = scenario), linewidth = 1) +
  facet_wrap(~region, scales = "free_y") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90),
        legend.position = 'bottom',
        strip.text.x = element_text(face = "bold")) +
  labs(x = "Year", y = "EJ", title = "Light Duty EVs by State")

ggsave(file.path(plot_path, "light_duty_evs_by_state.jpeg"),
       width = 15, height = 15)


seds_ev_nat <- seds_ev_state %>%
  group_by(scenario, year) %>%
  summarise(value = sum(value))


ggplot(seds_ev_nat, aes(x = year, y = value)) +
  geom_line(aes(color = scenario), linewidth = 1) +
  theme_minimal() +
  labs(x = "Year", y = "EJ",
       title = "Electricity Consumption by Light-Duty EVs, National")

ggsave(file.path(plot_path, "light_duty_evs_usa.jpeg"),
       width = 15, height = 15)

