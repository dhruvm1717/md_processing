bld_service_output <- getQuery(prj, 'building service output by tech')

outputs_by_tech <- getQuery(prj, 'outputs by tech') %>% 
  filter(region == 'MD')

outputs_by_tech_matrix <- outputs_by_tech %>% 
  select(sector, subsector, technology) %>% 
  dplyr::distinct()


cement_output <- outputs_by_tech %>% 
  filter(sector == 'cement', year >= 2000)

ggplot(cement_output, aes(x = year, y = value, fill = technology)) + 
  geom_col() + geom_vline(xintercept = 2021, linetype = 2) + 
  theme_bw() + 
  labs(title = 'MD Cement Output', 
       subtitle = scenarios, 
       y = "Output (Mt)")
  
bld_floorspace <- getQuery(prj,  "building floorspace") %>% 
  filter(region == 'MD', year >= 2000, year <= 2050) %>% 
  rename(sector = building) %>%
  select(Units, scenario,sector, year, value)

ggplot(bld_floorspace, aes(x = year, y = value, fill = building)) + 
  geom_col() + geom_vline(xintercept = 2021, linetype = 2) + 
  theme_bw() + 
  labs(title = 'MD Building Floorspace', 
       subtitle = scenarios, 
       y = "Floorspace (billion m^2)")



sqrft2squrm = 0.092903
  

hist_floorspace <- read.csv(file.path(data_dir, "md_floorspace_hist.csv")) %>%
  pivot_longer(
    cols = starts_with("X"),
    names_to = "year",
    names_prefix = "X",
    values_to = "value"
  ) %>%
  mutate(
    scenario = "historic",
    value = gsub(",", "", value),  
    value = as.numeric(value),         
    value = (value*sqrft2squrm) / 1e9, 
    Units = 'billion m^2'
  )




bld_floorspace %>% 
  bind_rows(hist_floorspace) %>% 
  filter(sector %in% c('resid', '') )

industry_output <- getQuery(prj, 'industry primary output by tech and vintage') %>% 
  filter(region == 'MD', year >= 2000, year <= 2050) 
