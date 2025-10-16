# Author: Adriana Bryant
# Date: March 2025
#
#
#install.packages('readxl') this package allows you to import a given sheet in an excel workbook, imports as data.frame 
library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)
library(kableExtra)
library(ggpattern)
library(tidyverse)
library(readxl)
library(readxl)
library(countrycode)
library(rgcam)
library(patchwork)
#library(quitte) # Download from https://pik-piam.r-universe.dev/quitte#
library(plotly)
library(htmlwidgets)


# purpose of this script is to load in all reporting template information and set up directory 
#=================================================
#functions
FuncRow <- function(x) gsub("X","",x)
FuncRowY <- function(x) gsub("Y","",x)
#
#=================================================
home_dir <- getwd()
map_dir <- paste0(home_dir, "/mappings")
src_dir <- paste0(home_dir, "/src")
out_dir <- paste0(home_dir, "/output")
data_dir <- paste0(home_dir, "/data")
fig_dir <- paste0(home_dir, "/figures")
date <- Sys.Date()
#=================================================

source('src/functions.R')
mod_years <- seq(2005,2050,5) #set years of interest
mod_yrs_gcam <- seq(2020,2035)


#change hydrogen blue, nuclear existing, 
tech.color <- c(
                  "Secondary Energy|Electricity" = "cyan",
                  "Secondary Energy|Electricity|Geothermal" = "plum4",
                  "Secondary Energy|Electricity|Wind" = "#6BCAF1",
                  "Secondary Energy|Electricity|Solar"="#FEE13B",
                  "Secondary Energy|Electricity|Hydro" = "#0288A7",
                  "Secondary Energy|Electricity|Biomass" = "#88CEB9",
                  "Secondary Energy|Electricity|Nuclear" = "#F8991F",
                  "Secondary Energy|Electricity|Gas" = "#787878",
                  "Secondary Energy|Electricity|Other Fossil" = "#787878",
                  "Secondary Energy|Electricity|Coal" = "#4A4A4A")

#=================================================


list.tech <- c('Secondary Energy|Electricity|Biomass','Secondary Energy|Electricity|Biomass','Secondary Energy|Electricity|Geothermal',
               'Secondary Energy|Electricity|Hydro','Secondary Energy|Electricity|Solar','Secondary Energy|Electricity|Wind','Secondary Energy|Electricity|Nuclear',
               'Secondary Energy|Electricity|Other Fossil','Secondary Energy|Electricity|Gas','Secondary Energy|Electricity|Coal')

list_elecgen <- c('Solar','Geothermal',
                  'Wind','Biomass w/ CCS','Biomass',
                  'Hydro','Nuclear','Gas w/ CCS','Gas','Oil w/ CCS','Oil',
                  'Coal w/ CCS','Coal')


#change hydrogen blue, nuclear existing, 
tech.color <- c(  "Biomass" = "#88CEB9",
                  "Biomass w/ CCS" = "white",
                  "Electricity" = "#FEE12B",
                  "Geothermal"= "plum1",
                  "Wind" = "#6BCAF1",
                  "Solar"="#FEE13B",
                  "Hydro" = "#0288A7",
                  "Nuclear" = "#F8991F",
                  "Gas w/ CCS" = "white",
                  "Gas" = "#787878",
                  "Coal w/ CCS" = "white",
                  "Coal" ="black",
                  "Oil w/ CCS" = "white",
                  "Oil"="gray20")

fillScaleTech <- scale_fill_manual(name = "Technology",
                                   values = tech.color,
                                   na.translate = FALSE,
                                   guide = guide_legend(reverse = F, ncol = 1))


tech.pattern <-c(  "Biomass" = "none",
                   "Biomass w/ CCS" = "stripe",
                   "Electricity" = "none",
                   "Geothermal"= "none",
                   "Wind" = "none",
                   "Solar"="none",
                   "Hydro" = "none",
                   "Nuclear" = "none",
                   "Gas w/ CCS" = "stripe",
                   "Gas" = "none",
                   "Coal w/ CCS" = "stripe",
                   "Coal" = "none",
                   "Oil w/ CCS" = "stripe",
                   "Oil"="none")


patternScaleTech <- scale_pattern_manual(name = "Technology",
                                         values = tech.pattern,
                                         na.translate = FALSE,
                                         guide = guide_legend(reverse = F, ncol = 1))

tech.pattern.color <- c(  "Biomass" = "#88CEB9",
                            "Biomass w/ CCS" = "#88CEB9",
                            "Electricity" = "darkgreen",
                            "Geothermal"= "plum1",
                            "Wind" = "#6BCAF1",
                            "Solar"="#FEE13B",
                            "Hydro" = "#0288A7",
                            "Nuclear" = "#F8991F",
                            "Gas w/ CCS" = "#787878",
                            "Gas" = "#787878",
                            "Coal w/ CCS" = "black",
                            "Coal" = "black",
                            "Oil w/ CCS" = "#4A4A4A",
                            "Oil"="brown")
# -------------------------------------------------------------------------


patternColorScaleTech <- scale_pattern_color_manual(name = "Technology",
                                                    values = tech.pattern.color,
                                                    na.translate = FALSE,
                                                    guide = guide_legend(reverse = F, ncol = 1))


list.co2sector <- c('Electric Power Industry','Transportation','Industry','Buildings')

sector.color <- c(
  "Buildings" = 'lightsalmon4',
  "Electric Power Industry" = "#FEE12B",
  "Industry"='darkgrey',
  "Transportation" = 'springgreen3')

sector.line <- c(
  'AP_Run226_CM_LDVshrwt' = 'dashed',
  'EPA Inventory'= 'solid',
  'AP_Run240_EA_solarwind' = 'dotted'
)
list.primary <- c('Renewables','Nuclear','Natural Gas','Petroleum','Coal')
primary.color <- c(
  "Coal" = "black",
  "Petroleum" = "#4A4A4A",
  "Natural Gas" = "#787878",
  "Nuclear" = "#F8991F",
  "Renewables" = 'skyblue'
)

list.capacity <- c('Solar','Wind','Hydroelectric','Geothermal','Pumped Storage','Wood and Wood Derived Fuels',
                   'Other Biomass','Other','Nuclear','Other Gases','Gas','Oil','Coal')
capacity.color <- c(
  'Solar' = "#FEE13B",
  'Wind'="#6BCAF1",
  'Hydroelectric'="#0288A7",
  'Geothermal'="plum1",
  'Pumped Storage'='green',
  'Wood and Wood Derived Fuels'='brown',
  'Other Biomass'="#88CEB9",
  'Other'='pink',
  'Nuclear'="#F8991F",
  'Other Gases'='gray',
  'Gas'="#787878",
  'Oil'="#4A4A4A",
  'Coal'="black"
)


order_vars <- rev(c('Coal', 'Coal w/ CCS', 'Oil', 'Gas', 'Oil w/ CCS', 'Gas w/ CCS', 'Hydro', 
                    'Nuclear', 'Biomass', 'Biomass w/ CCS', 'Wind', 'Solar', 'Geothermal'))
