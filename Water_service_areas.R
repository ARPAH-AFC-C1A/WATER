########################################################
## created: 8/28/2026  
## author: tyler mcdaniel
## purpose: load and clean water service area files
## last modified: 12/15/2026
########################################################


library(ncdf4)
library(sf)
library(tidycensus)
library(magrittr)
library(readr)
library(dplyr)
library(purrr)
library(readxl)
library(dataRetrieval)
library(jsonlite)
library(arcgislayers)
library(haven)
library(ggplot2)

setwd("/Users/tylermcdaniel/Library/CloudStorage/GoogleDrive-tylermc@stanford.edu/My Drive/ARPA-H/data/water/")


# water service areas
cws_boundaries <- st_read("raw_data/Service_Areas_V_3_0.gpkg")


# clean names, select vars of interst
cws_boundaries_clean <- cws_boundaries %>%
  clean_names() %>%
  select(pwsid, pws_name, population_served_count,
         service_area_type, symbology_field, 
         geom)


# make spatial data
cws_boundaries_clean %<>%
  st_as_sf() %>%
  st_transform(crs = "WGS84")

# save boundaries as .geojson
st_write(cws_boundaries_clean, "clean_data/cws_boundaries_clean.geojson")


# water contaminant data
cws_contam <- read_csv("raw_data/nw_cws_06Oct2025.csv") %>%
  select(- `...1`)

# clean names
cws_contam_clean <- cws_contam %>%
  clean_names()

# contaminants to gather
contam_vars <- c(
  "as_avg19901992_imputed","as_avg19931995_imputed","as_avg19961998_imputed",
  "as_avg19992001_imputed","as_avg20022004_imputed","as_avg20052007_imputed",
  "as_avg20062008","as_avg20082010","as_avg20112013",
  "as_avg20142016","as_avg20172019","as_avg20202022", # As 
  
  "ba_avg19901992","ba_avg19931995","ba_avg19961998",
  "ba_avg19992001","ba_avg20022004","ba_avg20052007",
  "ba_avg20062008","ba_avg20082010","ba_avg20112013",
  "ba_avg20142016","ba_avg20172019","ba_avg20202022", # Ba
  
  "cr_avg19901992","cr_avg19931995","cr_avg19961998",
  "cr_avg19992001","cr_avg20022004","cr_avg20052007",
  "cr_avg20062008","cr_avg20082010","cr_avg20112013",
  "cr_avg20142016","cr_avg20172019","cr_avg20202022", # Cr
  
  "fl_avg19901992","fl_avg19931995","fl_avg19961998",
  "fl_avg19992001","fl_avg20022004","fl_avg20052007",
  "fl_avg20062008","fl_avg20082010","fl_avg20112013",
  "fl_avg20142016","fl_avg20172019","fl_avg20202022", # Fl
  
  "nitrate_1989_summed","nitrate_1990_summed","nitrate_1991_summed",
  "nitrate_1992_summed","nitrate_1993_summed","nitrate_1994_summed",
  "nitrate_1995_summed","nitrate_1996_summed","nitrate_1997_summed",
  "nitrate_1998_summed","nitrate_1999_summed","nitrate_2000_summed",
  "nitrate_2001_summed","nitrate_2002_summed","nitrate_2003_summed",
  "nitrate_2004_summed","nitrate_2005_summed","nitrate_2006_summed",
  "nitrate_2007_summed","nitrate_2008_summed","nitrate_2009_summed",
  "nitrate_2010_summed","nitrate_2011_summed","nitrate_2012_summed",
  "nitrate_2013_summed","nitrate_2014_summed","nitrate_2015_summed",
  "nitrate_2016_summed","nitrate_2017_summed","nitrate_2018_summed",
  "nitrate_2019_summed","nitrate_2020_summed","nitrate_2022_summed",
  "nitrate_2023_summed","nitrate_2024_summed", # Ni summed
  
  "se_avg19901992","se_avg19931995","se_avg19961998",
  "se_avg19992001","se_avg20022004","se_avg20052007",
  "se_avg20062008","se_avg20082010","se_avg20112013",
  "se_avg20142016","se_avg20172019","se_avg20202022", # Se  
  
  "u_avg20002011","u_avg20002007","u_avg20082016", # U
  
  "tthm_avg1990","tthm_avg1991","tthm_avg1992","tthm_avg1993","tthm_avg1994","tthm_avg1995",
  "tthm_avg1996","tthm_avg1997","tthm_avg1998","tthm_avg1999","tthm_avg2000","tthm_avg2001",
  "tthm_avg2002","tthm_avg2003","tthm_avg2004","tthm_avg2005",
  "tthm_avg2006","tthm_avg2007","tthm_avg2008","tthm_avg2009", "tthm_avg2010","tthm_avg2011",
  "tthm_avg2012","tthm_avg2013","tthm_avg2014","tthm_avg2015","tthm_avg2016","tthm_avg2017",
  "tthm_avg2018","tthm_avg2019", # tthm
  
  "haa5_avg1993","haa5_avg1994","haa5_avg1995",
  "haa5_avg1996","haa5_avg1997","haa5_avg1998","haa5_avg1999","haa5_avg2000","haa5_avg2001",
  "haa5_avg2002","haa5_avg2003","haa5_avg2004","haa5_avg2005",
  "haa5_avg2006","haa5_avg2007","haa5_avg2008","haa5_avg2009", "haa5_avg2010","haa5_avg2011",
  "haa5_avg2012","haa5_avg2013","haa5_avg2014","haa5_avg2015","haa5_avg2016","haa5_avg2017",
  "haa5_avg2018","haa5_avg2019") #haa5


# select contaminants of interest
cws_contam_clean %<>%
  select(pwsid, pwsid_name, adjusted_total_population_served,
         contam_vars)

# pivot longer
cws_contam_clean %<>%
  pivot_longer(cols = -c(pwsid, pwsid_name, adjusted_total_population_served),
               names_to = "var",
               values_to = "val")

# pull out years, contaminant
cws_contam_clean %<>%
  mutate(avg_period = str_extract(var, "\\d{2,}"),
         contaminant = str_remove(var, "\\d{2,}"))

# remove imputation notes 
cws_contam_clean %<>%
  mutate(contaminant = str_remove(contaminant, "_imputed"))


# function to add years for multi-year averages
add_years <- function(data, k){
  # replace year with initial year
  data_new <- data %>%
    mutate(year = str_sub(avg_period, 1, 4))
  
  # add years 
  data_add <- data_new
  
  for(i in 1:k){
  data_new %<>%
    bind_rows(data_add %>% 
                mutate(year = as.character(as.numeric(year) + i)))
  }
  
  return(data_new)
}


# filter to single-year, three-year, and eight-year measurements

# summed nitrate - 1 year
cws_contam_clean_1year <- cws_contam_clean %>%
  filter(avg_period %in% c(1990:2019) & 
           contaminant %in% c("nitrate__summed"))

# add year variable
cws_contam_clean_1year %<>%
  mutate(year = avg_period)

# most inorganics - 3 years
cws_contam_clean_3year <- cws_contam_clean %>%
  filter(avg_period %in% c("19901992", "19931995",
                     "19961998", "19992001",
                     "20022004", "20052007",
                     "20082010", "20112013",
                     "20142016", "20172019",
                     "20202022") & 
           contaminant %in% c("as_avg", "ba_avg", "cr_avg", 
                              "fl_avg", "se_avg"))

# add years 2 and 3
cws_contam_clean_3year %<>%
  add_years(2)

# check that this worked
table(cws_contam_clean_3year$year, cws_contam_clean_3year$avg_period)

# add average period var
cws_contam_clean_3year %<>%
  mutate(avg_period3yr = avg_period)

# uranium - 8 years 
cws_contam_clean_8year <- cws_contam_clean %>%
  filter(avg_period %in% c("20002007", "20082016") & 
           contaminant %in% c("u_avg"))

# add years 2 - 8
cws_contam_clean_8year %<>%
  add_years(7)

# check that this worked
table(cws_contam_clean_8year$year, cws_contam_clean_8year$avg_period)

# add average period var
cws_contam_clean_8year %<>%
  mutate(avg_period8yr = avg_period)


# combine files
cws_contam_clean <- bind_rows(cws_contam_clean_1year,
                              cws_contam_clean_3year,
                              cws_contam_clean_8year)


# recode contaminant values
cws_contam_clean %<>%
  mutate(contaminant = case_match(contaminant,
                                  "as_avg" ~ "arsenic_3yr",
                                  "ba_avg" ~ "barium_3yr",
                                  "cr_avg" ~ "chromium_3yr",
                                  "fl_avg" ~ "flouride_3yr",
                                  "nitrate__summed" ~ "nitrate_1yr",
                                  "se_avg" ~ "selenium_3yr",
                                  "u_avg" ~ "uranium_8yr"))

# select vars of interest, pivot wider
cws_contam_clean %<>% 
  select(pwsid, pwsid_name, adjusted_total_population_served,
         avg_period3yr, avg_period8yr,
         year, contaminant, val) %>%
  pivot_wider(names_from = "contaminant",
              values_from = "val")

# save as csv
write_csv(cws_contam_clean, "clean_data/cws_contam_clean.csv")
# cws_contam_clean <- read_csv("clean_data/cws_contam_clean.csv")


## to merge contaminant data with boundaries, perform a simple join based on pwsid
## e.g.

# join with boundary files
cws_contam_clean %<>%
  left_join(cws_boundaries_clean)

