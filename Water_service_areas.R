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


# join with boundary files
cws_contam_clean %<>%
  left_join(cws_boundaries_clean)

# save as csv
write_csv(cws_contam_clean, "clean_data/cws_contam_clean.csv")

# make spatial data
cws_contam_clean %<>%
  st_as_sf() %>%
  st_transform(crs = "WGS84")


# save as .geojson
st_write(cws_contam_clean, "clean_data/cws_contam.geojson")


######################################################################################################################################

## note: the following code is from the WATER EPI LAB: 

######################################################################################################################################

#### Example code to QC areal-level public water contaminant databases 
#### Last updated: 19 June 2025 
#### aen2136@cumc.columbia.edu


# 0. Load packages and set functions ----
# Loading packages and setup 
library(tidyverse)
library(Hmisc)
library(officer)
library(flextable)


raincloud_theme_rcplots = theme(
  text = element_text(size = 10),
  axis.title.x = element_text(size = 10),
  axis.title.y = element_blank(),
  axis.text = element_text(size = 10),
  axis.text.x = element_text(angle = 45, vjust = 0.5),
  legend.title=element_text(size=16),
  legend.text=element_text(size=16),
  legend.position = "right",
  plot.title = element_text(hjust=0.5,lineheight=.8, face="bold", size = 18),
  panel.border = element_blank(),
  panel.grid.minor = element_blank(),
  panel.grid.major = element_blank(),
  axis.line.x = element_line(colour = 'black', size=0.5, linetype='solid') )


"%||%" <- function(a, b) {
  if (!is.null(a)) a else b
}


geom_flat_violin <- function(mapping = NULL, data = NULL, stat = "ydensity",
                             position = "dodge", trim = TRUE, scale = "area",
                             show.legend = NA, inherit.aes = TRUE, ...) {
  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomFlatViolin,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      trim = trim,
      scale = scale,
      ...
    )
  )
}


#' @rdname ggplot2-ggproto
#' @format NULL
#' @usage NULL
#' @export


GeomFlatViolin <-
  ggproto("GeomFlatViolin", Geom,
          setup_data = function(data, params) {
            data$width <- data$width %||%
              params$width %||% (resolution(data$x, FALSE) * 0.9)
            
            # ymin, ymax, xmin, and xmax define the bounding rectangle for each group
            data %>%
              group_by(group) %>%
              mutate(ymin = min(y),
                     ymax = max(y),
                     xmin = x,
                     xmax = x + width / 2)
            
          },
          
          draw_group = function(data, panel_scales, coord) {
            # Find the points for the line to go all the way around
            data <- transform(data, xminv = x,
                              xmaxv = x + violinwidth * (xmax - x))
            
            # Make sure it's sorted properly to draw the outline
            newdata <- rbind(plyr::arrange(transform(data, x = xminv), y),
                             plyr::arrange(transform(data, x = xmaxv), -y))
            
            # Close the polygon: set first and last point the same
            # Needed for coord_polar and such
            newdata <- rbind(newdata, newdata[1,])
            
            ggplot2:::ggname("geom_flat_violin", GeomPolygon$draw_panel(newdata, panel_scales, coord))
          },
          
          draw_key = draw_key_polygon,
          
          default_aes = aes(weight = 1, colour = "grey20", fill = "white", size = 0.5,
                            alpha = NA, linetype = "solid"),
          
          required_aes = c("x", "y")
  )


plotpal_blue <- c("#08589e","#2b8cbe")


### end
# 1. CWS level data  ----
## 1A. Load and extract contaminant class databases   ----
CWSdata_all<-read.csv("~/Dropbox/Research/Nationwide_ZCTA_CWS_Contams/ZCTAs/Area_Population_Averages_by_State_Aug2023/cwsdata_all_17May2025.csv")%>%janitor::clean_names() 


write.csv(CWSdata_all, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_cws_allcontams_5June2025.csv")
# make a copy with naming convention for sharing externally:
write.csv(CWSdata_all, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/WEL_Archive_June2025/Datafiles/nw_cws_allcontams_5June2025.csv")



CWSdata_all <- read_csv("nw_cws_06Oct2025.csv") %>%
  select(-`...1`)



col_names <- colnames(CWSdata_all)
# Extract prefix before the first underscore
prefixes <- sub("_.*", "", col_names)
# Create a frequency table
prefix_table <- table(prefixes)
# View the table
print(prefix_table)


# Export contam class specific databases
cws_inorganics<-CWSdata_all %>%
  dplyr::select(pwsid,adjusted_total_population_served,contains("as_"), contains("ba_"), contains("be_"), contains("cd_"), contains("cn_"), contains("cr_"), contains("cu_"), contains("fl_"),
                contains("hg_"), contains("mean_"), contains("max_"), contains("nitrate"), contains("nitrite"), contains("pb_"), contains("sb_"), contains("se_"), contains("tl_"), contains("u_"))
dim(cws_inorganics) #685 cols
write.csv(cws_inorganics, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_cws_inorganics_5June2025.csv")


cws_dbps<-CWSdata_all %>%
  dplyr::select(pwsid,adjusted_total_population_served,contains("bromate_"), contains("bromodichloromethane_"), contains("bromoform_"), contains("chlorite_"), contains("chloroform_"),
                contains("dibromoacetic_"), contains("dibromochloromethane_"), contains("dichloroacetic_"), contains("haa5_"), contains("monobromoacetic_"),
                contains("monochloroacetic_"), contains("trichloroacetic_"), contains("tthm_"))
dim(cws_dbps) #2298 cols
write.csv(cws_dbps, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_cws_dbps_5June2025.csv")


cws_organics<-CWSdata_all %>%
  dplyr::select(pwsid,adjusted_total_population_served, contains("atrazine_"), contains("c12dce_"), contains("d2ehp_"), contains("dalapon_"), contains("dbcp12_"), contains("dce11_"),
                contains("ethylbenzene_"), contains("tce111_"), contains("tetrachloroethylene_"), contains("trichloroethylene_"), contains("toluene_"), contains("xylenes_"))
dim(cws_organics) #603 cols
write.csv(cws_organics, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_cws_organics_5June2025.csv")


## 1B. Quick QC document  ----


# Define the list of variables and years
qc_vars <- c(
  "as_avg19901992","as_avg19931995","as_avg19961998",
  "as_avg19992001","as_avg20022004","as_avg20052007",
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
  
  "nitrate_19901992_summed","nitrate_19931995_summed","nitrate_19961998_summed",
  "nitrate_19992001_summed","nitrate_20022004_summed","nitrate_20052007_summed",
  "nitrate_20062008_summed","nitrate_20082010_summed","nitrate_20112013_summed",
  "nitrate_20142016_summed","nitrate_20172019_summed","nitrate_20202022_summed", # Ni summed
  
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


years <- c(
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # As
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Ba
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Cr
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Fl
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Nitrate_summed
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Se
  "2000-2011","2000-2007","2008-2016", # U
  
  "1990","1991","1992","1993","1994","1995",
  "1996","1997","1998","1999","2000","2001",
  "2002","2003","2004","2005",
  "2006","2007","2008","2009", "2010","2011",
  "2012","2013","2014","2015","2016","2017",
  "2018","2019", # tthm
  
  "1993","1994","1995",
  "1996","1997","1998","1999","2000","2001",
  "2002","2003","2004","2005",
  "2006","2007","2008","2009", "2010","2011",
  "2012","2013","2014","2015","2016","2017",
  "2018","2019") #haa5


# Assign MCL/MRL values based on variable name patterns
# Create an empty dataframe
qc_limits <- data.frame(
  var_name = qc_vars,
  MCL = NA,
  MRL = 1  # Default MRL is 1 for all
)
qc_limits <- qc_limits %>%
  mutate(
    MCL = case_when(
      grepl("as_", var_name) ~ 10,
      grepl("u_", var_name) ~ 30,
      grepl("fl_", var_name) ~ 4000,
      grepl("nitrate", var_name) ~ 10000,
      grepl("tthm_", var_name) ~ 80,
      grepl("haa5_", var_name) ~ 60,
      grepl("se_", var_name) ~ 50,
      grepl("cr_", var_name) ~ 100,
      grepl("ba_", var_name) ~ 2000,
      TRUE ~ NA_real_  # If no match, keep NA
    )
  )


# Function to generate summary stats
get_summary_table <- function(data, var_name) {
  summary_stats <- data %>%
    dplyr::summarise(
      Min = min(.data[[var_name]], na.rm = TRUE),
      Q1 = quantile(.data[[var_name]], 0.25, na.rm = TRUE),
      Median = median(.data[[var_name]], na.rm = TRUE),
      Mean = mean(.data[[var_name]], na.rm = TRUE),
      Q3 = quantile(.data[[var_name]], 0.75, na.rm = TRUE),
      Max = max(.data[[var_name]], na.rm = TRUE),
      n_Available = sum(!is.na(.data[[var_name]])),
      n_Missing = sum(is.na(.data[[var_name]]))
    ) %>%
    as.data.frame()  # Ensure it's a dataframe before exporting
  
  return(summary_stats)
}


# where to save each individual raincloud plot to call back into document
folder.output <- "/Users/tylermcdaniel/Library/CloudStorage/GoogleDrive-tylermc@stanford.edu/My Drive/ARPA-H/Test_data_files/WATER_EPI_Lab/eda_rainclouds_June2025/"
if( !file.exists( folder.output ) ) {
  dir.create( file.path( folder.output ) )
}




# Create a new Word document
doc <- read_docx()
export_date <- format(Sys.Date(), "%Y-%m-%d")
bold_ht_text <- fpar(ftext("How to read this document:", prop = fp_text(bold = TRUE)))


# Add title page
doc <- doc %>%
  body_add_par("Summary statistics of nationwide CWS data", style = "Table Caption") %>%
  body_add_par(export_date, style = "Normal") %>%
  body_add_par(paste("Data Source: cwsdata_all_17May2025.csv"), style = "Normal") %>%
  body_add_par("", style = "Normal") %>%  # Spacer
  body_add_fpar(bold_ht_text) %>%
  body_add_par("This report presents summary statistics and visualizations for nationwide WATER EPI Lab key public water concentration estimates (CWS). Each section includes a summary table and a raincloud plot. The vertical lines in the plots represent regulatory relevant values: a solid line for the Maximum Contaminant Level (MCL) and a dashed line for the Minimum Reporting Level (MRL). ", style = "Normal") %>%
  body_add_break()  # Page break before the loop starts


# Add a Table of Contents
doc <- doc %>%
  body_add_toc(level = 1) %>%  # Generates a clickable TOC with Heading 1
  body_add_break()  # Page break after TOC


# Loop through each variable
for (var_name in qc_vars) {
  # Retrieve MCL and MRL for this variable
  limits <- qc_limits %>% filter(var_name == !!var_name)
  MCL <- limits$MCL
  MRL <- limits$MRL
  
  # Compute summary statistics
  summary_table <- CWSdata_all %>%
    dplyr::summarise(
      Min = round(min(.data[[var_name]], na.rm = TRUE),2),
      Q1 = round(quantile(.data[[var_name]], 0.25, na.rm = TRUE),2),
      Median = round(median(.data[[var_name]], na.rm = TRUE),2),
      Q3 = round(quantile(.data[[var_name]], 0.75, na.rm = TRUE),2),
      Max = round(max(.data[[var_name]], na.rm = TRUE),2),
      N_Available = sum(!is.na(.data[[var_name]])),
      N_Missing = sum(is.na(.data[[var_name]]))
    ) %>%
    as.data.frame()
  
  # Create the raincloud plots
  raincloud_plot <- ggplot(CWSdata_all, aes(y = log(.data[[var_name]]), x = 1,color=as.factor(1), fill=as.factor(1))) +
    geom_flat_violin(position = position_nudge(x = .2, y = 0), alpha = .8, color="black") +
    geom_point(aes(y = log(.data[[var_name]])),color=plotpal_blue[1], position = position_jitter(width = .1), size = 2, alpha = 0.4) +
    geom_boxplot(width = .17, outlier.shape = NA, alpha = 0.5, lwd=1, color="black") +
    geom_hline(aes(yintercept = log(MCL), linetype = "solid"), color = "tomato4", size = 0.75) +
    geom_hline(aes(yintercept = log(MRL), linetype = "dotdash"), color = "darkgreen", size = 0.75) +
    coord_flip() +
    theme_minimal() +
    raincloud_theme_rcplots+
    guides(color = "none", fill = "none", linetype = "none") +  # Removes the legend
    scale_color_manual(values = plotpal_blue) +
    scale_fill_manual(values = plotpal_blue) +
    #scale_y_continuous(labels = ~exp(.x)) +  # Exponentiates labels while keeping log scale for plotting
    scale_y_continuous(labels = function(x) round(exp(x), 2)) +
    labs(y = paste(var_name, "(log scale)"), x = "") +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  
  # Save the plot as an image
  plot_filename <- paste0(folder.output, var_name, "_plot.png")
  ggsave(plot_filename, raincloud_plot, width = 6, height = 4, dpi = 300)
  Sys.sleep(10) 
  # Add content to the Word document
  doc <- doc %>%
    body_add_par(var_name, style = "heading 1") %>% # <-- Makes it appear in the TOC
    body_add_par(paste("Number of Available Observations:", summary_table$N_Available), style = "Normal") %>%
    body_add_par(paste("Number of Missing Observations:", summary_table$N_Missing), style = "Normal") %>%
    body_add_par(paste("MCL (μg/L):", MCL), style = "Normal") %>%
    body_add_par(paste("MRL (μg/L):", MRL), style = "Normal") %>%
    body_add_flextable(flextable(summary_table) %>% align(align = "left", part = "all")) %>%
    body_add_par("")  %>%
    body_add_img(src = plot_filename, width = 6, height = 4)%>%  
    body_add_break()  # <--- Inserts a page break after each variable
}


# Save the final Word document
print(doc, target = "/Users/tylermcdaniel/Library/CloudStorage/GoogleDrive-tylermc@stanford.edu/My Drive/ARPA-H/Test_data_files/WATER_EPI_Lab/nw_cws_EDA_5June2025.docx")




## 1C. QC maps   ----
library(Cairo)
library(sf)


#Set map theme
map_theme = theme(
  text = element_blank(),
  axis.title.x = element_blank(),
  axis.title.y = element_blank(),
  axis.text.x = element_blank(),
  legend.position = "right",
  axis.line.x = element_line(colour = 'black', size=0.5, linetype='solid'),
  axis.line.y = element_blank(),
  legend.key.size = unit(3, 'cm'),
  legend.title = element_text(size = 30),
  legend.text = element_text(size = 30),
  plot.title = element_text(size = 30),
  axis.line = element_blank(),
  legend.key = element_rect(colour = "black"),
  panel.grid.major = element_blank(),  # Remove major grid lines
  panel.grid.minor = element_blank(),  # Remove minor grid lines
  axis.text = element_blank(),        # Remove lat/long text
  axis.ticks = element_blank(),       # Remove tick marks
  panel.border = element_blank())


mypal2<-c("white","#fef0d9", "#fdd49e","#fdbb84","#fc8d59","#e34a33","#b30000")
state_outline3<-tigris::states(year=2010, cb=TRUE, resolution="20m") %>%
  tigris::shift_geometry(preserve_area = FALSE, position="below") 
bbox <- st_bbox(state_outline3)  # Get bounding box after shifting; this bbox has too small a ymax
contig_bbox <- st_bbox(state_outline3 %>% filter(!NAME %in% c("Alaska", "Hawaii", "Puerto Rico")))


p <- sf::st_read("/Users/annenigra/Dropbox/Research/Nationwide_ZCTA_CWS_Contams/EPA_CWS_Boundaries/EPA_CWS_V1/EPA_CWS_V1.shp") 
epa_cws = st_make_valid(p)
colnames(epa_cws)[colnames(epa_cws) == "PWSID"] ="pwsid"


epa_cws<-merge(epa_cws,CWSdata_all,by="pwsid",all.x=T)
epa_cws<-epa_cws%>%
  tigris::shift_geometry(preserve_area = FALSE, position="below") 


### 1. Arsenic:
# Variables to map
arsenic_vars <- c("as_avg20062008","as_avg20052007","as_avg20082010","as_avg20112013", "as_avg20142016","as_avg20172019" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the arsenic variables
for (i in seq_along(arsenic_vars)) {
  
  var_name <- arsenic_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 2)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 2 & epa_cws[[var_name]] <= 5)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 5 & epa_cws[[var_name]] <= 8)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 8 & epa_cws[[var_name]] <= 10)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 10)] <- 6
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Arsenic (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels = c("N/A", "≤ 1", ">1-2", ">2-5", ">5-8", ">8-10", ">10 (MCL)")) +
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    # geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  ##    ggtitle(paste("Panel", LETTERS[i])) +  # Assigns titles A, B, C dynamically
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 2. Fluoride:
# Variables to map
fluoride_vars <- c("fl_avg20062008","fl_avg20052007","fl_avg20082010","fl_avg20112013", "fl_avg20142016","fl_avg20172019" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the fluoride variables
for (i in seq_along(fluoride_vars)) {
  
  var_name <- fluoride_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 100)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 100 & epa_cws[[var_name]] <= 700)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 700 & epa_cws[[var_name]] <= 1500)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1500& epa_cws[[var_name]] <= 4000)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 4000)] <- 6
  
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Fluoride (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤1", ">1-100", ">100-700",">700-1,500",">1,500-4,000",">4,000 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    # geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 3. Nitrate/nitrite:
# Variables to map
nitrate_vars <- c("nitrate_20062008_summed","nitrate_20052007_summed","nitrate_20082010_summed","nitrate_20112013_summed", "nitrat_avg20142016_summed","nitrate_20172019_summed" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the nitrate variables
for (i in seq_along(nitrate_vars)) {
  
  var_name <- nitrate_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 500)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 500 & epa_cws[[var_name]] <= 5000)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 5000 & epa_cws[[var_name]] <= 7500)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 7500 & epa_cws[[var_name]] <= 10000)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 10000)] <- 6
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Nitrate/nitrite (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤1", ">1-500", ">500-5000",">5000-7,500",">7,500-10,000",">10,000"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 3. Uranium
# Variables to map
uranium_vars <- c("u_avg20002011","u_avg20002007","u_avg20082016")
years <- c("2000-2011","2000-2007","2008-20116")
# Loop through the uranium variables
for (i in seq_along(uranium_vars)) {
  
  var_name <- uranium_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 5)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 5 & epa_cws[[var_name]] <= 10)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 10 & epa_cws[[var_name]] <= 15)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 15& epa_cws[[var_name]] <= 30)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 30)] <- 6
  
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Uranium (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-5", ">5-10",">10-15",">15-30",">30 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    # geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}


### 4. TTHM, multi-yearly averages
# Variables to map
tthm_vars <- c("tthm_avg20062008","tthm_avg20052007","tthm_avg20082010","tthm_avg20112013", "tthm_avg20142016","tthm_avg20172019" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the tthm variables
for (i in seq_along(tthm_vars)) {
  
  var_name <- tthm_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 10)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 10 & epa_cws[[var_name]] <= 30)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 30 & epa_cws[[var_name]] <= 60)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 60& epa_cws[[var_name]] <= 80)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 80)] <- 6
  
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Trihalomethanes (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-10", ">10-30",">30-60",">60-80",">80 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 5. TTHM, yearly
# Variables to map
tthm_vars <- c("tthm_avg2006","tthm_avg2007","tthm_avg2008","tthm_avg2009", "tthm_avg2010","tthm_avg2011",
               "tthm_avg2012","tthm_avg2013","tthm_avg2014","tthm_avg2015","tthm_avg2016","tthm_avg2017",
               "tthm_avg2018","tthm_avg2019")
years <- c("2006","2007","2008", "2009", "2010", "2011", "2012", "2013", "2014", "2015", "2016", "2017", "2018", "2019")
# Loop through the tthm variables
for (i in seq_along(tthm_vars)) {
  
  var_name <- tthm_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 10)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 10 & epa_cws[[var_name]] <= 30)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 30 & epa_cws[[var_name]] <= 60)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 60& epa_cws[[var_name]] <= 80)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 80)] <- 6
  
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Trihalomethanes (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-10", ">10-30",">30-60",">60-80",">80 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}


### 6. HAA5, multi-yearly averages
# Variables to map
haa5_vars <- c("haa5_avg20062008","haa5_avg20052007","haa5_avg20082010","haa5_avg20112013", "haa5_avg20142016","haa5_avg20172019" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the tthm variables
for (i in seq_along(haa5_vars)) {
  
  var_name <- haa5_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 5)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 5 & epa_cws[[var_name]] <= 15)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 15 & epa_cws[[var_name]] <= 30)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 30& epa_cws[[var_name]] <= 60)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 60)] <- 6
  
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Haloacetic acids (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-5", ">5-15",">15-30",">30-60",">60 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 7. HAA5, yearly
# Variables to map
haa5_vars <- c("haa5_avg2006","haa5_avg2007","haa5_avg2008","haa5_avg2009", "haa5_avg2010","haa5_avg2011",
               "haa5_avg2012","haa5_avg2013","haa5_avg2014","haa5_avg2015","haa5_avg2016","haa5_avg2017",
               "haa5_avg2018","haa5_avg2019")
years <- c("2006","2007","2008", "2009", "2010", "2011", "2012", "2013", "2014", "2015", "2016", "2017", "2018", "2019")
# Loop through the tthm variables
for (i in seq_along(haa5_vars)) {
  
  var_name <- haa5_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  epa_cws[[cat_var]] <- NA
  epa_cws[[cat_var]][which(epa_cws[[var_name]] <= 1)] <- 1
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 1 & epa_cws[[var_name]] <= 5)] <- 2
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 5 & epa_cws[[var_name]] <= 15)] <- 3
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 15 & epa_cws[[var_name]] <= 30)] <- 4
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 30& epa_cws[[var_name]] <= 60)] <- 5
  epa_cws[[cat_var]][which(epa_cws[[var_name]] > 60)] <- 6
  
  
  # Replace NAs with 0
  epa_cws[[cat_var]][which(is.na(epa_cws[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = epa_cws, linewidth=0.05, aes(fill = as.factor(epa_cws[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Haloacetic acids (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-5", ">5-15",">15-30",">30-60",">60 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/cws_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}










### end


## 1D. Codebook ----
library(codebookr)
library(dplyr)
library(stringr)


# Lookup table for contaminants
lookup_contaminants <- c(
  u = "Uranium",
  pb = "Lead",
  tthm = "Total trihalomethanes",
  hhaa5 = "Haloacetic acids (HAA5)"
)


# Function to auto-generate labels
make_description <- function(varname) {
  contaminant_match <- str_extract(varname, "^[a-z0-9]+")
  contaminant <- lookup_contaminants[contaminant_match]
  
  type <- case_when(
    str_detect(varname, "avg") ~ "average concentration",
    str_detect(varname, "max") ~ "maximum concentration",
    TRUE ~ ""
  )
  
  year <- str_extract(varname, "\\d{4}")
  
  season <- case_when(
    str_detect(varname, "winter") ~ "winter",
    str_detect(varname, "summer") ~ "summer",
    TRUE ~ ""
  )
  
  weight <- case_when(
    str_detect(varname, "_p$") ~ "population-weighted",
    str_detect(varname, "_a$") ~ "area-weighted",
    str_detect(varname, "popserved") ~ "population served size",
    TRUE ~ ""
  )
  
  label <- str_squish(glue::glue("{contaminant} {type} {season} {year}, {weight}"))
  stringr::str_to_sentence(label)
}


# Assign variable labels to your data
for (v in names(df)) {
  attr(df[[v]], "label") <- make_description(v)
}




# Create codebook object
cb <- codebookr::create_codebook(CWSdata_all)


# Export to Excel
export_codebook(cb, file_path = "/Users/annenigra/Desktop/codebook.xlsx")






### end
# 2. Tracts 2010 ----
## 2A. Load and extract contaminant class databases:   ----
tract2010<-read.csv("/Users/annenigra/Dropbox/Research/Nationwide_ZCTA_CWS_Contams/ZCTAs/Area_Population_Averages_by_State_Aug2023/nw_2010tract_cws2_16May2025_nhgis.csv" )%>%
  janitor::clean_names()
# make a copy with naming convention for sharing externally:
write.csv(tract2010, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/WEL_Archive_June2025/Datafiles/nw_2010tracts_5June2025_nhgis.csv")


# Remove columns ending in _a and _popserved
tract2010<-tract2010 %>%
  dplyr::select(geoid_2010_tract,contains("_p"))


write.csv(tract2010, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_tracts2010_allcontams_5June2025.csv")


col_names <- colnames(tract2010)
# Extract prefix before the first underscore
prefixes <- sub("_.*", "", col_names)
# Create a frequency table
prefix_table <- table(prefixes)
# View the table
print(prefix_table)


# Export contam class specific databases
tracts2010_inorganics<-tract2010 %>%
  dplyr::select(geoid_2010_tract,contains("as_"), contains("ba_"), contains("be_"), contains("cd_"), contains("cn_"), contains("cr_"), contains("cu_"), contains("fl_"),
                contains("hg_"), contains("mean_"), contains("max_"), contains("nitrate"), contains("nitrite"), contains("pb_"), contains("sb_"), contains("se_"), contains("tl_"), contains("u_"))
dim(tracts2010_inorganics) #1433 cols
write.csv(tracts2010_inorganics, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_tracts2010_inorganics_5June2025.csv")


tracts2010_dbps<-tract2010%>%
  dplyr::select(geoid_2010_tract,contains("bromate_"), contains("bromodichloromethane_"), contains("bromoform_"), contains("chlorite_"), contains("chloroform_"),
                contains("dibromoacetic_"), contains("dibromochloromethane_"), contains("dichloroacetic_"), contains("haa5_"), contains("monobromoacetic_"),
                contains("monochloroacetic_"), contains("trichloroacetic_"), contains("tthm_"))
dim(tracts2010_dbps) #4593 cols
write.csv(tracts2010_dbps, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_tracts2010_dbps_5June2025.csv")


tracts2010_organics<-tract2010 %>%
  dplyr::select(geoid_2010_tract, contains("atrazine_"), contains("c12dce_"), contains("d2ehp_"), contains("dalapon_"), contains("dbcp12_"), contains("dce11_"), 
                contains("ethylbenzene_"), contains("tce111_"), contains("tetrachloroethylene_"), contains("trichloroethylene_"), contains("toluene_"), contains("xylenes_"))
dim(tracts2010_organics) #1203- DONE  cols
write.csv(tracts2010_organics, file="/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Datafiles/Nationwide/June 2025 archive/nw_tracts2010_organics_5June2025.csv")






## 2B. Quick QC doc   ----


qc_vars <- c(
  "as_avg19901992_p","as_avg19931995_p","as_avg19961998_p",
  "as_avg19992001_p","as_avg20022004_p","as_avg20052007_p",
  "as_avg20062008_p","as_avg20082010_p","as_avg20112013_p",
  "as_avg20142016_p","as_avg20172019_p","as_avg20202022_p", # As 
  
  "ba_avg19901992_p","ba_avg19931995_p","ba_avg19961998_p",
  "ba_avg19992001_p","ba_avg20022004_p","ba_avg20052007_p",
  "ba_avg20062008_p","ba_avg20082010_p","ba_avg20112013_p",
  "ba_avg20142016_p","ba_avg20172019_p","ba_avg20202022_p", # Ba
  
  "cr_avg19901992_p","cr_avg19931995_p","cr_avg19961998_p",
  "cr_avg19992001_p","cr_avg20022004_p","cr_avg20052007_p",
  "cr_avg20062008_p","cr_avg20082010_p","cr_avg20112013_p",
  "cr_avg20142016_p","cr_avg20172019_p","cr_avg20202022_p", # Cr
  
  "fl_avg19901992_p","fl_avg19931995_p","fl_avg19961998_p",
  "fl_avg19992001_p","fl_avg20022004_p","fl_avg20052007_p",
  "fl_avg20062008_p","fl_avg20082010_p","fl_avg20112013_p",
  "fl_avg20142016_p","fl_avg20172019_p","fl_avg20202022_p", # Fl
  
  "nitrate_19901992_summed_p","nitrate_19931995_summed_p","nitrate_19961998_summed_p",
  "nitrate_19992001_summed_p","nitrate_20022004_summed_p","nitrate_20052007_summed_p",
  "nitrate_20062008_summed_p","nitrate_20082010_summed_p","nitrate_20112013_summed_p",
  "nitrate_20142016_summed_p","nitrate_20172019_summed_p","nitrate_20202022_summed_p", # Ni summed
  
  "se_avg19901992_p","se_avg19931995_p","se_avg19961998_p",
  "se_avg19992001_p","se_avg20022004_p","se_avg20052007_p",
  "se_avg20062008_p","se_avg20082010_p","se_avg20112013_p",
  "se_avg20142016_p","se_avg20172019_p","se_avg20202022_p", # Se  
  
  "u_avg20002011_p","u_avg20002007_p","u_avg20082016_p", # U
  
  "tthm_avg1990_p","tthm_avg1991_p","tthm_avg1992_p","tthm_avg1993_p","tthm_avg1994_p","tthm_avg1995_p",
  "tthm_avg1996_p","tthm_avg1997_p","tthm_avg1998_p","tthm_avg1999_p","tthm_avg2000_p","tthm_avg2001_p",
  "tthm_avg2002_p","tthm_avg2003_p","tthm_avg2004_p","tthm_avg2005_p",
  "tthm_avg2006_p","tthm_avg2007_p","tthm_avg2008_p","tthm_avg2009_p", "tthm_avg2010_p","tthm_avg2011_p",
  "tthm_avg2012_p","tthm_avg2013_p","tthm_avg2014_p","tthm_avg2015_p","tthm_avg2016_p","tthm_avg2017_p",
  "tthm_avg2018_p","tthm_avg2019_p", # tthm
  
  "haa5_avg1993_p","haa5_avg1994_p","haa5_avg1995_p",
  "haa5_avg1996_p","haa5_avg1997_p","haa5_avg1998_p","haa5_avg1999_p","haa5_avg2000_p","haa5_avg2001_p",
  "haa5_avg2002_p","haa5_avg2003_p","haa5_avg2004_p","haa5_avg2005_p",
  "haa5_avg2006_p","haa5_avg2007_p","haa5_avg2008_p","haa5_avg2009_p", "haa5_avg2010_p","haa5_avg2011_p",
  "haa5_avg2012_p","haa5_avg2013_p","haa5_avg2014_p","haa5_avg2015_p","haa5_avg2016_p","haa5_avg2017_p",
  "haa5_avg2018_p","haa5_avg2019_p") #haa5


years <- c(
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # As
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Ba
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Cr
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Fl
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Nitrate_summed
  "1990-1992","1993-1995","1996-1998",
  "1999-2001","2002-2004","2005-2007",
  "2006-2008","2008-2010","2011-2013",
  "2014-2016","2017-2019","2020-2022", # Se
  "2000-2011","2000-2007","2008-2016", # U
  
  "1990","1991","1992","1993","1994","1995",
  "1996","1997","1998","1999","2000","2001",
  "2002","2003","2004","2005",
  "2006","2007","2008","2009", "2010","2011",
  "2012","2013","2014","2015","2016","2017",
  "2018","2019", # tthm
  
  "1993","1994","1995",
  "1996","1997","1998","1999","2000","2001",
  "2002","2003","2004","2005",
  "2006","2007","2008","2009", "2010","2011",
  "2012","2013","2014","2015","2016","2017",
  "2018","2019") #haa5


# Assign MCL/MRL values based on variable name patterns
# Create an empty dataframe
qc_limits <- data.frame(
  var_name = qc_vars,
  MCL = NA,
  MRL = 1  # Default MRL is 1 for all
)
qc_limits <- qc_limits %>%
  mutate(
    MCL = case_when(
      grepl("as_", var_name) ~ 10,
      grepl("u_", var_name) ~ 30,
      grepl("fl_", var_name) ~ 4000,
      grepl("nitrate", var_name) ~ 10000,
      grepl("tthm_", var_name) ~ 80,
      grepl("haa5_", var_name) ~ 60,
      grepl("se_", var_name) ~ 50,
      grepl("cr_", var_name) ~ 100,
      grepl("ba_", var_name) ~ 2000,
      TRUE ~ NA_real_  # If no match, keep NA
    )
  )




# Function to generate summary stats
get_summary_table <- function(data, var_name) {
  summary_stats <- data %>%
    dplyr::summarise(
      Min = min(.data[[var_name]], na.rm = TRUE),
      Q1 = quantile(.data[[var_name]], 0.25, na.rm = TRUE),
      Median = median(.data[[var_name]], na.rm = TRUE),
      Mean = mean(.data[[var_name]], na.rm = TRUE),
      Q3 = quantile(.data[[var_name]], 0.75, na.rm = TRUE),
      Max = max(.data[[var_name]], na.rm = TRUE),
      n_Available = sum(!is.na(.data[[var_name]])),
      n_Missing = sum(is.na(.data[[var_name]]))
    ) %>%
    as.data.frame()  # Ensure it's a dataframe before exporting
  
  return(summary_stats)
}


# where to save each individual raincloud plot to call back into document
folder.output <- "/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/"
if( !file.exists( folder.output ) ) {
  dir.create( file.path( folder.output ) )
}




# Create a new Word document
doc <- read_docx()
export_date <- format(Sys.Date(), "%Y-%m-%d")
bold_ht_text <- fpar(ftext("How to read this document:", prop = fp_text(bold = TRUE)))


# Add title page
doc <- doc %>%
  body_add_par("Summary statistics of nationwide tract 2010 data", style = "Table Caption") %>%
  body_add_par(export_date, style = "Normal") %>%
  body_add_par(paste("Data Source: nw_2010tract_cws2_16May2025_nhgis.csv"), style = "Normal") %>%
  body_add_par("_p", style = "Normal") %>%  # Spacer
  body_add_fpar(bold_ht_text) %>%
  body_add_par("This report presents summary statistics and visualizations for nationwide WATER EPI Lab key public water concentration estimates (2010 tracts). Each section includes a summary table and a raincloud plot. The vertical lines in the plots represent regulatory relevant values: a solid line for the Maximum Contaminant Level (MCL) and a dashed line for the Minimum Reporting Level (MRL).", style = "Normal") %>%
  body_add_break()  # Page break before the loop starts


# Add a Table of Contents
doc <- doc %>%
  body_add_toc(level = 1) %>%  # Generates a clickable TOC with Heading 1
  body_add_break()  # Page break after TOC


# Loop through each variable
for (var_name in qc_vars) {
  # Retrieve MCL and MRL for this variable
  limits <- qc_limits %>% filter(var_name == !!var_name)
  MCL <- limits$MCL
  MRL <- limits$MRL
  
  # Compute summary statistics
  summary_table <- tract2010 %>%
    dplyr::summarise(
      Min = round(min(.data[[var_name]], na.rm = TRUE),2),
      Q1 = round(quantile(.data[[var_name]], 0.25, na.rm = TRUE),2),
      Median = round(median(.data[[var_name]], na.rm = TRUE),2),
      Q3 = round(quantile(.data[[var_name]], 0.75, na.rm = TRUE),2),
      Max = round(max(.data[[var_name]], na.rm = TRUE),2),
      N_Available = sum(!is.na(.data[[var_name]])),
      N_Missing = sum(is.na(.data[[var_name]]))
    ) %>%
    as.data.frame()
  
  # Create the raincloud plots
  raincloud_plot <- ggplot(tract2010, aes(y = log(.data[[var_name]]), x = 1,color=as.factor(1), fill=as.factor(1))) +
    geom_flat_violin(position = position_nudge(x = .2, y = 0), alpha = .8, color="black") +
    geom_point(aes(y = log(.data[[var_name]])),color=plotpal_blue[1], position = position_jitter(width = .1), size = 2, alpha = 0.4) +
    geom_boxplot(width = .17, outlier.shape = NA, alpha = 0.5, lwd=1, color="black") +
    geom_hline(aes(yintercept = log(MCL), linetype = "solid"), color = "tomato4", size = 0.75) +
    geom_hline(aes(yintercept = log(MRL), linetype = "dotdash"), color = "darkgreen", size = 0.75) +
    coord_flip() +
    theme_minimal() +
    raincloud_theme_rcplots+
    guides(color = "none", fill = "none", linetype = "none") +  # Removes the legend
    scale_color_manual(values = plotpal_blue) +
    scale_fill_manual(values = plotpal_blue) +
    #scale_y_continuous(labels = ~exp(.x)) +  # Exponentiates labels while keeping log scale for plotting
    scale_y_continuous(labels = function(x) round(exp(x), 2)) +
    labs(y = paste(var_name, "(log scale)"), x = "") +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  
  # Save the plot as an image
  plot_filename <- paste0(folder.output, var_name, "_2010tracts_plot.png")
  ggsave(plot_filename, raincloud_plot, width = 6, height = 4, dpi = 300)
  Sys.sleep(10) 
  # Add content to the Word document
  doc <- doc %>%
    body_add_par(var_name, style = "heading 1") %>% # <-- Makes it appear in the TOC
    body_add_par(paste("Number of Available Observations:", summary_table$N_Available), style = "Normal") %>%
    body_add_par(paste("Number of Missing Observations:", summary_table$N_Missing), style = "Normal") %>%
    body_add_par(paste("MCL (μg/L):", MCL), style = "Normal") %>%
    body_add_par(paste("MRL (μg/L):", MRL), style = "Normal") %>%
    body_add_flextable(flextable(summary_table) %>% align(align = "left", part = "all")) %>%
    body_add_par("")  %>%
    body_add_img(src = plot_filename, width = 6, height = 4)%>%  
    body_add_break()  # <--- Inserts a page break after each variable
}


# Save the final Word document
print(doc, target = "/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/nw_tracts2010_EDA_5June2025.docx")


## 2C. QC maps  ----
p<-st_read("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/NHGIS Census files/TIGER shapefiles/Census tracts/nhgis0004_shapefile_tl2010_us_tract_2010/US_tract_2010.shp")
tracts_geom = st_make_valid(p)
colnames(tracts_geom)[colnames(tracts_geom) == "GEOID10"] ="geoid_2010_tract"


tracts_geom$geoid_2010_tract<-as.factor(tracts_geom$geoid_2010_tract);tracts_geom$geoid_2010_tract<-str_pad(tracts_geom$geoid_2010_tract, width=11, pad="0")
tract2010$geoid_2010_tract<-as.factor(tract2010$geoid_2010_tract);tract2010$geoid_2010_tract<-str_pad(tract2010$geoid_2010_tract, width=11, pad="0")


tracts_geom<-merge(tracts_geom,tract2010,by="geoid_2010_tract",all.x=T)
tracts_geom<-tracts_geom%>%
  tigris::shift_geometry(preserve_area = FALSE, position="below") 


### 1. Arsenic:
# Variables to map
arsenic_vars <- c("as_avg20062008_p","as_avg20052007_p","as_avg20082010_p","as_avg20112013_p", "as_avg20142016_p","as_avg20172019_p" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the arsenic variables
for (i in seq_along(arsenic_vars)) {
  
  var_name <- arsenic_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 2)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 2 & tracts_geom[[var_name]] <= 5)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 5 & tracts_geom[[var_name]] <= 8)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 8 & tracts_geom[[var_name]] <= 10)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 10)] <- 6
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Arsenic (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels = c("N/A", "≤ 1", ">1-2", ">2-5", ">5-8", ">8-10", ">10 (MCL)")) +
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    # geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  ##    ggtitle(paste("Panel", LETTERS[i])) +  # Assigns titles A, B, C dynamically
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 2. Fluoride:
# Variables to map
fluoride_vars <- c("fl_avg20062008_p","fl_avg20052007_p","fl_avg20082010_p","fl_avg20112013_p", "fl_avg20142016_p","fl_avg20172019_p" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the fluoride variables
for (i in seq_along(fluoride_vars)) {
  
  var_name <- fluoride_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 100)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 100 & tracts_geom[[var_name]] <= 700)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 700 & tracts_geom[[var_name]] <= 1500)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1500& tracts_geom[[var_name]] <= 4000)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 4000)] <- 6
  
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Fluoride (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤1", ">1-100", ">100-700",">700-1,500",">1,500-4,000",">4,000 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    # geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 3. Nitrate/nitrite:
# Variables to map
nitrate_vars <- c("nitrate_20062008_summed_p","nitrate_20052007_summed_p","nitrate_20082010_summed_p","nitrate_20112013_summed_p", "nitrate_20142016_summed_p","nitrate_20172019_summed_p" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the nitrate variables
for (i in seq_along(nitrate_vars)) {
  
  var_name <- nitrate_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 500)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 500 & tracts_geom[[var_name]] <= 5000)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 5000 & tracts_geom[[var_name]] <= 7500)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 7500 & tracts_geom[[var_name]] <= 10000)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 10000)] <- 6
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Nitrate/nitrite (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤1", ">1-500", ">500-5000",">5000-7,500",">7,500-10,000",">10,000"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 3. Uranium
# Variables to map
uranium_vars <- c("u_avg20002011_p","u_avg20002007_p","u_avg20082016_p")
years <- c("2000-2011","2000-2007","2008-20116")
# Loop through the uranium variables
for (i in seq_along(uranium_vars)) {
  
  var_name <- uranium_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 5)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 5 & tracts_geom[[var_name]] <= 10)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 10 & tracts_geom[[var_name]] <= 15)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 15& tracts_geom[[var_name]] <= 30)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 30)] <- 6
  
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Uranium (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-5", ">5-10",">10-15",">15-30",">30 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    # geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}


### 4. TTHM, multi-yearly averages
# Variables to map
tthm_vars <- c("tthm_avg20062008_p","tthm_avg20052007_p","tthm_avg20082010_p","tthm_avg20112013_p", "tthm_avg20142016_p","tthm_avg20172019_p" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the tthm variables
for (i in seq_along(tthm_vars)) {
  
  var_name <- tthm_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 10)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 10 & tracts_geom[[var_name]] <= 30)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 30 & tracts_geom[[var_name]] <= 60)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 60& tracts_geom[[var_name]] <= 80)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 80)] <- 6
  
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Trihalomethanes (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-10", ">10-30",">30-60",">60-80",">80 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 5. TTHM, yearly
# Variables to map
tthm_vars <- c("tthm_avg2006_p","tthm_avg2007_p","tthm_avg2008_p","tthm_avg2009_p", "tthm_avg2010_p","tthm_avg2011_p",
               "tthm_avg2012_p","tthm_avg2013_p","tthm_avg2014_p","tthm_avg2015_p","tthm_avg2016_p","tthm_avg2017_p",
               "tthm_avg2018_p","tthm_avg2019_p")
years <- c("2006","2007","2008", "2009", "2010", "2011", "2012", "2013", "2014", "2015", "2016", "2017", "2018", "2019")
# Loop through the tthm variables
for (i in seq_along(tthm_vars)) {
  
  var_name <- tthm_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 10)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 10 & tracts_geom[[var_name]] <= 30)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 30 & tracts_geom[[var_name]] <= 60)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 60& tracts_geom[[var_name]] <= 80)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 80)] <- 6
  
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Trihalomethanes (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-10", ">10-30",">30-60",">60-80",">80 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}


### 6. HAA5, multi-yearly averages
# Variables to map
haa5_vars <- c("haa5_avg20062008_p","haa5_avg20052007_p","haa5_avg20082010_p","haa5_avg20112013_p", "haa5_avg20142016_p","haa5_avg20172019_p" )
years <- c("2006-2008","2005-2007","2008-2010", "2011-2013", "2014-2016", "2017-2019")
# Loop through the tthm variables
for (i in seq_along(haa5_vars)) {
  
  var_name <- haa5_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 5)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 5 & tracts_geom[[var_name]] <= 15)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 15 & tracts_geom[[var_name]] <= 30)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 30& tracts_geom[[var_name]] <= 60)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 60)] <- 6
  
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Haloacetic acids (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-5", ">5-15",">15-30",">30-60",">60 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}




### 7. HAA5, yearly
# Variables to map
haa5_vars <- c("haa5_avg2006_p","haa5_avg2007_p","haa5_avg2008_p","haa5_avg2009_p", "haa5_avg2010_p","haa5_avg2011_p",
               "haa5_avg2012_p","haa5_avg2013_p","haa5_avg2014_p","haa5_avg2015_p","haa5_avg2016_p","haa5_avg2017_p",
               "haa5_avg2018_p","haa5_avg2019_p")
years <- c("2006","2007","2008", "2009", "2010", "2011", "2012", "2013", "2014", "2015", "2016", "2017", "2018", "2019")
# Loop through the tthm variables
for (i in seq_along(haa5_vars)) {
  
  var_name <- haa5_vars[i]
  year_label <- years[i]
  cat_var <- paste0("cat_as_", gsub("[^0-9]", "", var_name))  # Create category column name
  
  # Create categories
  tracts_geom[[cat_var]] <- NA
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] <= 1)] <- 1
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 1 & tracts_geom[[var_name]] <= 5)] <- 2
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 5 & tracts_geom[[var_name]] <= 15)] <- 3
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 15 & tracts_geom[[var_name]] <= 30)] <- 4
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 30& tracts_geom[[var_name]] <= 60)] <- 5
  tracts_geom[[cat_var]][which(tracts_geom[[var_name]] > 60)] <- 6
  
  
  # Replace NAs with 0
  tracts_geom[[cat_var]][which(is.na(tracts_geom[[cat_var]]))] <- 0
  
  # Generate the map
  maplot <- ggplot() + 
    geom_sf(data = tracts_geom, linewidth=0, aes(fill = as.factor(tracts_geom[[cat_var]]))) +
    scale_fill_manual(values = mypal2, 
                      name = paste0("Haloacetic acids (μg/L)\n", year_label),
                      breaks = c(0,1,2,3,4,5,6),
                      labels=c("N/A", "≤ 1", ">1-5", ">5-15",">15-30",">30-60",">60 (MCL)"))+
    geom_sf(data = state_outline3[which(state_outline3$NAME != "Puerto Rico"),], aes(), colour = "black", fill = NA) +
    #  geom_sf(data = state_outline3[which(state_outline3$NAME %in% c("Michigan", "New Mexico", "Georgia")),], 
    #          aes(), colour = "black", linewidth = 1.2, linetype = "dashed", fill = NA) +    # Bolder, dashed outlines
    theme_bw() +
    map_theme+
    coord_sf(crs = 5070, expand = FALSE, 
             xlim = c(contig_bbox["xmin"]-1000000, contig_bbox["xmax"]), 
             ylim = c(contig_bbox["ymin"], contig_bbox["ymax"]+2000000)) 
  
  # Save the plot
  output_file <- paste0("/Users/annenigra/Dropbox/Water EPI Lab Data/By project or cohort/DP5 ECHO 2024/Codebooks and README/June 2025 Archive/eda_rainclouds_June2025/tracts2010_", var_name, "_5June2025.pdf")
  CairoPDF(file = output_file, 30, 30)
  print(maplot)
  dev.off()
}


### end
















