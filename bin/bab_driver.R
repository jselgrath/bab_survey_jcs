# Equity in Ocean Access (Benefits and Barriers (bab))
# Jennifer Selgrath 
# California Marine Sanctuary Foundation/ CINMS

# goal: driver file for code to analyze surveys about ocean access done in 2024 and 2025

# ----------------------------------------------------------
# load libraries ######-------------------------------------
library(tidyverse)
library(ggplot2)
library(stringr)
library(dplyr)
library(tidyr)
library(likert) 

# --------------------------------------------------------------------------
# load data -----------------------------------------------------------
rm(list = ls(all = TRUE))

# setwd("C:/Users/jennifer.selgrath/Documents/research/r_projects/bab_survey_jcs")
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/bab_survey_jcs")

# -------------------------
# supporting codes -----

# pull california coastal counties
source("./bin/ca_coastal_counties.R")
# input:        ./gis_data/zip_codes_ca/california_zip_codes4.shp
#               ./gis_data/coastal_zone_polygon/coastal_zone_polygon.shp
#               G:/My Drive/research/gis/ca_bounadries_waters/Coastline_CA.shp
#               ./gis_data/zip_coastal/zip_coastal_1mile.shp
# output:       ./gis_results/zip_coastal_no_sf_bay.shp
#               ./doc/zip_coastal_1mile.csv

# ------------------------------
# undergrad project 1: cleaned comments - q32, q50 in two phases of data collection
# ------------------------------
# pull comments for analysis
# done to allow CSUSM students to clean comment data
# ------------------------------
# source("./bin/bab_pull_comments_q32.R")
# input:  ./data/Merged_Cleaned_QC_Final_5.8.2026.csv
# output: ./results/q32_mec_survey_2024_comments_online2.csv # repeated for each survey version

# convert cleaned comment files to .csv
# source("./bin/bab_comments_cleaned_xlsx_to_csv.R") # good but overwrites files (there is a backup)
# input:        folder_path <- "./data/comments/"
# output:       ./data/comments/ # for list of .csv files with comments > have been manually cleaned - do not overwrite! (I think they were overwritten - use backup)

# merge comments with full dataset
# source("./bin/bab_comments_cleaned_joining_coded.R")
# input:        folder_path <- "./data/comments/" . csv files
# output:       ./results/q_comments_cleaned.csv"


# ------------------------------
# general gis processing ----
# ------------------------------
# create ca outline, high res ca coastline (line only), and process cdfw regions to have less data and remove marine region (only places where people live)
source("./bin/gis_update_ca_files.R")
# input:        ./gis_data/coastline_west_cusp_20260518/coastline_west_cusp.shp
#               ./gis_data/zip_codes_ca/california_zip_codes4.shp
#               ./gis_data/cdfw_regions/cdfw_regions.shp
#               ./gis_data/ca_counties/ca_counties.shp
# output:       ./gis_results/california.gpkg",  layer = "cdfw_regions2 and .shp
#               ./gis_results/california.gpkg",  layer = "ca_outline and .shp
#               ./gis_results/california.gpkg",  layer = "ca_coast_line  and .shp
#               ./gis_results/california.gpkg",  layer = "ca_counties2 and .shp

# maps of california - outline, fill
source("./bin/bab_map_ca_outline.R")
# input:       ./gis_results/ca_outline.gpkg
# output:      ./doc/ca_filled_white.png #grey, etc
#              ./doc/ca_outline_white.png

# create weighting variable
source("./bin/gis_update_weighting.R")
# input:        ./gis_results/california.gpkg",  layer = "cdfw_regions2 and .shp
#               ./gis_results/california.gpkg",  layer = "ca_outline and .shp
#               ./gis_results/california.gpkg",  layer = "ca_counties2 and .shp
# output:       ./gis_results/california.gpkg",  layer = "weighting" 

# create weighting map
source("./bin/bab_map_weighting.R")
# input:       ./gis_results/california.gpkg",  layer = "weighting" 
# output:       ./doc/bab_map_weighting.png


# ------------------------------
# data cleaning ----
# ------------------------------
# import joined and cleaned data from qualitrics (california respondents only)
# remove people who took survey 2x using email and 3 duplicate entry paper surveys
# fixed misc zip codes
# add cdfw regions and coastal county variable
source("./bin/bab_clean_data1.R")
# input:        ./data/Merged_Cleaned_QC_Final_5.8.2026.csv
# output:       ./results/data_questions.csv
# output:       ./results/data_long1.csv

# clean race categories - currently keeps north african separately, but has code to merge with white
source("./bin/bab_clean_data2_race_q24.R")
# input:       ./results/data_long1.csv
# output:      ./results/data_long2.csv

# clean gender
source("./bin/bab_clean_data3_gender_q25.R") 
# input:       ./results/data_long2.csv
# output:      ./results/data_long3.csv

# clean activity categories - all and most important
source("./bin/bab_clean_data4_activities1.R") 
# input:       ./results/data_long3.csv
# output:      ./results/data_long4.csv

# pull activities and dogs from comments, translate comments
source("./bin/bab_clean_data5_activities2.R") 
# input:       ./results/data_long4.csv
# output:      ./results/data_long5.csv

# clean other activity text and make activity columns for some variables (e.g., consumptive/non-consumptive; dog walking), also bring write in most important activities into that column
# formerly used manual cleaned data: #              ./results/q32_bab_comments_cleaned.csv  # comments - for activities and dogs
source("./bin/bab_clean_data6_activities3.R")
# input:       ./results/data_long5.csv
# output:      ./results/data_long6.csv

# clean education
source("./bin/bab_clean_data7_education.R") 
# input:       ./results/data_long6.csv
# output:      ./results/data_long7.csv


# clean county names for maps and q3 ----------------
source("./bin/bab_clean_data8_counties.R")
# input:       ./results/data_long7.csv
# output:      ./results/data_long8.csv


# q3 maps - transform pixel coordinates to lat long
source("./bin/bab_clean_data9_q3_maps2_georeferencing.R")
# input:      ./data/bab_q3_map_calculations_20260227.csv # alamdea is missing from calculation,but no alameda maps from survey
#             ./results/data_long8.csv 
# output:     ./results/data_long9.csv
#             ./results/q3_coordinates_all.csv
#             ./gis/q3_coordinates.gdb  layer = "beach_access"  - took out shapefile due to column name issues, but can put back


# make column for influencer fishing responses
source("./bin/bab_clean_data10_fishing_influencer.R")
# input:       ./results/data_long9.csv
# output:      ./results/data_long10.csv
#              ./results/data_long10_all_influencer_var.csv # retains all influencer variables (including influencer_most_b,influencer_most_b2,influencer_any_b2)
#              ./doc/fishing_influencer_summary.csv

# clean tribal names ------------------------------
source("./bin/bab_clean_data11_clean_tribal_names.R")
# input:       ./results/data_long10.csv
# output:      ./results/data_long11.csv

#create variables for focal county
source("./bin/bab_clean_data12_focal_county.R")
# input:       ./results/data_long11.csv
# output:      ./results/data_long12.csv



# reduce redundant columns and rearrange, remove question time stamps ------------------------------
source("./bin/bab_clean_data13_reduce_columns.R")
# input:       ./results/data_long12.csv
# output:      ./results/data_long13.csv

# address influencer bias in sample ------
# because significant influence on activity based on all data sets (whole state, coastal counties, focal counties), evaluated three options (removing entirely, downweighting, or subsampling - decided to use subsampling)
source("./bin/bab_clean_data14_influencer_subsample.R")
# input:       ./results/data_long13.csv
# output:      ./results/data_long14.csv

# create nature activity variable ---------
source("./bin/bab_clean_data15_nature interaction.R")
# input:       ./results/data_long14.csv
# output:      ./results/data_long15.csv

# adding misc variables - age brackets,
source("./bin/bab_clean_data16_misc_variables.R")
# input:       ./results/data_long15.csv
# output:      ./results/data_long16.csv


# -------------------------------------------------------------------------------------
# MAKE CLEANED DATA TO FINAL DATA FOR ANALYSIS  --------
# -------------------------------------------------------------------------------------
# make a final version of cleaned data to input to other analyses
# using this so if I add other cleaning the other code is stable
source("./bin/bab_clean_data99_final_for_analysis.R")
# input:       ./results/data_long14.csv
# output:      ./results/data_final.csv

# weight data by age, race, gender ----------
source("./bin/bab_clean_data99_weight.R")
# input:        ./results/data_final.csv
# output:       ./results/data_final_weighted.csv
#               ./results/data_final_weighted_coastal.csv   # coastal counties
#               ./results/data_final_weighted_focal.csv     # focal counties

# -------------------------------------------------------------------------------------
# SAMPLE MAPS  --------
## STILL TROUBLESHOOTING MAPS##
# -------------------------------------------------------------------------------------
# Us states --------------                -- full dataset --
# Should check this with actual text in columns
source("./bin/bab_map_zip_us.R")
# input:       ./data/Merged_and_Cleaned_10_2_2026.csv # has non-CA responses
# output:      ./doc/bab_map_us_states.png


# international ---------------           -- full dataset --
source("./bin/bab_map_world.R")
# input:       ./data/Merged_and_Cleaned_10_2_2026.csv # has non-CA responses
# output:      ./doc/bab_map_us_world.png


# california by zip codes ----------      --Sample used for analysis, not full dataset --
source("./bin/bab_map_zip_ca.R")
# input:       ./results/data_long11.csv
#              ./gis_data/zip_codes_ca/california_zip_codes4.shp
#              ./gis_data/mpa_ca_state_124/ca_state_mpas_124.shp
#              ./gis_data/national_marine_sanctuaries_2025/national_marine_sanctuaries.shp
#              "./gis_results/california.gpkg",  layer = "ca_counties2"
# output:      ./doc/bab_map_zip_codes_ca.png
         




# -------------------------------------------------------------------------------------
# ACCESS MAPS  --------
# -------------------------------------------------------------------------------------
# map of access points used by respondents  -------------
# q3 maps - delete points >5km from coast and snap points <10km from coast to coast. for land points only.
source("./bin/bab_q3_maps_snap_to_coast.R")
# input:      ./gis/q3_coordinates.shp
#             ./gis/q3_coordinates.gdb  layer = "beach_access"    
# output:     ./gis/q3_coordinates_2.shp 
#             ./gis/q3_coordinates.gdb  layer = "beach_access_2"


# q3 maps - delete points >5km from coast and snap points <10km from coast to coast. for ocean and land points,
source("./bin/bab_q3_maps_snap_to_coast2.R")
# input:      ./gis_data/coastline_ca/Coastline_CA.shp
#             ./gis/q3_coordinates.gdb  layer = "beach_access"    
# output:     ./gis/q3_coordinates_4.shp 
#             ./gis/q3_coordinates.gdb  layer = "beach_access_3"

# -----------------------------------------------
# compare race classifications --------
# -----------------------------------------------
# graphs to test out methods
source("./bin/bab_graph_race_options.R")
# input:       ./results/data_final_weighted_focal.csv
# output:      ./doc/bab_graph_race_comparison1_focal_weighted.png  
#              ./doc/bab_graph_race_comparison2_focal_raw.png 
#              ./doc/bab_graph_race_indigenous_first_focal_raw.png

# -------------------------------------------------------------------------------------
# activity questions --------
# -------------------------------------------------------------------------------------

# graphs to test out methods
source("./bin/bab_graph_activity.R") #bab_q_activities
# input:       ./results/data_final_weighted_focal.csv
# output:      ./doc/bab_activity_focal.png   
#              ./doc/bab_activity_wide_focal.png   

# graphs for activities by raw or weighted and all three datasets (statewide, coastal, focal) by consumptive/non-consumptive and nature/general
source("./bin/bab_graph_activity2.R")
# input:       ./results/data_final_weighted_focal.csv
#              ./results/data_final_weighted_coastal.csv
#              ./results/data_final_weighted.csv # whole state
# output:      ./doc/bab_activities_most/all_statewide/coastal/focal_raw/weighted.png


# activity graphs comparing influencer and non-influencer period
# here using raw or weighted, but always subsampled data 
source("./bin/bab_graph_activity3.R")
# input:       ./results/data_final_weighted_focal.csv
#              ./results/data_final_weighted_coastal.csv
#              ./results/data_final_weighted.csv # whole state
# output:      ./doc/bab_activities_most/all_influencer_statewide/coastal/focal_raw/weighted.png

# graph activity by mentorship and time
source("./bin/bab_graph_activity_mentor_time.R")
# input:       ./results/data_final_weighted_focal.csv
# output:      ./doc/bab_activity_mentor_wide_focal_n_interaction.png
#              ./doc/bab_activity_time_wide_focal_n_interaction.png

# -------------------------------------------------------------------
# MPA AWARENESS ------------------
source("./bin/bab_q_mpa_nms.R")
# input:       ./results/data_final_weighted_focal.csv
# output:      ./doc/bab_graph_mpa_focal_weighted.png
#              ./doc/bab_graph_nms_focal_weighted.png
#              ./doc/bab_graph_mpa_purpose_focal_weighted.png
#              ./doc/bab_graph_mpa_science_focal_weighted.png


source("./bin/q_management_priorities.R")#  "./bin/taylor_08.20.2025_demographic&UserData.R")
# input:   
#              
# output:   
#  


# travel time ----------------
source("./bin/bab_graph_travel_time.R")
# input:   
#              
# output:   
#  

# travel time and visit freq from zip population weighted centroid ----------------
source("./bin/bab_graph_travel_time.R")
# input:   
#              
# output:   
#  

source("./bin/bab_graph_travel_time2.R")
# input:   
#              
# output:       ./doc/bab_graph_dist_freq.png
#               ./doc/fig_dist_freq_density_log.png
#               ./doc/fig_dist_freq_sample_sz.png
#               ./doc/bab_graph_travel_freq_cart.png
#               ./doc/fig_dist_freq_density.png
#               ./doc/bab_freq_vs_dist_piecewise.png





source("./bin/bab_q_activity_q4_q5_race.R")
# input:       ./results/data_long9.csv
# output:      ./results/data_long9_race.csv
#              ./doc/QImportant_Activities_Most2_activity_race_pct_influencer_vs_noinfluencer.png
#              ./doc/QImportant_Activities_Most2_activity_race_count_alldata.png
#              ./doc/QImportant_Activities_Most2_activity_race_count_noinfluencer.png
#              ./doc/QImportant_Activities_Most2_activity_race_p_within_activity.png
#              ./doc/QImportant_Activities_Most2_activity_race_p_within_race.png
#              ./doc/QImportant_Activities_Most2_activity_race_difference.png



# -------------------------------------------------------------------------------------
# influencer exploring ---------------
# -------------------------------------------------------------------------------------

# chart relative influence of influencer vs other online responses - all data
# source("./bin/bab_fishing_most_table_all2.R")
# input:       ./results/data_long8_all_influencer_var.csv
# output:      ./doc/activity_fishing_any_monthly_all.csv
#              ./doc/activity_fishing_any_summaries_all.csv
#              ./doc/activity_fishing_most_monthly_all.csv
#              ./doc/activity_fishing_most_summaries_all.csv

# chart relative influence of influencer vs other online responses - online data only
source("./bin/bab_fishing_most_table_online.R")
# input:       ./results/data_long8_all_influencer_var.csv
# output:      ./doc/activity_online_fishing_most_monthly.csv
#              ./doc/activity_online_fishing_most_summaries.csv
#              ./doc/activity_online_fishing_any_monthly.csv
#              ./doc/activity_online_fishing_any_summaries.csv

# graph effect of influencer on total data and data by month
# source("./bin/bab_fishing_influencer_graph.R")
# input:       ./doc/activity_fishing_any_monthly_all.csv
#              ./doc/activity_fishing_any_summaries_all.csv
#              ./doc/activity_fishing_most_monthly_all.csv
#              ./doc/activity_fishing_most_summaries_all.csv
#              ./doc/activity_online_fishing_most_monthly.csv
#              ./doc/activity_online_fishing_most_summaries.csv
#              ./doc/activity_online_fishing_any_monthly.csv
#              ./doc/activity_online_fishing_any_summaries.csv
# output:      ./doc/influencer_pct.png
#              ./doc/influencer_pctP_time.png

# graph effect of influencer on total data and data by month
source("./bin/bab_fishing_influencer_graph2.R")
# input:       ./results/data_long8_all_influencer_var.csv
# output:      ./doc/fishing_influencer_time.png


# -------------------------------------------------------------------------------------
# undergrad projects ----------------------
# -------------------------------------------------------------------------------------

# -----------------------------
# undergrad project 1: cleaned comments - q32, q50 in two phases of data collection - PART II
# ------------------------------
source("./bin/q_comment_sentiment.R") #Not done - versions for groups of words or single words and this may be partway between those
# input:    ./results/data_long9.csv 
# output:   ./doc/q_comment_sentiment_wc.png

# --------------------------------


# ------------------------------
# undergrad project 2:  location on the coastline where you spend the most time - q3
# student: emily lombardi, ucsb
# moved code source("./bin/bab_q3_maps2_georeferencing.R") earlier so that the final dataset included it.
# ------------------------------
# goal: pull map codes for each survey for figuring out conversions from pixel space to geographic space
# source("./bin/bab_q3_maps.R")
# input:      ./results/data_long8.csv # was data long 5 when version we used was made
# output:     ./doc/q3_bab_survey_2025_summary_report.csv
#             ./results/q3_bab_survey_2025_maps_hdn_georect.csv # for all survey versions

# # q3 maps - delete points >5km from coast and snap points <10km from coast to coast. for land points only.
# source("./bin/bab_q3_maps_snap_to_coast.R")
# # input:      ./gis/q3_coordinates.shp
# #             ./gis/q3_coordinates.gdb  layer = "beach_access"    
# # output:     ./gis/q3_coordinates_2.shp 
# #             ./gis/q3_coordinates.gdb  layer = "beach_access_2"
# 
# 
# # q3 maps - delete points >5km from coast and snap points <10km from coast to coast. for ocean and land points,
# source("./bin/bab_q3_maps_snap_to_coast2.R")
# # input:      ./gis_data/coastline_ca/Coastline_CA.shp
# #             ./gis/q3_coordinates.gdb  layer = "beach_access"    
# # output:     ./gis/q3_coordinates_4.shp 
# #             ./gis/q3_coordinates.gdb  layer = "beach_access_3"


# gis map: bab_q3_responses.aprx


# ------------------------------
# undergrad project 3: mapping zip codes where respondents live
# student: nadia garcia, csusm
# spring 2026
# ------------------------------
# bab_clean_subset_undergrad_projects.R

# zip codes
source("./bin/bab_respondents_by_zip.R")
# input:    ./results/data_long9.csv  
#             california_zip_codes3.shp
# output:   ./gis/bab_zip_sample_size.shp  
#           ./gis/bab_zip_sample_size.gdb", layer = "zip_sample_size"



# ------------------------------
# economic analysis
source("./bin/q_econ_subset.R")
# input:  ./results/data_long9.csv
# output: ./results/q_econ_subset.csv  
# ------------------------------

# -------------------------------------------------------------------------------------
# FOCUS GROUPS DATASETS  -----------------
# -------------------------------------------------------------------------------------
# subsets for specific focus groups ----------------
# also has code to pull emails for outreach in Humboldt and Del Norte counties
source("./bin/bab_fg_neighborhood_subsets.R")
# input:       ./data/bab_fg_zip_codes_ALL_ZIP_20260724.csv
#              ./results/data_long9.csv
# output:      ./results/data_long9_fg.csv
#              ./results/data_long9_fg.rds          # list file
#              ./results/data_long9_fg2.csv          # has all del norte and humboldt respondents



# barriers -----------------
source("./bin/bab_q13_barrier_1organize.R")
# input:       ./results/data_long9.csv
#              ./results/data_long9_fg.csv
#              ./results/data_long9_fg.rds
# output:      ./results/q13_barrier_long_fg.csv
#              ./results/q13_barrier_long.csv

source("./bin/bab_q13_barrier_2summarize.R")
# input:       ./results/q13_barrier_long_fg.csv
#              ./results/q13_barrier_long.csv            
# output:      ./doc/q_barrier_all_centered.png
#              ./doc/q_barrier_state_raw.png
#              ./doc/q_barrier_fg_raw_", tolower(group_name), "_disagreement.png"
#              ./doc/q_barrier_fg_raw_", tolower(group_name), "_disagreement.png"

source("./bin/q_barrier_entire_state.R")
# input:    ./results/q13_barrier_long.csv
#           ./results/q13_barrier_long_fg.csv
# output:   ./doc/q_barrier_california_centered_influencer.png
#           ./doc/q_barrier_california_centered_no_influencer.png   

# Summarizing q13 barrier question with Means and SEM
source("./bin/q_barrier_focus_group1.R") # work on labels
# input:    ./results/q13_barrier_long.csv
#           ./results/q13_barrier_long_fg.csv   
# output:   ./doc/q_barrier", file_suffix, "_mean_sem.png

# Summarizing q13 barrier question with Means and SEM and stats
source("./bin/q_barrier_focus_group.R") 
# input:    ./results/q13_barrier_long.csv
#           ./results/q13_barrier_long_fg.csv            
# output:   ./doc/q_barrier_fg_", file_suffix, "_deviation_with_stats.png
#              

source("./bin/q_barrier_county_cdfw_region.R")
# input:   
#              
# output:   
#              
source("./bin/q_barrier_county.R")
# input:   
#              
# output:   
#     

# used for tribal focus groups in san diego
source("./bin/q_barrier_race_sd.R")
# input: ./results/q13_barrier_long.csv

# used for african american focus groups in la
source("./bin/q_barrier_race_la.R")
# input: ./results/q13_barrier_long.csv

   

source("./bin/q_management_priorities_fg.R")# 

# input:   
#              
# output:   
#      

# ecosystem services - organizing
source("./bin/q_es_1organize.R")# 
# input:   
#              
# output:   
#      

# ecosystem services - summarizing - some graphs moved and not finished
source("./bin/q_es_2summarize.R") #work in progress
# input:   
#              
# output:   
#      

# ecosystem services - mean and SEM graphs
source("./bin/q_es_entire_state.R")
# input:   
#              
# output:   
#      

# ecosystem services - likert graphs - could use refining
source("./bin/q_es_entire_state2.R")
# input:   
#              
# output:   
#      

source("./bin/q_es_focus_group1.R")
# input:   
#              
# output:   
#      

# wellbeing --------------------
source("./bin/q_wb_1organize.R")
# input:   
#              
# output:   
#    

# input:   
#              
# output:   
#    

# input:   
#              
# output:   
#    

# input:   
#              
# output:   
#    

# input:   
#              
# output:   
#    




source("./bin/bab_q17_race2.R")
# input:       ./results/data_long5.csv
# output:      ./doc/q17_mpa_famil_race3.png

source("./bin/bab_q17_education2.R")
# input:       ./results/data_long5.csv
# output:      ./doc/q17_mpa_famil_education3.png

source("./bin/bab_q17_income2.R")
# input:       ./results/data_long5.csv
# output:      ./doc/q17_mpa_famil_income3.png

source("./bin/bab_q17_gender.R")
# input:       ./results/data_long5.csv
# output:      ./doc/q17_mpa_famil_gender3.png

source("./bin/bab_q17_activity.R")
# input:       ./results/data_long5.csv
# output:      ./doc/q17_mpa_famil_activity.png