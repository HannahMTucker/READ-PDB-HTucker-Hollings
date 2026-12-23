library(tidyverse)
# install.packages("DataExplorer")
library(DataExplorer)
# install.packages("sf")
library(sf)
#install.packages("coin")
#library(coin)

#' @title strata_resample
#' @description Combine NEFSC bottom trawl survey strata based on strata_group and implement resampling to simulate alternative stratifications.
#'
#' @param data A string, the file path to the .csv file of input survey tow data for a single species to be re-sampled, no default.
#' @param strata_group A list containing named vectors of strata to be grouped or "hague_line" which implements different rules to restratify relative to the hague line, no default. 
#' @param number_tows The total number of tows you want to resample for each strata_group, or a string "max" to return all original tows (no resampling) with strata_group definitions implemented for downstream index calculations. No default.
#' @param resample_type A string, if "random" (default) then number_tows all resampled with replacement, if "spatial_random" then one tow sampled for each original strata (if number_tows > number of original strata) to ensure some spatial balance and remaining tows are resampled with replacement. If strata_group == "hague_line" only "random" option is available for this argument.
#' 
#' @return A data.frame of survey data with resampling applied to each strata_group and all tows returned for strata not in a strata_group
#' 
#' @examples
#' # Return all original tows but implement strata_group definitions for downstream index calculations
#'   strata_resample(data = here::here("data/survey_winter_flounder.csv"),
#'                    strata_group = list("646566" = c(3640, 3650, 3660),
#'                                          "596061" = c(3590, 3600, 3610)),
#'                     number_tows = "max")
#'  # New strata definition for hague line
#'  strata_resample(data = here::here("data/survey_plaice.csv"),
#'                  strata_group = "hague_line",
#'                  number_tows = 4)                  
#' 
#' # Combine existing strata and resample, ensuring at least one tow in each original strata to account for some spatial balance in tow location 
#' strata_resample(data = here::here("data/survey_winter_flounder.csv"),
#'                 strata_group = list("646566" = c(3640, 3650, 3660), # 64 not in plaice footprint so using plaice to test will result in 1 less sample than number_tows
#'                                     "596061" = c(3590, 3600, 3610)),
#'                 resample_type = "spatial_random", # ensure at least one tow per original strata
#'                 number_tows = 3)

strata_resample <- function(data, strata_group, number_tows){
  
  #load in all survey data
  survey_data <- read.csv(data) %>% 
    ungroup() %>%
  mutate(rownumber = seq.int(nrow(.))) # Number rows to aid in resampling

  # Storage
  group_resample <- NULL
  
  # Set up strata groups for hague_line option that redraws stratification
  if(strata_group == "hague_line"){
    strata_areas <- read.csv(file = here::here("data/strata_areas.csv")) %>% select(-"X")
    
    hague_survey_data <- survey_data %>%
      mutate(oldSTRATUM = STRATUM,
             STRATUM = case_when(STRATUM == 1220 & AREA %in% c(551, 552, 464) ~ "17182122E", # Define new strata east of hague line
                                 STRATUM == 1210 & AREA %in% c(551, 552, 464) ~ "17182122E",
                                 STRATUM == 1180 & AREA %in% c(551, 552, 464) ~ "17182122E",
                                 STRATUM == 1170 & AREA %in% c(551, 552, 464) ~ "17182122E",
                                 STRATUM == 1220 & !(AREA %in% c(551, 552, 464)) ~ "2122_West", # Define new strata west of hague line in north
                                 STRATUM == 1210 & !(AREA %in% c(551, 552, 464)) ~ "2122_West",
                                 STRATUM == 1140  ~ "14151718W", # Define new strata west of hague line in west
                                 STRATUM == 1150  ~ "14151718W",
                                 STRATUM == 1170 & !(AREA %in% c(551, 552, 464)) ~ "14151718W",
                                 STRATUM == 1180 & !(AREA %in% c(551, 552, 464)) ~ "14151718W",
                                 STRATUM == 1160 & !(AREA %in% c(551, 552, 464)) ~ "16_East", # Divide strata 16 by hague line
                                 STRATUM == 1160 & (AREA %in% c(551, 552, 464)) ~ "16_West",
                                 .default = paste0("0",STRATUM))) %>%
      left_join(., strata_areas) # Adds Hague line strata areas, original strata areas already available in survey_data
      
    original_strata_group <- "hague_line" # Retain to govern resampling behavior
    # Redefine strata_groups for resampling loop (contributing strata ONLY required to filter tows that are not subject to resampling for this option, for other options this info is used to calculate new strata area for each strata_group)
    strata_group = list("17182122E" = c(1170, 1180, 1210, 1220), 
                        "2122_West" = c(1210, 1220), 
                        "14151718W" = c(1140, 1150, 1170, 1180), 
                        "16_East" = c(1160), 
                        "16_West" = c(1160))
    
  } # End setup for Hague line option
  
  # Loop over new survey strata_group ("super strata")
  for(igroup in 1:length(strata_group)){
    if(strata_group == "hague_line"){
      group_data <- hague_survey_data %>% filter(STRATUM %in% strata_group[igroup]) 
      
    } else { # Set up groups for other stratification combinations
      # Calculate new stratum area for group
      new_stratum_area <- survey_data %>% filter(STRATUM %in% strata_group[igroup][[1]]) %>% 
        group_by(PURPOSE_CODE, STRATUM) %>% 
        filter(STRATUM_AREA == max(STRATUM_AREA)) %>% # Assume the grouped strata (super strata) covers the whole combined footprint in all years (if 1 original strata not sampled for a given year that area isn't removed from the index calculations and the mean from tows in other strata in the group is applied to the unsampled area of the group)
        select(STRATUM_AREA) %>% distinct() %>% 
        group_by(PURPOSE_CODE) %>%
        dplyr::reframe(STRATUM = as.numeric(names(strata_group[igroup])), # Assign new stratum area to new STRATUM definition
                       STRATUM_AREA = sum(STRATUM_AREA)) # Sum area across strata in the group
      
      # Subset and relabel tows for strata group to resample
      group_data <- survey_data %>% 
        filter(STRATUM %in% strata_group[igroup][[1]]) %>% # Pick strata group data
        mutate(oldSTRATUM = STRATUM, # Archive original stratum because need to ensure 1 sample from each
               STRATUM = new_stratum_area$STRATUM, # Populate new stratum name
               STRATUM_AREA = new_stratum_area$STRATUM_AREA) # Re-assign STRATUM name and STRATUM_AREA to match new custom group
        # group_by(PURPOSE_CODE, YEAR, SEASON, STRATUM) 
    }
    
    
    # If number_tows == "max", no resampling occurs (all data used) but STRATUM and STRATUM_AREA are relabeled with specified strata_group definitions
    if(number_tows == "max"){
      group_resample <- rbind(group_resample, group_data) # No resampling, return all available tows 
      
    } else { # Resample
      if(resample_type == "random" | original_strata_group == "hague_line" ){ # Hague_line option doesn't require that resampling have one tow per original stratum since some post-stratified original strata are small and the design did not ensure sampling in all substrata
        group_resample <- group_data %>% 
          group_by(PURPOSE_CODE, YEAR, SEASON, STRATUM) %>% # Pull all samples from new STRATUM group definition
          sample_n(size = number_tows, replace = TRUE) %>% 
          rbind(group_resample, .) # Append to resampled data
        
      } else if(resample_type == "spatial_random" & number_tows < length(strata_group[igroup][[1]])){ 
      # If resampling fewer tows than original strata in a strata_group make sure they come from different strata
        group_resample <- group_data %>% 
          group_by(PURPOSE_CODE, YEAR, SEASON, oldSTRATUM) %>% 
          sample_n(size = 1, replace = TRUE) %>% # select 1 tow per strata = subsample
          group_by(PURPOSE_CODE, YEAR, SEASON) %>%
          sample_n(size = number_tows, replace=TRUE) %>% # pick number_tows samples from subsample
          rbind(group_resample, .) # Append to resampled data   
        
      } else { # resample_type == "spatial_random & number_tows >= length(strata_group[igroup][[1]])
      # when number_tows >= length(strata[igroup][[1]]) first draw one sample from each strata to enforce some spatial balance ()
      group_resample <- group_data %>% 
        group_by(PURPOSE_CODE, YEAR, SEASON, oldSTRATUM) %>% 
        sample_n(size = 1, replace = TRUE) %>%
        rbind(group_resample, .) # Append to resampled data
        
      # Then pull remaining resamples from any strata
      remaining_tows <- (number_tows - length(strata_group[igroup][[1]])) # Required to ensure correct number of resamples occur if only 1 tow in source data frame (doing calculation within sample_n argument didn't work for only this one scenario)
        group_resample <- group_data %>% 
          group_by(PURPOSE_CODE, YEAR, SEASON, STRATUM) %>% # Pull remaining samples from new STRATUM group definition
          sample_n(size = remaining_tows, replace = TRUE) %>% # -length(strata_group[igroup][[1]]) since sample at least once from each stratum
          rbind(group_resample, .) # Append to resampled data
      } # End if statement determining how resampling occurs
    } # End if statement to conduct resampling
    
  } # End loop over strata_group
  
  
  # !!! remove resampling section since looped over above
  # #assigning a single strata to resample 
  # single_strata <- survey_data %>%
  #   #mutate(group = "YEAR", sub_group = "SEASON") %>% # !!! this adds 2 new columns that are the same string for all rows
  #   filter(STRATUM == strata_number) 
  # 
  # ############resampling tows to calculate the abundance weight for different tow selections
  # 
  # 
  #   resampled_rows <- single_strata %>%
  #     #filter(group == "YEAR" & sub_group == "SEASON") %>% # !!! This appears to do nothing since group and sub_group do not vary across rows
  #     sample_n(size = number_tows, replace = TRUE) # !!! This works because single_strata is grouped by PURPOSE_CODE, YEAR, SEASON, and STRATUM
    
  # #!!! need to revisit this, 
  # #!!! add additional step so full data frame returned with resampled data included, rather than returning only resampled data and requiring this external step
  # # remove oldSTRATUM tows and add group_resample tows for new STRATUM groups
  # resampled_rows <- survey_data %>%
  #   filter(!(rownumber %in% group_resample$rownumber)) %>% # Remove rows that were resampled
  #   filter(!(STRATUM %in% unlist(strata_group))) %>% # Remove rows containing old, ungrouped survey STRATUM
  #   mutate(oldSTRATUM = STRATUM) %>% # Ensure same number of columns, will match STRATUM for strata that were not part of resampled groups
  #   rbind(., group_resample) # Append resampled data for grouped STRATUM (super strata), but need to remove oldSTRATUM column
  # 
  updated_tows <- survey_data %>% 
    filter(!(STRATUM %in% unlist(strata_group))) %>% # Pull tows in strata that were not combined and resampled
    mutate(oldSTRATUM = STRATUM) %>% # Ensure columns match resampled columns
    rbind(., group_resample) # Append to resampled strata
  
  
  # Return
  return(updated_tows)
 
  
} #END OF FUNCTION
