# Add survey strata spatial area to tow-level data & restrict to data prior to 2023

library(tidyverse)

strata_areas <- read.csv(file = here::here("data/strata_areas.csv")) %>% select(-"X") %>% 
  mutate(STRATUM = substring(STRATUM, 2)) # Remove leading zero in stratum label since not included in stockEff tow-level data
# Area assigned differently for hague line option within strata_resample since that option draws new strata boundaries
# Other options use these areas and sum across new strata combinations

##### American plaice #####
survey_plaice <- read.csv(here::here("data/STOCKEFF_SV_172877_UNIT_NONE_survey_dist_map_fixed_12-17-2026.csv")) %>% # Downloaded directly from stockEff
  mutate(STRATUM = as.character(STRATUM)) %>%
  left_join(., strata_areas)

survey_plaice %>%
  filter(YEAR < 2023 & YEAR > 1979) %>% # Use years in assessment through 2022
  write.csv(file = here::here("data/survey_plaice.csv"))
  
##### Winter flounder #####
survey_winter <- read.csv(here::here("data/STOCKEFF_SV_172905_GOM_NONE_survey_dist_map_fixed_12-17-2026.csv")) %>% # Downloaded directly from stockEff
  mutate(STRATUM = as.character(STRATUM)) %>%
  left_join(., strata_areas)

survey_winter %>%
filter(YEAR < 2023 & YEAR > 1980) %>% # Use years in assessment through 2022
  write.csv(file = here::here("data/survey_winter_flounder.csv"))

##### GOM Yellowtail flounder #####
survey_YT <- read.csv(here::here("data/STOCKEFF_SV_172909_CCGOM_NONE_survey_dist_map_fixed_12-17-2026.csv")) %>% # Downloaded directly from stockEff
  mutate(STRATUM = as.character(STRATUM)) %>%
  left_join(., strata_areas)

survey_YT %>%
  filter(YEAR < 2023 & YEAR > 1984) %>% # Use years in assessment through 2022
  write.csv(file = here::here("data/survey_GOM_yellowtail_flounder.csv"))

##### GB Haddock #####
survey_haddock <- read.csv(here::here("data/STOCKEFF_SV_164744_GBK_NONE_survey_dist_map_fixed_12-17-2026.csv")) %>% # Downloaded directly from stockEff
  mutate(STRATUM = as.character(STRATUM)) %>%
  left_join(., strata_areas)

survey_haddock %>% 
  filter(YEAR < 2023) %>% # Use years in assessment through 2022
  write.csv(file = here::here("data/survey_GB_haddock.csv"))

