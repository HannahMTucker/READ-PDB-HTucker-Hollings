

##### Make survey strata shapes for different aggregations #####
library("sf")
library("tidyverse")

# Read in all survey strata shape files
strata <- st_read(dsn = here::here("maps_and_shapefiles/strata.shp"))

strata_group  <- list("6459" = c(3640, 3590), # Inshore within depth band
                      "6560" = c(3650, 3600),
                      "6661" = c(3660, 3610),
                      "2122" = c(1210, 1220), # Offshore (GB) across depth band
                      "1718" = c(1170, 1180),
                      "1415" = c(1140, 1150),
                      "151822" = c(1150, 1180, 1220), # Offshore (GB) within depth band
                      "141721" = c(1140, 1170, 1210))


groupNames <- names(strata_group)

for(igroup in 1:length(groupNames)){
  # Pull out subset of survey strata shapes associated with igroup & remove 0s (non-area objects)
  subset <- strata %>%
    filter(FINSTR_ID != 0) %>%
    filter(STRATA %in% unlist(strata_group[igroup])) %>%
    st_union()
  
  # Save shape file for group catch allocation
  subset %>% st_write(., here::here("maps_and_shapefiles", paste0("strata_", groupNames[igroup], ".shp")))
  
  # Plot each group separately
  subset %>%
    ggplot() +
    geom_sf() 
    #geom_sf_label(aes(label = STRATA), colour = "black")
  ggsave(filename = here::here("maps_and_shapefiles", paste0("strata_", groupNames[igroup], ".png")), width = 7)
}

##### Hague line strata option #####
statAreas <- st_read(dsn = here::here("maps_and_shapefiles", "Statistical_Areas_2010.shp")) # need .shp and .shx file to read
#statAreas <- st_transform(statAreas, 8857)
EGB <- statAreas %>% filter(Id %in% c(551, 552,464)) %>% st_union() #464 included so entire strata included

# Subset
NE <- sf::st_intersection(st_union(filter(strata, STRATA %in% c(1210, 1220))), EGB)
NW <- sf::st_difference(st_union(filter(strata, STRATA %in% c(1210, 1220))), EGB)
SE <- sf::st_intersection(st_union(filter(strata, STRATA %in% c(1170, 1180))), EGB)
SW <- sf::st_difference(st_union(filter(strata, STRATA %in% c(1170, 1180))), EGB)
SSW <- st_union(filter(strata, STRATA %in% c(1140, 1150)))

# New strata
strata_2122W <- st_union(NW) # US_NW
st_write(strata_2122W, here::here("maps_and_shapefiles", paste0("strata_2122W.shp")))
strata_14151718W <- st_union(SW, SSW) # US_SW
st_write(strata_14151718W, here::here("maps_and_shapefiles", paste0("strata_14151718W.shp")))
strata_17182122E <- st_union(NE, SE) # Canada_E
st_write(strata_17182122E, here::here("maps_and_shapefiles", paste0("strata_17182122E.shp")))
strata_16E <- sf::st_intersection(filter(strata, STRATA == 1160), EGB)
st_write(strata_16E, here::here("maps_and_shapefiles", paste0("strata_16E.shp")))
strata_16W <- sf::st_difference(filter(strata, STRATA == 1160), EGB)
st_write(strata_16W, here::here("maps_and_shapefiles", paste0("strata_16W.shp")))


# Map of strata split by hague line, deepest strata also combined across depths
EEZ <- st_read(dsn = here::here("maps_and_shapefiles", "EEZ.shp"))
ggplot() + 
  geom_sf(data = strata, color = "darkgray", fill = "white") +
  geom_sf(data = strata_2122W, fill = "darkblue", color = "black")+
  geom_sf(data = strata_14151718W, fill = "tan4", color = "black")+
  geom_sf(data = strata_17182122E, fill = "indianred1", color = "black") +
  geom_sf(data = strata_16E, fill = "darkolivegreen4", color = "black") +
  geom_sf(data = strata_16W, fill = "magenta3", color = "black") +
  geom_sf(data = EEZ, linetype = 2) +
  coord_sf(xlim = c(-71, -65.5), ylim = c(40,44))
ggsave(filename = here::here("maps_and_shapefiles", paste0("hague_line_option.png")), width = 7)


# original 7 strata
ggplot() + 
  geom_sf(data = strata, color = "darkgray", fill = "white") +
  geom_sf(data = filter(strata, STRATA %in% c(1140, 1150, 1160, 1170, 1180, 1210,  1220)), fill = "gray", color = "black")+
  geom_sf(data = EEZ, linetype = 2) +
  coord_sf(xlim = c(-71, -65.5), ylim = c(40,44))


##### Maps for GB depth combination options #####
strata_1718 <- st_read(dsn = here::here("maps_and_shapefiles/strata_1718.shp"))
strata_2122 <- st_read(dsn = here::here("maps_and_shapefiles/strata_2122.shp"))
strata_1415 <- st_read(dsn = here::here("maps_and_shapefiles/strata_1415.shp"))

ggplot() + 
  geom_sf(data = strata, color = "darkgray", fill = "white") +
  geom_sf(data = strata_2122, fill = "darkblue", color = "black")+
  geom_sf(data = strata_1718, fill = "tan4", color = "black")+
  geom_sf(data = strata_1415, fill = "indianred1", color = "black") +
  coord_sf(xlim = c(-71, -65.5), ylim = c(40,44))
ggsave(filename = here::here("maps_and_shapefiles", paste0("GB_across_depth_option.png")), width = 7)

strata_151822 <- st_read(dsn = here::here("maps_and_shapefiles/strata_151822.shp"))
strata_141721 <- st_read(dsn = here::here("maps_and_shapefiles/strata_141721.shp"))

ggplot() + 
  geom_sf(data = strata, color = "darkgray", fill = "white") +
  geom_sf(data = strata_151822, fill = "tan4", color = "black")+
  geom_sf(data = strata_141721, fill = "indianred1", color = "black") +
  coord_sf(xlim = c(-71, -65.5), ylim = c(40,44))
ggsave(filename = here::here("maps_and_shapefiles", paste0("GB_within_depth_option.png")), width = 7)

#### Calculate area of new strata for hague line option #####
# Query official strata area
library(ROracle)
library(keyring)
connection <- ROracle::dbConnect(drv = dbDriver("Oracle"), username = key_get("user_oracle_prod"), password = key_get("pw_oracle_prod"), dbname = key_get("dbname_prod"))
strata_areas <- dbGetQuery(connection, "select STRATUM, STRATUM_AREA from SVDBS.SVMSTRATA")
ROracle::dbDisconnect(connection)

strata_areas <- strata_areas %>% filter(STRATUM %in% c("01210", "01220")) %>%
  dplyr::reframe(STRATUM = "2122", STRATUM_AREA = sum(STRATUM_AREA)) %>%
  bind_rows(strata_areas, .)
strata_areas <- strata_areas %>% filter(STRATUM %in% c("01170", "01180")) %>%
  dplyr::reframe(STRATUM = "1718", STRATUM_AREA = sum(STRATUM_AREA)) %>%
  bind_rows(strata_areas, .)
strata_areas <- strata_areas %>% filter(STRATUM %in% c("01140", "01150")) %>%
  dplyr::reframe(STRATUM = "1415", STRATUM_AREA = sum(STRATUM_AREA)) %>%
  bind_rows(strata_areas, .)

# Calculate proportion of new areas in E vs. W using shape file
NE_area <- NE %>% as.data.frame() %>% mutate(STRATA = 1) %>% st_as_sf(., crs = "NAD83") %>% # arbitrary label for strata needed for area calculation
  st_transform(., 8857) %>% # Equal earth projection for area calculations
  survdat::get_area(areaPolygon = ., areaDescription="STRATA") %>% mutate(STRATUM = "2122", STRATUM_Portion = "East")
NW_area <- NW %>% as.data.frame() %>% mutate(STRATA = 1) %>% st_as_sf(., crs = "NAD83") %>% # arbitrary label for strata needed for area calculation
  st_transform(., 8857) %>% # Equal earth projection for area calculations
  survdat::get_area(areaPolygon = ., areaDescription="STRATA") %>% mutate(STRATUM = "2122", STRATUM_Portion = "West")
SE_area <- SE %>% as.data.frame() %>% mutate(STRATA = 1) %>% st_as_sf(., crs = "NAD83") %>% # arbitrary label for strata needed for area calculation
  st_transform(., 8857) %>% # Equal earth projection for area calculations
  survdat::get_area(areaPolygon = ., areaDescription="STRATA") %>% mutate(STRATUM = "1718", STRATUM_Portion = "East")
SW_area <- SW %>% as.data.frame() %>% mutate(STRATA = 1) %>% st_as_sf(., crs = "NAD83") %>% # arbitrary label for strata needed for area calculation
  st_transform(., 8857) %>% # Equal earth projection for area calculations
  survdat::get_area(areaPolygon = ., areaDescription="STRATA") %>% mutate(STRATUM = "1718", STRATUM_Portion = "West")
SSW_area <- SSW %>% as.data.frame() %>% mutate(STRATA = 1) %>% st_as_sf(., crs = "NAD83") %>% # arbitrary label for strata needed for area calculation
  st_transform(., 8857) %>% # Equal earth projection for area calculations
  survdat::get_area(areaPolygon = ., areaDescription="STRATA") %>% mutate(STRATUM = "1415")
area_16E <- strata_16E %>% as.data.frame() %>% mutate(STRATA = 1) %>% st_as_sf(., crs = "NAD83") %>% # arbitrary label for strata needed for area calculation
  st_transform(., 8857) %>% # Equal earth projection for area calculations
  survdat::get_area(areaPolygon = ., areaDescription="STRATA") %>% mutate(STRATUM = "01160", STRATUM_Portion = "East")
area_16W <- strata_16W %>% as.data.frame() %>% mutate(STRATA = 1) %>% st_as_sf(., crs = "NAD83") %>% # arbitrary label for strata needed for area calculation
  st_transform(., 8857) %>% # Equal earth projection for area calculations
  survdat::get_area(areaPolygon = ., areaDescription="STRATA") %>% mutate(STRATUM = "01160", STRATUM_Portion = "West")

areas_2122 <- rbind(NE_area, NW_area) %>% units::drop_units() %>% mutate(tot_area = sum(Area), prop_area = Area/tot_area) %>% 
  left_join(., strata_areas) %>% dplyr::reframe(STRATUM = paste(STRATUM, STRATUM_Portion, sep="_"), STRATUM_AREA = prop_area*STRATUM_AREA)
areas_1718 <- rbind(SE_area, SW_area) %>% units::drop_units() %>% mutate(tot_area = sum(Area), prop_area = Area/tot_area) %>% 
  left_join(., strata_areas) %>% dplyr::reframe(STRATUM = paste(STRATUM, STRATUM_Portion, sep="_"), STRATUM_AREA = prop_area*STRATUM_AREA)
areas_16 <- rbind(area_16E, area_16W) %>% units::drop_units() %>% mutate(tot_area = sum(Area), prop_area = Area/tot_area) %>% 
  left_join(., strata_areas) %>% dplyr::reframe(STRATUM = paste(STRATUM, STRATUM_Portion, sep="_"), STRATUM_AREA = prop_area*STRATUM_AREA)

strata_areas <- bind_rows(filter(areas_2122, STRATUM == "2122_East"), filter(areas_1718, STRATUM == "1718_East")) %>% 
  dplyr::reframe(STRATUM = "17182122E", STRATUM_AREA = sum(STRATUM_AREA)) %>% bind_rows(strata_areas, .)
strata_areas <- bind_rows(filter(areas_1718, STRATUM == "1718_West"), filter(strata_areas, STRATUM %in% c("01140", "01150"))) %>%
  dplyr::reframe(STRATUM = "14151718W", STRATUM_AREA = sum(STRATUM_AREA)) %>% bind_rows(strata_areas, .)
strata_areas <- areas_2122 %>% filter(STRATUM == "2122_West") %>% bind_rows(strata_areas, .)
strata_areas <- bind_rows(strata_areas, areas_16)

write.csv(strata_areas, file = here::here("data/strata_areas.csv"))
