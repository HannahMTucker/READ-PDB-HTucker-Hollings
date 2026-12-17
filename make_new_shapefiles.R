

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

