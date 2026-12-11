library(tidyverse)
library(janitor)
library(sf)
library(hydrogeofetch)
library(mapview)
library(leaflet)
library(lwgeom)

redd_2022_2024 <- read.csv("data/redd_surveys/Id_5344_Spawning_2022-2024.csv") %>%
  clean_names() %>%
  dplyr::select(date, reach, start_time, end_time,
                feature_type, latitude, longitude, observer, pass) %>%
  filter(feature_type %in% c("START", "STOP", "REDD")) %>%
  separate_wider_regex(
    reach,
    patterns = c(stream_code = ".*", "_", reach = "\\d+")  
  ) %>%
  mutate(
    reach = as.integer(reach),
    stream = case_when(
      stream_code == "dogriver"                     ~ "Dog River",
      stream_code == "tonycreek"                    ~ "Tony Creek",
      stream_code == "clearbranch"                  ~ "Clear Branch",
      stream_code == "rogerscreek"                  ~ "Rogers Creek",
      stream_code %in% c("mcgeecreek", "mageecreek") ~ "McGee Creek",
      stream_code == "bearcreek"                    ~ "Bear Creek",
      stream_code == "westfork_hr"                  ~ "West Fork Hood River",
      stream_code == "lakebranch"                   ~ "Lake Branch",
      stream_code == "greenpoint"                   ~ "Green Point Creek",
      TRUE                                          ~ stream_code
    ),
    row_id = row_number(),
    date_sort = mdy_hms(date),
    feature_order = case_when(
      feature_type == "START" ~ 1,
      feature_type == "STOP"  ~ 3,
      TRUE                    ~ 2
    )
  ) %>%
  select(-stream_code) %>%
  arrange(date_sort, stream, reach, feature_order, row_id) %>%
  group_by(date, stream, reach, pass) %>%
  mutate(n_redds = sum(feature_type == "REDD", na.rm = TRUE),
         n_observers = observer %>%
           str_to_lower() %>%
           str_trim() %>%
           str_split("\\s*(,|;|/|\\band\\b)\\s*|\\s+") %>%
           map_int(~ n_distinct(.x[.x != ""]))) %>%
  ungroup() %>%
  select(-row_id, -date_sort, -feature_order, -observer)



redd_2011_2021 <-read.csv("data/redd_surveys/Id_4295_SpawningGroundSurvey_20250310153046223.csv") %>% clean_names() %>%
  mutate(
    start_time = format(parse_date_time(start_time, orders = c("mdy IMS p", "ymd HM")), "%H:%M:%S"),
    end_time   = format(parse_date_time(end_time,   orders = c("mdy IMS p", "ymd HM")), "%H:%M:%S"),
    start_time = hms::as_hms(start_time),
    end_time = hms::as_hms(end_time)
  ) %>%
  dplyr::select(activity_date,
                location,
                start_time,
                end_time,
                feature_type,
                latitude,
                longitude,
                surveyers,
                pass
                ) %>%
  filter(feature_type %in% c("START", "STOP", "REDD")) %>%
  mutate(location = trimws(gsub("\\s*-\\s*", "-", location))) %>%   
  separate_wider_delim(
    location,
    delim = "-",
    names = c("stream", "reach"),
    too_few = "align_start"    
  ) %>%
  mutate(reach = as.integer(reach))  %>%
  mutate(
    row_id   = row_number(),                     
    date_sort = mdy_hms(activity_date),           
    feature_order = case_when(
      feature_type == "START" ~ 1,
      feature_type == "STOP"  ~ 3,
      TRUE                    ~ 2                 
    )
  ) %>%
  arrange(date_sort, stream, reach, feature_order, row_id) %>%
  group_by(activity_date, stream, reach, pass) %>%
  mutate(n_redds = sum(feature_type == "REDD", na.rm = TRUE),
         date = activity_date, 
         n_observers = surveyers %>%
           str_to_lower() %>%
           str_trim() %>%
           str_split("\\s*(,|;|/|\\band\\b)\\s*|\\s+") %>%
           map_int(~ n_distinct(.x[.x != ""]))) %>%
  ungroup() %>%
  rename(northing = latitude,
         easting = longitude) %>%
  select(-row_id, -date_sort, -feature_order, -surveyers, -activity_date) %>%
  filter(!is.na(easting)) %>%
  mutate(
    swap     = easting > northing,
    tmp      = easting,
    easting  = if_else(swap, northing, easting),
    northing = if_else(swap, tmp, northing)
  ) %>%
  dplyr::select(-swap, -tmp) %>%
  mutate(
    easting = if_else(easting < 100000 & between(easting * 10, 560000, 640000),
                      easting * 10,
                      easting),
    fix      = easting == 5035958 & northing == 6012210,
    easting  = if_else(fix, 612210, easting),
    northing = if_else(fix, 5035958, northing)
    )%>%
  dplyr::select(-fix) 

redd_2022_2024_reproj <- redd_2022_2024 %>%
  mutate(
    start_time = hms::as_hms(if_else(start_time == "", NA_character_, paste0(start_time, ":00"))),
    end_time   = hms::as_hms(if_else(end_time == "",   NA_character_, paste0(end_time, ":00")))
  ) %>%
  st_as_sf(coords = c("latitude", "longitude"),
           crs = 4326,            
           remove = TRUE,          
           na.fail = FALSE) %>%     
  st_transform(crs = 26910) %>%    
  mutate(
    easting  = st_coordinates(.)[, 1],
    northing = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry() %>%
  filter(!is.na(easting)) %>%
  mutate(
    swap     = easting > northing,
    tmp      = easting,
    easting  = if_else(swap, northing, easting),
    northing = if_else(swap, tmp, northing)
  ) %>%
  select(-swap, -tmp)



#### calculating the time surveyed ####
redd_combined_spch <- rbind(redd_2011_2021, redd_2022_2024_reproj) %>%
  st_as_sf(coords = c("easting", "northing"),
           crs = 26910) %>%
  group_by(stream, reach, pass) %>%
  mutate(
    time_surveyed = difftime(end_time, start_time, units =  "hours")
  ) %>%
  ungroup()%>%
  mutate(ID = row_number()) %>%
  mutate(
    date_parsed = as_date(parse_date_time(date, orders = c("mdy IMS p", "mdy", "ymd"))),
    md          = month(date_parsed) * 100 + day(date_parsed)   # e.g. Sept 15 -> 915
  ) %>%
  filter(between(md, 801, 1015)) %>%
  dplyr::select(-md, -date_parsed)
  

#### measuring stream distance between start and stop ####
huc8 <- get_huc(id = "17070105", type = "huc08")
hood <- get_huc(id = c("1707010505", "1707010506", "1707010507"), type = "huc10")

streams <- get_nhdplus(AOI = huc8, realization = "flowline")

hood_streams <- streams %>%
  st_transform(st_crs(hood)) %>%
  st_filter(hood) %>%
  st_transform(crs = 26910) %>%
  st_zm()

survey_bounds <- redd_combined_spch %>%
  filter(feature_type %in% c("START", "STOP")) %>%
  group_by(date, stream, reach, pass) %>%
  mutate(survey_id = cur_group_id()) %>%
  ungroup()

#### Rogers Creek, Neal Creek, and Clearbranch all missing from NHD V2 so grabbing from NHDPlus HR ####
rogers_aoi <- survey_bounds %>%
  filter(stream == "Rogers Creek") %>%
  st_union() %>%
  st_convex_hull() %>%
  st_buffer(2000) %>%
  st_transform(4326)

rogers_hr <- get_nhdphr(AOI = rogers_aoi, type = "networknhdflowline")

rogers_line <- rogers_hr %>%
  rename_with(tolower) %>%
  filter(gnis_name == "Rogers Creek") %>%
  dplyr::select(gnis_name) %>%
  st_transform(26910) %>%
  st_zm()
st_geometry(rogers_line) <- "geometry"


# Neal Creek ####
neal_aoi <- survey_bounds %>%
  filter(stream == "Neal Creek") %>%
  st_union() %>%
  st_convex_hull() %>%
  st_buffer(2000) %>%
  st_transform(4326)

neal_hr <- get_nhdphr(AOI = neal_aoi, type = "networknhdflowline")

neal_line <- neal_hr %>%
  rename_with(tolower) %>%
  filter(gnis_name == "Neal Creek") %>%
  dplyr::select(gnis_name) %>%
  st_transform(26910) %>%
  st_zm()
st_geometry(neal_line) <- "geometry"


# Clear Branch ####
clear_aoi <- survey_bounds %>%
  filter(stream == "Clear Branch") %>%
  st_union() %>%
  st_convex_hull() %>%
  st_buffer(2000) %>%
  st_transform(4326)

clear_hr <- get_nhdphr(AOI = clear_aoi, type = "networknhdflowline")

clear_line <- clear_hr %>%
  rename_with(tolower) %>%
  filter(gnis_name == "Clear Branch") %>%
  dplyr::select(gnis_name) %>%
  st_transform(26910) %>%
  st_zm()
st_geometry(clear_line) <- "geometry"


#Dog River ####
dog_aoi <- survey_bounds %>%
  filter(stream == "Dog River") %>%
  st_union() %>%
  st_convex_hull() %>%
  st_buffer(2000) %>%
  st_transform(4326)

dog_hr <- get_nhdphr(AOI = dog_aoi, type = "networknhdflowline")

dog_line <- dog_hr %>%
  rename_with(tolower) %>%
  filter(gnis_name == "Dog River") %>%
  dplyr::select(gnis_name) %>%
  st_transform(26910) %>%
  st_zm()
st_geometry(dog_line) <- "geometry"


#### Combine and replace the V2 versions ####
missing_stream_lines <- bind_rows(rogers_line, clear_line, dog_line)
count(st_drop_geometry(missing_stream_lines), gnis_name)   # check: all four streams

hood_streams <- hood_streams %>%
  filter(!gnis_name %in% missing_stream_lines$gnis_name) %>%
  bind_rows(missing_stream_lines)

####  measuring distance along streamnetwork ####
# 1. One merged line per named stream
name_channels <- hood_streams %>%
  filter(gnis_name %in% unique(survey_bounds$stream)) %>%
  group_by(gnis_name) %>%
  summarise() %>%
  st_cast("MULTILINESTRING") %>%
  st_line_merge()

table(st_geometry_type(name_channels))   # check: all LINESTRING

# 2. Measure each START/STOP along its own stream
survey_pts <- survey_bounds %>%
  mutate(ch = match(stream, name_channels$gnis_name)) %>%
  filter(!is.na(ch))%>%
  mutate(
    dist_m        = st_line_project(ch_geom, st_geometry(.)),
    off_channel_m = as.numeric(st_distance(st_geometry(.), ch_geom, by_element = TRUE))
  )

ch_geom <- st_geometry(name_channels)[survey_pts$ch]

survey_pts <- survey_pts %>%
  mutate(
    dist_m        = st_line_project(ch_geom, st_geometry(.)),
    off_channel_m = as.numeric(st_distance(st_geometry(.), ch_geom, by_element = TRUE))
  )

# 3. Survey lengths (this was the missing step)
survey_lengths <- survey_pts %>%
  st_drop_geometry() %>%
  group_by(survey_id, date, stream, reach, pass) %>%
  summarise(
    n_points  = n(),
    max_off_m = max(off_channel_m),
    length_km = if (n_points == 2) abs(diff(dist_m)) / 1000 else NA_real_,
    n_redds   = first(n_redds),
    .groups = "drop"
  ) %>%
  mutate(off_limit = case_when(stream == "Dog River"   ~ 300,
                                stream == "Lake Branch" ~ 250,
                                TRUE                    ~ 200),
          length_km = if_else(max_off_m > off_limit, NA_real_, length_km)) %>%
  select(-off_limit)



# 4. START and STOP at the same spot
pt_gap <- survey_pts %>%
  group_by(survey_id) %>%
  filter(n() == 2) %>%
  summarise(gap_m = as.numeric(st_distance(geometry[1], geometry[2]))) %>%
  st_drop_geometry()

survey_lengths <- survey_lengths %>%
  left_join(pt_gap, by = "survey_id") %>%
  mutate(length_km = if_else(gap_m < 25, NA_real_, length_km))

# 5. Manual fixes
survey_lengths <- survey_lengths %>%
  mutate(
    length_km = case_when(
      # START ~15 km from the reach; REDD and STOP fit the standard reach 1
      date == "9/7/2023 12:00:00 AM"  & stream == "West Fork Hood River" & reach == 1 ~ 4.2,
      # START ~4.2 km upstream of the standard START; first redd at the standard START
      date == "9/25/2018 12:00:00 AM" & stream == "West Fork Hood River" & reach == 3 ~ 4.71,
      TRUE ~ length_km
    )
  )

# 6. Redd density: always last
survey_lengths <- survey_lengths %>%
  mutate(redds_per_km = if_else(!is.na(length_km) & length_km > 0.05,
                                n_redds / length_km, NA_real_))

#### map ####
survey_lines <- survey_pts %>%
  st_drop_geometry() %>%
  group_by(survey_id) %>%
  filter(n() == 2) %>%
  summarise(ch = first(ch), from_m = min(dist_m), to_m = max(dist_m)) %>%
  left_join(survey_lengths, by = "survey_id") %>%
  filter(!is.na(length_km), to_m - from_m > 1)

chan_geom <- st_geometry(name_channels)[survey_lines$ch]
chan_len  <- as.numeric(st_length(chan_geom))

survey_lines_sf <- st_sf(
  survey_lines,
  geometry = do.call(c, lapply(seq_along(chan_geom), function(i)
    st_linesubstring(chan_geom[i],
                     from = survey_lines$from_m[i] / chan_len[i],
                     to   = survey_lines$to_m[i]   / chan_len[i])))
) %>%
  filter(st_geometry_type(.) %in% c("LINESTRING", "MULTILINESTRING")) %>%
  st_cast("LINESTRING")

m2 <- mapview(survey_lines_sf, zcol = "length_km", lwd = 4, layer.name = "Survey length (km)") +
  mapview(survey_pts, zcol = "feature_type", layer.name = "Survey boundaries") +
  mapview(hood_streams, color = "lightblue", layer.name = "Stream network", legend = FALSE)

m2@map %>%
  addProviderTiles("Stadia.StamenTerrain", group = "Stamen Terrain",
                   options = providerTileOptions(api_key = Sys.getenv("mapview_api"))) %>%
  addLayersControl(baseGroups    = c("Stamen Terrain", "Esri.WorldImagery"),
                   overlayGroups = c("Survey length (km)", "Survey boundaries", "Stream network"))



######### data summaries ##########
data_summary <- survey_bounds %>%
  st_drop_geometry() %>%
  group_by(survey_id, stream, reach) %>%
  summarise(hours   = as.numeric(first(time_surveyed)),
            n_redds = first(n_redds),
            .groups = "drop") %>%
  group_by(stream, reach) %>%
  summarise(median_hours     = median(hours, na.rm = TRUE),
            hours_q25        = quantile(hours, 0.25, na.rm = TRUE),
            hours_q75        = quantile(hours, 0.75, na.rm = TRUE),
            mean_redds       = mean(n_redds, na.rm = TRUE),
            sd_redds         = sd(n_redds, na.rm = TRUE),
            max_redds        = max(n_redds, na.rm = TRUE),
            pct_with_redds   = 100 * mean(n_redds > 0, na.rm = TRUE),
            n_surveys        = n(),
            .groups = "drop") %>%
  left_join(
    survey_lengths %>%
      group_by(stream, reach) %>%
      summarise(median_length_km  = median(length_km, na.rm = TRUE),
                mean_redds_per_km = mean(redds_per_km, na.rm = TRUE),
                .groups = "drop"),
    by = c("stream", "reach")
  )

survey_effort <- survey_bounds %>%
  st_drop_geometry() %>%
  mutate(year = year(mdy_hms(date)))%>%
  group_by(survey_id, date, stream, reach, pass, year) %>%
  summarise(hours       = as.numeric(first(time_surveyed)),
            n_observers = first(n_observers),
            n_redds     = first(n_redds),
            .groups = "drop") %>%
  left_join(survey_lengths %>% select(survey_id, length_km), by = "survey_id") %>%
  mutate(
    person_hours   = hours * n_observers,
    km_per_hour    = length_km / hours,         # pace
    redds_per_hour = n_redds / person_hours      # catch per unit effort (CPUE)
  )
