library(dataRetrieval)
library(sf)
library(tidyverse)
library(readxl)
library(janitor)

theme_set(theme_bw() +
            theme(panel.grid.major.x = element_blank(),
                  panel.grid.minor.x = element_blank(),
                  panel.grid.major.y = element_blank(),
                  panel.grid.minor.y = element_blank()) +
            theme(
              text = element_text(family = 'serif', size = 12),
              axis.text = element_text(color = "black", size = 11),
              strip.text = element_text(size = 12),
              legend.text = element_text(size = 12),
              legend.title = element_text(size = 12)
            ) +
            theme(strip.background = element_blank(),
                  panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8)))
# Sites:
#   USGS-14113290  Columbia River at Hood River, OR
#   USGS-14120000  Hood River at Tucker Bridge, near Hood River, OR
#   USGS-14118500  West Fork Hood River near Dee, OR
#
# Parameters:
#   00010 = water temperature (deg C)
#   00060 = discharge (ft3/s)
#   00065 = gage height (ft)

sites  <- c("USGS-14113290",  # Columbia River at Hood River
            "USGS-14120000",  # Hood River at Tucker Bridge
            "USGS-14118500")  # West Fork Hood River near Dee
pcodes <- c("00010", "00060", "00065")  # temperature, discharge, gage height

# Daily values (min, max, mean), 1993 to present
daily <- read_waterdata_daily(
  monitoring_location_id = sites,
  parameter_code         = pcodes,
  statistic_id           = c("00001", "00002", "00003"),
  time                   = c("1993-01-01", NA),
  skipGeometry           = FALSE
)


# 15-minute values, 1993 to present
# (the service allows ~3 years per request, so loop over 3-year chunks)
starts <- seq(as.Date("1993-01-01"), Sys.Date(), by = "3 years")
continuous <- data.frame()
for (s in as.character(starts)) {
  e <- as.character(seq(as.Date(s), by = "3 years", length.out = 2)[2] - 1)
  chunk <- read_waterdata_continuous(
    monitoring_location_id = sites,
    parameter_code         = pcodes,
    time                   = c(s, e)
  )
  continuous <- rbind(continuous, chunk)
}

daily$value      <- as.numeric(daily$value)
continuous$value <- as.numeric(continuous$value)


daily <- daily %>% 
  mutate(metric = 
           case_when(
             unit_of_measure == "degC" ~ "temperature",
             unit_of_measure == "ft" ~ "gage_height",
             unit_of_measure == "ft^3/s" ~ "discharge"
           ))

continuous <- continuous %>% 
  mutate(metric = 
           case_when(
             unit_of_measure == "degC" ~ "temperature",
             unit_of_measure == "ft" ~ "gage_height",
             unit_of_measure == "ft^3/s" ~ "discharge"
           ))

site_info <- read_waterdata_monitoring_location(monitoring_location_id = sites)

continuous_sf <- merge(site_info[, c("monitoring_location_id", "monitoring_location_name")],
                       continuous, by = "monitoring_location_id")

# st_write(continuous_sf, "temp_flow_points.gpkg", layer = "continuouspoints")
# st_write(daily, "temp_flow_points.gpkg", layer = "dailypoints", append = TRUE)



###### warm springs data #####
mhe_data <- lapply(excel_sheets("data/cdms_database/Temp_Discharge_MHE.xlsx"), 
                   read_excel, path = "data/cdms_database/Temp_Discharge_MHE.xlsx")
names(mhe_data) <- excel_sheets("data/cdms_database/Temp_Discharge_MHE.xlsx")
coords_lookup <- read.csv("data/coordinates_lookup_table.csv")
list2env(mhe_data, envir = .GlobalEnv)

### cleaning and summarizing data ###
mhe_discharge = clean_names(Discharge_CDMS)

discharge <- mhe_discharge %>%
  dplyr::select(flow_cfs, activity_date, location) %>%
  mutate(
    flow_cfs = as.numeric(flow_cfs),   # <- the fix
    year = year(activity_date),
    location_name_revised = case_when(
      location == "East Fork Irrigation District below diversion" ~ "East Fork Hood River",
      .default = location
    ),
    decade = case_when(
      year >= 1990 & year <= 1999 ~ "1990-1999",
      year >= 2000 & year <= 2009 ~ "2000-2009",
      year >= 2010 & year <= 2019 ~ "2010-2019",
      year >= 2020                ~ "2020-2025"
    ),
    month = month(activity_date)
  ) %>%
  left_join(coords_lookup, by = c("location_name_revised" = "location")) %>%
  filter(!is.na(x), !is.na(flow_cfs))

discharge_monthly <- discharge %>%
  group_by(location_name_revised, year, month, decade) %>%
  summarise(
    mean_flow_cfs   = mean(flow_cfs, na.rm = TRUE),
    median_flow_cfs = median(flow_cfs, na.rm = TRUE),
    min_flow_cfs    = min(flow_cfs, na.rm = TRUE),
    max_flow_cfs    = max(flow_cfs, na.rm = TRUE),
    n_days          = n(),
    .groups = "drop"
  )





#### sites upstream of two USGS gages ####
filtered_sites = c("Baldwin Creek",
                   "East Fork Hood River",
                   "Lake Branch",
                   "Middle Fork Hood River",            
                 "Rogers Spring",
                 "West Fork Hood River",
                 "Dog River",
                 "Moving Falls" ,
                 "Tony Creek",
                 "Rogers Creek"  )
upstream_sites <- discharge %>%
  filter(location_name_revised %in% filtered_sites)


### years of high, medium, or low flow
stage_order <- c("Adult migration and holding", "Spawning", "Incubation",
                 "Summer rearing", "Winter rearing")
###### flow ########
USGS <- daily %>%
  filter(unit_of_measure == "ft^3/s") %>%
  mutate(
    date  = as.Date(time),
    month = month(date),
    year  = year(date),
    doy = yday(date),
    value = as.numeric(as.character(value))
  ) %>%
  rename(location = monitoring_location_id) %>%
  group_by(location, month) %>%                      # site's normal for that month
  mutate(overall_mean = mean(value, na.rm = TRUE),
         dist = value - overall_mean) %>%
  group_by(year, location) %>%
  mutate(rank = rank(dist, na.last = "keep")) %>%
  ungroup() %>%
  dplyr::select(location, doy, date, month, year,
                value, overall_mean, rank, dist) %>%
  st_drop_geometry() %>%
  mutate(
    water_year_season = case_when(
      month %in% c(10, 11, 12, 1, 2, 3) ~ "Fall/Winter",
      month %in% c(4:6) ~ "Spring",
      month %in% c(7:9) ~ "Summer",
      .default = NA_character_),
    water_year = if_else(month >= 10, year + 1, year),
    month_day = month * 100 + day(date))             # April 15 = 415




#### Tucker flow and E Fork relationship ####
EFID_flow <- mhe_discharge %>%
  st_drop_geometry() %>%
  filter(location == "East Fork Irrigation District below diversion") %>%
  mutate(
    location = "EFID",
    date     = as.Date(activity_date),
    flow_cfs = as.numeric(as.character(flow_cfs))
  ) %>%
  dplyr::select(date, location, flow_cfs)

tucker <- daily %>%
  st_drop_geometry() %>%                        # <- the fix
  filter(unit_of_measure == "ft^3/s",
         monitoring_location_id == "USGS-14120000",
         statistic_id == "00003") %>%           # daily mean only
  mutate(
    location = "Tucker",
    date     = as.Date(time),
    flow_cfs = as.numeric(as.character(value))
  ) %>%
  dplyr::select(date, location, flow_cfs)

wf_dee <- daily %>%
  st_drop_geometry() %>%                        # <- the fix
  filter(unit_of_measure == "ft^3/s",
         monitoring_location_id == "USGS-14118500",
         statistic_id == "00003") %>%           # daily mean only
  mutate(
    location = "Dee",
    date     = as.Date(time),
    flow_cfs = as.numeric(as.character(value))
  ) %>%
  dplyr::select(date, location, flow_cfs)
flow_joined <- bind_rows(tucker, EFID_flow)
flow_joined <- bind_rows(wf_dee, tucker)

paired <- flow_joined %>%
  filter(flow_cfs > 0) %>%
  group_by(date, location) %>%
  summarise(flow_cfs = mean(flow_cfs), .groups = "drop") %>%
  pivot_wider(names_from = location, values_from = flow_cfs) %>%
  drop_na() %>%
  mutate(month = month(date),
         year  = year(date))%>%
  dplyr::select(-date)

fit <- lm(log10(EFID) ~ log10(Dee), data = paired)
summary(fit)


fit_time <- lm(log10(EFID) ~ log10(Tucker) + relevel(factor(month), ref = "8") + year,
               data = paired %>% filter(month %in% 6:10))
summary(fit_time)


cor(paired)










