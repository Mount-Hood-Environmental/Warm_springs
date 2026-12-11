library(tidyverse)
library(hydrogeofetch)
library(sf)
library(daymetr)
library(janitor)

#### stream temperature modeling ####
loc_lookup <- read.csv("data/coordinates_lookup_table.csv")
load(file = "data/temperature_combined.rds")
temp_bind <- rbind(temp_1990_2023, temp_2011_2023) %>%
  filter(!is.na(water_temperature_c)) %>%
  distinct() %>%
  mutate(location = str_replace_all(location, regex("_", ignore_case = TRUE), " ")) %>%
  left_join(loc_lookup, by = "location") %>%
  mutate(date = as.Date(date, format = "%Y-%m-%d")) %>%
  filter(!is.na(x) | !is.na(y))%>%
  mutate(
    year= year(date),
    month = month(date),
    doy = yday(date)
  )

temp_bind %>%
  filter(month %in% 6:9) %>%
  group_by(location, year) %>%
  summarise(n_days = n_distinct(as.Date(date)),
            mean_temp = round(mean(water_temperature_c), 1),
            .groups = "drop") %>%
  filter(n_days >= 100) %>%
  arrange(location, year) %>%
  print(n = Inf)
month_levels = c("January", "February", "March", 
                 "April", "May", "June", "July", "August", 
                 "September", "October","November", "December")
WaterTemp_Summaries <- WaterTemp_Summaries %>%
  mutate(month = factor(str_to_title(month), levels = month_levels))


temp_sf <-  st_as_sf(temp_bind, cootemp_sf <- st_as_sf(temp_bind, coords = c("x", "y"), crs = 4326))



ggplot(WaterTemp_Summaries, aes(x = as.factor(month), fill = Location)) +
  geom_histogram(stat= 'count') + 
  facet_wrap(~year) + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))



w_fork_temp <- WaterTemp_Summaries %>%
  filter(Location == "West Fork Bridge")



wf_months <- w_fork_temp %>%
  filter(Location == "West Fork Bridge") %>%
  mutate(date = make_date(year, match(as.character(month), month.name), 1)) %>%
  select(date, temp_max, temp_avg, temp_min) %>%
  complete(date = seq(as.Date("1990-07-01"), as.Date("2002-06-01"), by = "month")) %>%
  mutate(period = case_when(
    date >= as.Date("1990-07-01") & date <= as.Date("1997-10-01") ~ "Jul 1990 - Oct 1997",
    date >= as.Date("1998-05-01") & date <= as.Date("2002-06-01") ~ "May 1998 - Jun 2002")) %>%
  filter(!is.na(period)) %>%
  pivot_longer(cols = c(temp_max, temp_avg, temp_min),
               names_to = "measure", values_to = "temp") %>%
  group_by(period, measure, month = month(date)) %>%
  mutate(temp = coalesce(temp, mean(temp, na.rm = TRUE))) %>%
  ungroup()

wf_parts <- wf_months %>%
  arrange(period, measure, date) %>%
  group_by(period, measure) %>%
  mutate(trend    = as.numeric(decompose(ts(temp, frequency = 12))$trend),
         seasonal = as.numeric(decompose(ts(temp, frequency = 12))$seasonal),
         random   = as.numeric(decompose(ts(temp, frequency = 12))$random)) %>%
  ungroup()

ggplot(wf_parts, aes(x = date, y = trend, color = measure, linetype = period)) +
  geom_line(na.rm = TRUE) +
  labs(x = NULL, y = "Temperature with seasons removed (°C)", color = NULL, linetype = NULL,title = "West Fork Hood River Bridge")

pdale_temp <- WaterTemp_Summaries %>%
  filter(Location == "Powerdale Fish ladder")
pdale_months <- pdale_temp %>%
  mutate(date = make_date(year, match(as.character(month), month.name), 1)) %>%
  select(date, temp_max, temp_avg, temp_min) %>%
  complete(date = seq(as.Date("1990-07-01"), as.Date("2001-06-01"), by = "month")) %>%
  mutate(period = case_when(
    date >= as.Date("1990-07-01") & date <= as.Date("1992-6-01") ~ "Jul 1990 - June 1992",
    date >= as.Date("1992-11-01") & date <= as.Date("2001-05-01") ~ "November 1992 - May 2001")) %>%
  filter(!is.na(period)) %>%
  pivot_longer(cols = c(temp_max, temp_avg, temp_min),
               names_to = "measure", values_to = "temp") %>%
  group_by(period, measure, month = month(date)) %>%
  mutate(temp = coalesce(temp, mean(temp, na.rm = TRUE))) %>%
  ungroup()

pd_monthly <- pdale_temp %>%
  mutate(date = make_date(year, match(as.character(month), month.name), 1)) %>%
  complete(date = seq(as.Date("1990-07-01"), as.Date("2001-06-01"), by = "month")) %>%
  filter(date >= as.Date("1997-01-01"), date <= as.Date("2001-05-01")) %>%
  arrange(date) %>%
  select(date, temp_avg)

pd_parts <- ts(pd_monthly$temp_avg, start = c(1990, 7), frequency = 12) %>%
  decompose()

plot(pd_parts)

w_fork_temp <- w_fork_temp %>%
  mutate(temp_avg = 
           if_else(
             month == "August" & year == 1993, 9.8, temp_avg
           ))
pd_monthly <-  w_fork_temp %>%
  mutate(date = make_date(year, match(as.character(month), month.name), 1)) %>%
  complete(date = seq(as.Date("1990-07-01"), as.Date("2001-06-01"), by = "month")) %>%
  mutate(temp_avg = if_else(date == as.Date("1993-08-01"), 9.8, temp_avg)) %>%
  filter(date >= as.Date("1990-07-01"), date <= as.Date("1997-10-01")) %>%
  arrange(date) %>%
  select(date, temp_avg)

pd_parts <- ts(pd_monthly$temp_avg, start = c(1990, 7), frequency = 12) %>%
  decompose()

plot(pd_parts)

ggplot(pd_parts, aes(x = date, y = random, color = measure, linetype = period)) +
  geom_line(na.rm = TRUE) +
  labs(title = "Powerdale Fish Ladder", x = NULL, y = "Temperature with seasons removed (°C)", color = NULL, linetype = NULL)

#### air temperature #### 
daymet <- download_daymet(lat =  45.6545, lon = -121.5488,   
                          start = 1993, end = 2024, internal = TRUE) 

air <- daymet$data %>%
  mutate(date = as.Date(yday - 1, origin = paste0(year, "-01-01")),
         air_temp = (tmax..deg.c. + tmin..deg.c.) / 2) %>%
  select(date, air_temp) %>%
  clean_names()

