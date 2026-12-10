#Hood River flow and temperature modeling
#Temperature models
#Author: Mark Roes
#Organization: Mount Hood Environmental
#Contact: mark.roes@mthoodenvironmental.com
#setup #####
rm(list=ls(all=TRUE))
options(digits=8)        ## set output digits
options(scipen=99)      ## reduce scientific notation  
options(max.print = 20000)

#functions
source('R/package_load.r')

package_load(package_list = c("tidyverse", "magrittr","lubridate", "janitor",
                              "mgcv", "fuzzyjoin", "daymetr", "dataRetrieval",
                              "car", "loo"))

### 01. READ IN DATA ####
load("data/temperature_combined.rds")
#covariate data ####
#Air temperature ####
daymet_query <- download_daymet(lat =  45.5574, lon = -121.6872,   
                                   start = 1993, end = 2024, internal = TRUE)
daymet_airtemp = daymet_query$data %>%
  clean_names() %>%
  group_by(year, yday) %>%
  mutate(airtemp_c = mean(c(tmax_deg_c, tmin_deg_c), na.rm = T)) %>%
  ungroup() %>%
  dplyr::select(year, yday, airtemp_c)

airtemp_month = daymet_airtemp %>%
  mutate(date = as.Date(paste0(year, "-01-01")) + yday - 1,
         month = month(date)) %>%
  group_by(year, month) %>%
  summarise(airtemp_c = mean(airtemp_c, na.rm = T),
            .groups = 'drop')


#Flow at Tucker Bridge
tucker_query = readNWISdv(
  siteNumbers = "14120000",
  parameterCd = "00060",
  statCd = "00003",
  startDate = "1990-01-01",
  endDate = Sys.Date())

tucker_flow = tucker_query %>%
  rename(tucker_flow  = X_00060_00003) %>%
  mutate(date = ymd(Date)) %>%
  dplyr::select(date, tucker_flow)

#overall month means for flow anomaly
flow_month_mean = tucker_flow %>%
  mutate(month = month(date)) %>%
  mutate(log_flow = log(tucker_flow)) %>% 
  group_by(month) %>%
  summarise(mean_log_flow = mean(log_flow, na.rm = T),
            .groups = 'drop')

tucker_month = tucker_flow %>%
  mutate(year = year(date),
         month = month(date)) %>%
  group_by(year, month) %>%
  summarise(tucker_flow = mean(tucker_flow),
            .groups = 'drop') %>%
  mutate(log_flow = log(tucker_flow)) %>%
  left_join(flow_month_mean) %>%
  mutate(log_flow_anom = log_flow - mean_log_flow)



#SNOTEL SWE (red hill)
snotel = read_csv("data/snotel_red_hill_swe.csv") %>%
  clean_names() %>%
  pivot_longer(
    cols = all_of(tolower(month.abb)),
    names_to = "month",
    values_to = "swe_in"
  ) %>%
  mutate(
    month = match(month, tolower(month.abb)),
    year = if_else(month >= 10, water_year - 1, water_year),
    date = lubridate::make_date(year, month, day),
    swe_mm = swe_in * 25.4
  ) %>%
  filter(!is.na(date)) %>%
  arrange(date)

swe_month <- snotel %>%
  arrange(date) %>%
  mutate(
    swe_loss = pmax(lag(swe_mm) - swe_in, 0),
    swe_loss = if_else(
      as.integer(date - lag(date)) == 1,
      swe_loss,
      NA_real_
    )
  ) %>%
  group_by(year, month) %>%
  summarise(
    swe_avg = mean(swe_mm, na.rm = TRUE),
    swe_melt = sum(swe_loss, na.rm = TRUE),
    n_valid = sum(!is.na(swe_loss)),
    .groups = "drop"
  ) %>%
  mutate(
    swe_melt = if_else(n_valid == 0, NA_real_, swe_melt)
  ) %>%
  dplyr::select(-n_valid)

#Format temperature response
daily_temps = temp_1990_2023 %>%
  filter(!is.na(location)) %>%
  group_by(location, date) %>%
  summarise(mean_temp_c = mean(water_temperature_c),
            .groups = 'drop') %>%
  mutate(jday = yday(date),
         year = year(date))

daily_temps %>%
  group_by(location) %>%
  summarise(n = n())

wf_compare = daily_temps %>%
  filter(location %in% c("West_Fork", "Lake_Branch")) %>%
  pivot_wider(
    names_from = location,
    values_from = mean_temp_c
  )

wf_diff = wf_compare %>%
  filter(!is.na(Lake_Branch) & !is.na(West_Fork))

cor(wf_compare$Lake_Branch, wf_compare$West_Fork, use = 'pairwise.complete.obs')

#not enough wf data, even when combining sites

wf_month = WaterTemp_Summaries %>%
  clean_names() %>%
  filter(location == "West Fork Bridge") %>%
  mutate(month = as.numeric(month))

#evaluate temperature correlations by location
compare_mo = WaterTemp_Summaries %>%
  clean_names() %>%
  #filter(location %in% c("West Fork Bridge", "Lake Branch")) %>%
  dplyr::select(-c(river, site_code, temp_min, temp_max)) %>%
  pivot_wider(
    names_from = location,
    values_from = temp_avg
  ) %>%
  clean_names()

View(compare_mo)

#it's worth examining correlations between WF and trout creek bridge and middle fork
cor(compare_mo$west_fork_bridge, compare_mo$trout_creek_bridge,
    use = 'pairwise.complete.obs')

cor(compare_mo$west_fork_bridge, compare_mo$middle_fork,
    use = 'pairwise.complete.obs')

#correlations are .95+

#Create month df with covs
wf_month_covs = wf_month %>%
  left_join(airtemp_month) %>%
  left_join(tucker_month) %>%
  left_join(swe_month) %>%
  mutate(air_ant_c = lag(airtemp_c),
         melt_ant = lag(swe_melt),
         season = factor(
           if_else(month %in% 5:9, "summer", "winter")))

#models ####
#Base, no covariate model ####
mod_base_wf_month = gam(temp_avg ~ s(month, bs = "cc", k = 8),
                          data = wf_month,
                          method = "REML",
                          knots = list(month = c(0.5, 12.5)))

summary(mod_base_wf_month)
plot(mod_base_wf_month)

#covariate models
#month smooth
mod_wf_month = gam(temp_avg ~ s(month, bs = "cc", k = 8)+
                     airtemp_c*swe_avg +
                     #swe_melt +
                     log_flow_anom:season,
                     #air_ant_c+
                          data = wf_month_covs,
                          method = "REML",
                          knots = list(month = c(0.5, 12.5)))

AIC(mod_wf_month)
summary(mod_wf_month)
plot(mod_wf_month)

#log-flow month interactions/smooths
mod_wf_flow_month = gam(temp_avg ~ airtemp_c +
                     swe_melt +
                     log_flow:month,
                   data = wf_month_covs %>%
                     mutate(month = factor(month)),
                   method = "REML",
                   knots = list(month = c(0.5, 12.5)))

summary(mod_wf_flow_month)
plot(mod_wf_flow_month)

#Discharge does not show a clear relationship with temperature
#examined various parameterizations
#interactions between month and flow result in the month term absorbing seasonality

#Investigate antecedent covariates
mod_wf_month_ant = gam(temp_avg ~ s(month, bs = "cc", k = 8)+
                     airtemp_c +
                     swe_melt +
                     air_ant_c +
                     melt_ant,
                   data = wf_month,
                   method = "REML",
                   knots = list(month = c(0.5, 12.5)))

summary(mod_wf_month_ant)
plot(mod_wf_month_ant)



#Best fit WF model by aIC mod_wf_month
#let's test this parameterization with training data ####
train_df = wf_month_covs %>%
  filter(year < 2000)

test_df = wf_month_covs %>%
  filter(year >= 2000)

mod_train = update(
  mod_wf_month,
  data = train_df
)

test = test_df %>%
  mutate(
    pred = predict(mod_train, newdata = test_df),
    error = pred - temp_avg
  )


test %>%
  summarise(
    n = sum(!is.na(error)),
    RMSE = sqrt(mean(error^2, na.rm = TRUE)),
    MAE = mean(abs(error), na.rm = TRUE),
    bias = mean(error, na.rm = TRUE),
    R2 = 1 - sum(error^2, na.rm = TRUE) /
      sum((temp_avg - mean(temp_avg, na.rm = TRUE))^2,
          na.rm = TRUE)
  )


test %>%
  mutate(date = lubridate::make_date(year, month, 1)) %>%
  ggplot(aes(x = date)) +
  geom_line(aes(y = pred, color = "Predicted"),
            linewidth = 0.8) +
  geom_point(aes(y = temp_avg, color = "Observed")) +
  scale_color_manual(
    values = c("Predicted" = "steelblue",
               "Observed" = "black")
  ) +
  scale_x_date(date_breaks = "3 months",
               date_labels = "%b %Y") +
  labs(
    x = NULL,
    y = "Mean monthly stream temperature (°C)",
    color = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "top",
    text = element_text(family = "serif")
  )

test %>%
  group_by(year) %>%
  summarise(
    n = sum(!is.na(error)),
    RMSE = sqrt(mean(error^2, na.rm = TRUE)),
    MAE = mean(abs(error), na.rm = TRUE),
    bias = mean(error, na.rm = TRUE),
    .groups = "drop"
  )

test %>%
  ggplot(aes(x = month, y = error, color = factor(year))) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point() +
  geom_line() +
  scale_x_continuous(breaks = 1:12) +
  theme_bw()

test %>%
  ggplot(aes(swe_melt, error,
             color = factor(month))) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point() +
  theme_bw()

#Full observed v. predicted ####

wf_fit <- wf_month_covs %>%
  mutate(
    pred = predict(mod_wf_month, newdata = wf_month_covs),
    error = pred - temp_avg,
    date = lubridate::make_date(year, month, 1)
  ) %>%
  filter(!is.na(error)) %>%
  arrange(date)

wf_fit %>%
  ggplot(aes(x = temp_avg, y = pred,
             color = factor(month))) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed") +
  geom_point(size = 2) +
  coord_equal() +
  labs(
    x = "Observed temperature (°C)",
    y = "Predicted temperature (°C)",
    color = "Month"
  ) +
  theme_bw()

#model fits for trout creek, middle fork, powerdale ####
#Test same parameterization
#Create month df with covs
mf_month = WaterTemp_Summaries %>%
  clean_names() %>%
  filter(location == "Middle Fork") %>%
  mutate(month = as.numeric(month))

mf_month_covs = mf_month %>%
  left_join(airtemp_month) %>%
  left_join(tucker_month) %>%
  left_join(swe_month)  %>%
  mutate(air_ant_c = lag(airtemp_c),
         melt_ant = lag(swe_melt),
         season = factor(
           if_else(month %in% 5:9, "summer", "winter")))

tc_month = WaterTemp_Summaries %>%
  clean_names() %>%
  filter(location == "Trout Creek Bridge" ) %>%
  mutate(month = as.numeric(month))

tc_month_covs = tc_month %>%
  left_join(airtemp_month) %>%
  left_join(tucker_month) %>%
  left_join(swe_month)  %>%
  mutate(air_ant_c = lag(airtemp_c),
         melt_ant = lag(swe_melt),
         season = factor(
           if_else(month %in% 5:9, "summer", "winter")))

pd_month = WaterTemp_Summaries %>%
  clean_names() %>%
  filter(location == "Powerdale Fish ladder") %>%
  mutate(month = as.numeric(month))

pd_month_covs = pd_month %>%
  left_join(airtemp_month) %>%
  left_join(tucker_month) %>%
  left_join(swe_month)  %>%
  mutate(air_ant_c = lag(airtemp_c),
         melt_ant = lag(swe_melt),
         season = factor(
           if_else(month %in% 5:9, "summer", "winter")))

mod_mf_month = gam(temp_avg ~ s(month, bs = "cc", k = 8)+
                     airtemp_c:swe_avg+
                     airtemp_c +
                     #swe_melt +
                     log_flow_anom:season,
                   data = mf_month_covs,
                   method = "REML",
                   knots = list(month = c(0.5, 12.5)))

AIC(mod_mf_month)
summary(mod_mf_month)
plot(mod_mf_month)

mod_tc_month = gam(temp_avg ~ s(month, bs = "cc", k = 8)+
                     airtemp_c:swe_avg +
                     airtemp_c +
                     swe_melt +
                     log_flow_anom:season,
                   data = tc_month_covs,
                   method = "REML",
                   knots = list(month = c(0.5, 12.5)))
AIC(mod_tc_month)
summary(mod_tc_month)
plot(mod_tc_month)

mod_pd_month = gam(temp_avg ~ s(month, bs = "cc", k = 8)+
                     airtemp_c:swe_avg +
                     airtemp_c +
                     #swe_melt +
                   log_flow_anom:season,
                   data = pd_month_covs,
                   method = "REML",
                   knots = list(month = c(0.5, 12.5)))

AIC(mod_pd_month)
summary(mod_pd_month)
plot(mod_pd_month)

#By AIC, these are the most supported models
#for all three models, conduct obs. v predicted on temperature anomalies.
temp_anom <- bind_rows(
  wf_month_covs %>%
    mutate(
      location = "WF",
      pred = predict(mod_wf_month, newdata = wf_month_covs)
    ),
  mf_month_covs %>%
    mutate(
      location = "MF",
      pred = predict(mod_mf_month, newdata = mf_month_covs)
    ),
  tc_month_covs %>%
    mutate(
      location = "TC",
      pred = predict(mod_tc_month, newdata = tc_month_covs)
    )
) %>%
  filter(!is.na(temp_avg), !is.na(pred)) %>%
  group_by(location, month) %>%
  mutate(
    obs_anom = temp_avg - mean(temp_avg),
    pred_anom = pred - mean(pred),
    error_anom = pred_anom - obs_anom
  ) %>%
  ungroup()

temp_anom %>%
  ggplot(aes(x = obs_anom, y = pred_anom,
             color = factor(month))) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed") +
  geom_hline(yintercept = 0, alpha = .3) +
  geom_vline(xintercept = 0, alpha = .3) +
  geom_point(size = 2, alpha = .8) +
  facet_wrap(~ location) +
  coord_equal() +
  labs(
    x = "Observed temperature anomaly (°C)",
    y = "Predicted temperature anomaly (°C)",
    color = "Month"
  ) +
  theme_bw() +
  theme(text = element_text(family = "serif"))

temp_anom %>%
  group_by(location) %>%
  summarise(
    n = n(),
    RMSE = sqrt(mean(error_anom^2)),
    MAE = mean(abs(error_anom)),
    R2_anom = 1 - sum(error_anom^2) / sum(obs_anom^2),
    cor_anom = cor(obs_anom, pred_anom),
    sd_obs = sd(obs_anom),
    sd_pred = sd(pred_anom),
    sd_ratio = sd_pred / sd_obs,
    .groups = "drop"
  )

temp_anom %>%
  mutate(date = lubridate::make_date(year, month, 1)) %>%
  ggplot(aes(x = date)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(aes(y = pred_anom, color = "Predicted")) +
  geom_point(aes(y = obs_anom, color = "Observed")) +
  facet_wrap(~ location, ncol = 1) +
  scale_color_manual(
    values = c("Observed" = "black",
               "Predicted" = "steelblue")
  ) +
  labs(
    x = NULL,
    y = "Temperature anomaly (°C)",
    color = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "top",
    text = element_text(family = "serif")
  )

View(temp_anom %>%
  group_by(location, month) %>%
  summarise(
    n = n(),
    RMSE = sqrt(mean(error_anom^2)),
    R2_anom = 1 - sum(error_anom^2) / sum(obs_anom^2),
    cor_anom = cor(obs_anom, pred_anom),
    sd_obs = sd(obs_anom),
    sd_pred = sd(pred_anom),
    sd_ratio = sd_pred / sd_obs,
    .groups = "drop"
  ))

#predict across the period of record ####
hr_temp_preds = airtemp_month %>%
  left_join(swe_month) %>%
  left_join(tucker_month) %>%
  mutate(season = factor(
    if_else(month %in% 5:9, "summer", "winter"))) %>%
  filter(!is.na(airtemp_c), !is.na(swe_melt)) %>%
  mutate(pred_wf_temp_c = predict(mod_wf_month, .),
         pred_mf_temp_c = predict(mod_mf_month, .),
         pred_ef_temp_c = predict(mod_tc_month, .),
         pred_ms_temp_c = predict(mod_pd_month, .))

save(hr_temp_preds, file =  "output/hoodr_temp_preds_93-24.rda")

#
hr_temp_preds %>%
  pivot_longer(
    cols = starts_with("pred_"),
    names_to = "location",
    values_to = "temp_c") %>%
  group_by(location, year) %>%
  summarise(max_temp_c = max(temp_c),
            .groups = 'drop') %>%
  mutate(date = make_date(year,1,1)) %>%
  ggplot()+
  geom_line(aes(x = date, y = max_temp_c, color = location))

#Figures
#trends in max avg month temperature
hr_temp_preds %>%
  pivot_longer(
    cols = starts_with("pred_"),
    names_to = "location",
    values_to = "temp_c") %>%
  group_by(location, year) %>%
  summarise(max_temp_c = max(temp_c),
            .groups = 'drop') %>%
  mutate(date = make_date(year,1,1)) %>%
  ggplot()+
  geom_line(aes(x = date, y = max_temp_c, color = location))


hr_temp_preds_long <- hr_temp_preds %>%
  mutate(date = make_date(year, month, 1)) %>%
  select(date, year, month,
         pred_wf_temp_c, pred_mf_temp_c,
         pred_ef_temp_c, pred_ms_temp_c) %>%
  pivot_longer(
    cols = starts_with("pred_"),
    names_to = "location",
    values_to = "temp_c"
  ) %>%
  mutate(
    location = dplyr::recode(location,
                      pred_wf_temp_c = "West Fork",
                      pred_mf_temp_c = "Middle Fork",
                      pred_ef_temp_c = "East Fork",
                      pred_ms_temp_c = "Mainstem"))

ggplot(hr_temp_preds_long, aes(x = date, y = temp_c)) +
  geom_line() +
  facet_wrap(~ location, ncol = 1, scales = "fixed") +
  labs(
    x = NULL,
    y = "Predicted temperature (°C)"
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    strip.background = element_blank()
  )
