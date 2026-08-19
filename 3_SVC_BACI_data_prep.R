##########################################################
## Spring Valley data prep for BACI model
## Date created : 12/12/2025
##########################################################

# load libraries
require(ggplot2)
require(dplyr)
require(tidyr)
require(lme4)
require(emmeans)


################################
## Prepare data for BACI model
###############################

#############################################################
# spring valley 2015 data
#############################################################


svc_2015_all = read.csv("Spring_Valley/svc_2015_DO_Q_temp_clean_V2.csv")



##############################################################################
## Add Before/After term for each site for seasonal analysis
##############################################################################

## response dates were generated from the changepoint analysis script
## not all sites will be included in BACI analysis due to inconsistent data quality at some sites

# create blank columns
svc_2015_all$period = ""
svc_2015_all$site_type = ""

# SVC2 -- streamflow response period for full season: 8/5 - 10/22

#after period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC2" &
        Date >= as.Date("2015-08-02") &
        Date <= as.Date("2015-10-22") ,"after",
      period
    )
  )

#before period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC2" &
        Date < as.Date("2015-08-02"),"before",
      period
    )
  )


########################
# SVC6 -- streamflow response period for full season: 8/14 - 10/22
#after period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC6" &
        Date >= as.Date("2015-08-14") &
        Date <= as.Date("2015-10-22") ,"after",
      period
    )
  )

#before period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC6" &
        Date < as.Date("2015-08-14"),"before",
      period
    )
  )


#######################################################################
# SVC10 -- streamflow response period for full season: 8/30 - 10/24
#after period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC10" &
        Date >= as.Date("2015-08-30") &
        Date <= as.Date("2015-10-24") ,"after",
      period
    )
  )

#before period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC10" &
        Date < as.Date("2015-08-30"),"before",
      period
    )
  )


#######################################################################
# SVC12 -- streamflow response period for full season: 9/5 - 10/24
#after period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC12" &
        Date >= as.Date("2015-09-05") &
        Date <= as.Date("2015-10-24") ,"after",
      period
    )
  )

#before period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC12" &
        Date < as.Date("2015-09-05"),"before",
      period
    )
  )



#######################################################################
# SVC14 -- streamflow response period for full season: 9/5 - 10/24
#after period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC14" &
        Date >= as.Date("2015-09-05") &
        Date <= as.Date("2015-10-24") ,"after",
      period
    )
  )

#before period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC14" &
        Date < as.Date("2015-09-05"),"before",
      period
    )
  )


#######################################################################
# SVC16 -- streamflow response period for full season: 9/7 - 10/24
# could not calculate individual campaigns for this site
#after period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC16" &
        Date >= as.Date("2015-09-07") &
        Date <= as.Date("2015-10-24") ,"after",
      period
    )
  )

#before period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "SVC16" &
        Date < as.Date("2015-09-07"),"before",
      period
    )
  )


####################################################################
## for control site, we will assign the before and after periods
## with the earliest and latest for all sites

svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "Control" &
        Date >= as.Date("2015-08-02") &
        Date <= as.Date("2015-10-24") ,"after",
      period
    )
  )

#before period
svc_2015_all <- svc_2015_all %>%
  mutate(
    period = if_else(
      site == "Control" &
        Date < as.Date("2015-08-02"),"before",
      period
    )
  )



##########################################################################
## site_type


svc_2015_all <- svc_2015_all %>%
  mutate(
    site_type = if_else(
      !is.na(period) & period != "",
      "impact",
      site_type
    )
  )

svc_2015_all <- svc_2015_all %>%
  mutate(
    site_type = if_else(
      site == "Control",
      "control",
      site_type
    ))


########################################################################
## remove any NA rows to exclude sites from BACI analysis

svc_2015_all_clean = svc_2015_all %>% filter(!is.na(site_type), site_type != "")





##########################################################################
# save cleaned up dataframe

write.csv(svc_2015_all_clean, "Spring_Valley/svc_2015_DO_Q_temp_clean_BACI_V2.csv")




####################################################################################
# Calculate average DO, q, and temp within response period at each site seasonally
#####################################################################################


svc_2015_seasonal = svc_2015_all_clean %>%
  filter(period == "after")%>%
  group_by(site) %>%
  summarise(
    # Calculate seasonal means
    seasonal_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    seasonal_DO        = mean(DO_mgL_10th_pct, na.rm = TRUE),
    seasonal_temp      = mean(max_tempC, na.rm = TRUE),
    
    # Calculate CORRECT seasonal Standard Error (SD / sqrt(n))
    seasonal_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    seasonal_se_temp      = sd(max_tempC, na.rm = TRUE) / sqrt(n()),
    seasonal_se_DO        = sd(DO_mgL_10th_pct, na.rm = TRUE) / sqrt(n())
  )

svc_2015_seasonal$dist = ""

svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(dist = ifelse(site == "res", 0, dist))


svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(dist = ifelse(site == "SVC10", 10, dist))

svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(dist = ifelse(site == "SVC2", 2, dist))

svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(dist = ifelse(site == "SVC6", 6, dist))

svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(dist = ifelse(site == "SVC12", 12, dist))

svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(dist = ifelse(site == "SVC14", 14, dist))

svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(dist = ifelse(site == "SVC16", 16, dist))

svc_2015_seasonal$dist = as.numeric(svc_2015_seasonal$dist)


svc_2015_seasonal = svc_2015_seasonal %>%
  mutate(seasonal_DO = ifelse(seasonal_DO == "NaN", "", seasonal_DO),
         seasonal_temp = ifelse(seasonal_temp == "NaN", "", seasonal_temp))

svc_2015_seasonal = svc_2015_seasonal %>%filter(site != "Control")

svc_2015_seasonal$seasonal_DO = as.numeric(svc_2015_seasonal$seasonal_DO)
svc_2015_seasonal$seasonal_temp = as.numeric(svc_2015_seasonal$seasonal_temp)

## manually calculate avg reservoir values for season
# 8/3/2015 - beginning of reservoir release

svc_2015_all %>% filter(site == "res" & jday %in% 215:300 )%>% 
  summarise(
    # Calculate seasonal means
    seasonal_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    seasonal_DO        = mean(DO_mgL_10th_pct, na.rm = TRUE),
    seasonal_temp      = mean(max_tempC, na.rm = TRUE),
    
    # Calculate CORRECT seasonal Standard Error (SD / sqrt(n))
    seasonal_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    seasonal_se_temp      = sd(max_tempC, na.rm = TRUE) / sqrt(n()),
    seasonal_se_DO        = sd(DO_mgL_10th_pct, na.rm = TRUE) / sqrt(n())
  )

#seasonal averages with (average SE)
# 18.26 l/s(0.88), 3.95 mg/L (0.21), 11.14 C (0.13)


svc_2015_seasonal = svc_2015_seasonal %>%
  bind_rows(
    data.frame(
      site = "res",
      dist = 0,
      seasonal_discharge = 18.26, 
      seasonal_temp = 11.14, 
      seasonal_DO = 3.95, 
      seasonal_se_discharge = 0.88,
      seasonal_se_temp = 0.13,
      seasonal_se_DO = 0.21))




# save seasonal averages
write.csv(svc_2015_seasonal, "Spring_Valley/Results/svc_2015_seasonal_avg_V2.csv")



####################################################################################
# Calculate average values at each site per period (before v after)
#####################################################################################
svc_2015_all_clean = read.csv("Spring_Valley/svc_2015_DO_Q_temp_clean_BACI_V2.csv")


svc_2015_period = svc_2015_all_clean %>%
  group_by(site, period) %>%
  summarise(
    # Calculate period means
    period_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    period_DO        = mean(DO_mgL_10th_pct, na.rm = TRUE),
    period_temp      = mean(max_tempC, na.rm = TRUE),
    
    # Calculate CORRECT period Standard Error (SD / sqrt(n))
    period_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    period_se_temp      = sd(max_tempC, na.rm = TRUE) / sqrt(n()),
    period_se_DO        = sd(DO_mgL_10th_pct, na.rm = TRUE) / sqrt(n())
  )

svc_2015_period$dist = ""
svc_2015_period$dist = as.numeric(svc_2015_period$dist)

svc_2015_period = svc_2015_period %>%filter(site != "Control")


svc_2015_period = svc_2015_period %>%
  mutate(dist = ifelse(site == "res", 0, dist))


svc_2015_period = svc_2015_period %>%
  mutate(dist = ifelse(site == "SVC10", 10, dist))

svc_2015_period = svc_2015_period %>%
  mutate(dist = ifelse(site == "SVC2", 2, dist))

svc_2015_period = svc_2015_period %>%
  mutate(dist = ifelse(site == "SVC6", 6, dist))

svc_2015_period = svc_2015_period %>%
  mutate(dist = ifelse(site == "SVC12", 12, dist))

svc_2015_period = svc_2015_period %>%
  mutate(dist = ifelse(site == "SVC14", 14, dist))

svc_2015_period = svc_2015_period %>%
  mutate(dist = ifelse(site == "SVC16", 16, dist))



svc_2015_period$period_DO = as.numeric(svc_2015_period$period_DO)
svc_2015_period$period_temp = as.numeric(svc_2015_period$period_temp)


svc_2015_period <- svc_2015_period %>%
  mutate(period_DO = ifelse(is.nan(period_DO), NA, period_DO),
         period_temp = ifelse(is.nan(period_temp), NA, period_temp))



## manually calculate avg reservoir values for season
# 8/3/2015 - beginning of reservoir release

svc_2015_all %>% filter(site == "res" & jday %in% 215:300 )%>% 
  summarise(
    # Calculate period means
    period_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    period_DO        = mean(DO_mgL_10th_pct, na.rm = TRUE),
    period_temp      = mean(max_tempC, na.rm = TRUE),
    
    # Calculate period Standard Error (SD / sqrt(n))
    period_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    period_se_temp      = sd(max_tempC, na.rm = TRUE) / sqrt(n()),
    period_se_DO        = sd(DO_mgL_10th_pct, na.rm = TRUE) / sqrt(n())
  )

## manually calculate avg reservoir values for season
# 8/3/2015 - prior to reservoir release

svc_2015_all %>% filter(site == "res" & jday %in% 175:215 )%>% 
  summarise(
    # Calculate period means
    period_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    period_DO        = mean(DO_mgL_10th_pct, na.rm = TRUE),
    period_temp      = mean(max_tempC, na.rm = TRUE),
    
    # Calculate period Standard Error (SD / sqrt(n))
    period_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    period_se_temp      = sd(max_tempC, na.rm = TRUE) / sqrt(n()),
    period_se_DO        = sd(DO_mgL_10th_pct, na.rm = TRUE) / sqrt(n())
  )

#period averages with (average SE)
# 18.26 l/s(0.88), 3.95 mg/L (0.21), 11.14 C (0.13)


svc_2015_period = svc_2015_period %>%
  bind_rows(
    data.frame(
      site = "res",
      dist = 0,
      period = "after",
      period_discharge = 18.26, 
      period_temp = 11.14, 
      period_DO = 3.95, 
      period_se_discharge = 0.88,
      period_se_temp = 0.13,
      period_se_DO = 0.21))


svc_2015_period = svc_2015_period %>%
  bind_rows(
    data.frame(
      site = "res",
      dist = 0,
      period = "before",
      period_discharge = 0.28, 
      period_temp = 27.9, 
      period_DO = 1.29, 
      period_se_discharge = 0.18,
      period_se_temp = 0.48,
      period_se_DO = 0.19))




# save period averages
write.csv(svc_2015_period, "Spring_Valley/Results/svc_2015_period_avg_V1.csv")








####################################################################################
# Calculate seasonal change per site
#####################################################################################

# 
# svc_2015_before_after = svc_2015_all_clean %>%
#   group_by(site, period)%>%
#   summarise(discharge = mean(discharge_cfs, na.rm = TRUE), DO = mean(DO_mgL, na.rm = TRUE), 
#             temp = mean(temp_C, na.rm = TRUE))
# 
# svc_2015_before_after  <- svc_2015_before_after  %>%
#   filter(!is.na(period)) %>%
#   pivot_wider(
#     names_from = period,
#     values_from = c(discharge, DO, temp))
# 
# 
# svc_2015_before_after<- svc_2015_before_after %>%
#   mutate(
#     d_discharge = discharge_after - discharge_before,
#     d_DO        = DO_after        - DO_before,
#     d_temp      = temp_after      - temp_before
#   )
# 
# 
# 
# 
# svc_2015_before_after$dist = ""
# 
# svc_2015_before_after$site = as.character(svc_2015_before_after$site)
# svc_2015_before_after$dist = as.numeric(svc_2015_before_after$dist)
# 
# svc_2015_before_after = svc_2015_before_after %>%
#   mutate(dist = ifelse(site == "SVC10", 10, dist))
# 
# svc_2015_before_after = svc_2015_before_after %>%
#   mutate(dist = ifelse(site == "SVC2", 2, dist))
# 
# svc_2015_before_after = svc_2015_before_after %>%
#   mutate(dist = ifelse(site == "SVC6", 6, dist))
# 
# svc_2015_before_after = svc_2015_before_after %>%
#   mutate(dist = ifelse(site == "SVC12", 12, dist))
# 
# svc_2015_before_after = svc_2015_before_after %>%
#   mutate(dist = ifelse(site == "SVC14", 14, dist))
# 
# svc_2015_before_after = svc_2015_before_after %>%
#   mutate(dist = ifelse(site == "SVC16", 16, dist))
# 
# 
# 
# View(svc_2015_before_after)
# 



