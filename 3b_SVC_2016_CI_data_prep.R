##########################################################
## 2016:: Spring Valley data prep for CI model
## Date created : 01/08/2026
##########################################################

# load libraries
require(ggplot2)
require(dplyr)
require(tidyr)
require(lme4)
require(emmeans)


################################
## Prepare data for CI model
###############################


#############################################################
# spring valley 2016 data
#############################################################


svc_2016_all = read.csv("Spring_Valley/svc_2016_DO_Q_temp_clean_V2.csv")


# summarize data to daily averages


##############################################################################
## Tag "Response" Period for model and site type 
##############################################################################

## response dates were generated from the changepoint analysis script
## since we don't have "before" data for 2016, I will tag the records that 
## occur after the end of response period date for exclusion


# create blank columns
svc_2016_all$remove = ""
svc_2016_all$site_type = ""



##SVC2
# records to exclude after flow response period
svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site == "SVC2" &
        Date >= as.Date("2016-09-28"),"Y",
      remove
    ))



########################
##SVC4
# records to exclude after flow response period
svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site == "SVC4" &
        Date > as.Date("2016-09-29"),"Y",
      remove
    ))


#######################################################################
##SVC6
# records to exclude after flow response period
svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site == "SVC6" &
        Date > as.Date("2016-09-29"),"Y",
      remove
    ))


#######################################################################
##SVC8
# records to exclude after flow response period
svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site == "SVC8" &
        Date > as.Date("2016-09-30"),"Y",
      remove
    ))



#######################################################################
##SVC10
# records to exclude after flow response period
svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site == "SVC10" &
        Date > as.Date("2016-09-30"),"Y",
      remove
    ))


#######################################################################
##SVC16
# records to exclude after flow response period
svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site == "SVC18" &
        Date > as.Date("2016-10-03"),"Y",
      remove
    ))


#######################################################################
##SVC18
# records to exclude after flow response period
svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site == "SVC18" &
        Date > as.Date("2016-10-07"),"Y",
      remove
    ))



####################################################################
## for control sites, we will exclude the records where fall precip begins to influence streamflow

svc_2016_all <- svc_2016_all %>%
  mutate(
    remove = if_else(
      site %in%  c("WFLBC", "Upper_BBC", "Lower_BBC")&
        Date > as.Date("2016-09-29"),"Y",
      remove
    ))




##########################################################################
## site_type


# add site type
svc_2016_all <- svc_2016_all %>%
  mutate(
    site_type = if_else(
      site %in% c("SVC2", "SVC4", "SVC6", "SVC8", "SVC10", "SVC16", "SVC18") ,"impact",
      site_type
    ))


svc_2016_all <- svc_2016_all %>%
  mutate(
    site_type = if_else(
      site %in% c("WFLBC", "Lower_BBC", "Upper_BBC") ,"control",
      site_type
    ))





########################################################################
## Exclude rows for CI analysis

svc_2016_all_clean = svc_2016_all %>% filter(remove != "Y")

# keeping reservoir data for seasonal summaries below, but will remove prior to 
# CI analysis



##########################################################################
# save cleaned up dataframe

svc_2016_all_clean <- svc_2016_all_clean %>%
  mutate(across(where(is.numeric), ~if_else(is.finite(.), ., NA_real_)))

write.csv(svc_2016_all_clean, "Spring_Valley/svc_2016_DO_Q_temp_clean_CI_V2.csv")



View(svc_2016_all_clean)
####################################################################################
# Calculate average DO and temp within response period at each site seasonally
#####################################################################################




svc_2016_seasonal = svc_2016_all_clean %>%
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


svc_2016_seasonal$dist = ""


svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "res", 0, dist))

svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "SVC10", 10, dist))

svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "SVC2", 2, dist))

svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "SVC6", 6, dist))

svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "SVC4", 4, dist))

svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "SVC8", 8, dist))
svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "SVC16", 16, dist))

svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(dist = ifelse(site == "SVC18", 18, dist))

svc_2016_seasonal$dist = as.numeric(svc_2016_seasonal$dist)



svc_2016_seasonal = svc_2016_seasonal %>%
  mutate(seasonal_DO = ifelse(seasonal_DO == "NaN", "", seasonal_DO),
         seasonal_temp = ifelse(seasonal_temp == "NaN", "", seasonal_temp))

#svc_2016_seasonal = svc_2016_seasonal %>%filter(site != "Control")

svc_2016_seasonal$seasonal_DO = as.numeric(svc_2016_seasonal$seasonal_DO)
svc_2016_seasonal$seasonal_temp = as.numeric(svc_2016_seasonal$seasonal_temp)


View(svc_2016_seasonal)


# save seasonal averages
write.csv(svc_2016_seasonal, "Spring_Valley/Results/svc_2016_seasonal_avg_V2.csv")


