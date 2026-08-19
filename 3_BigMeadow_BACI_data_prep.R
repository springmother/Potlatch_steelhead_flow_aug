##########################################################
## Big Medow data prep for BACI model
## Date created : 12/12/2025
##########################################################

# load libraries
require(ggplot2)
require(dplyr)
require(tidyr)
require(lme4)
require(emmeans)
require(lubridate)
require(stringr)
################################
## Prepare data for BACI model
###############################

################################################################################

# Meadow Creek data

all_data_meadow = read.csv("all_data_cleaned_meadow.csv")




# transform columns
all_data_meadow_cleaned <- all_data_meadow %>%
  pivot_longer(
    cols = -c(date, jday, year),
    names_to = c("site", ".value"),
    names_pattern = "^([^_]+)_(.+)$"
  )


# remove NAs
all_data_meadow_cleaned= all_data_meadow_cleaned %>% filter(!is.na(site), site != "")



###########################################
# Daily statitics 
############################################

all_data_meadow_cleaned$Date = as.Date(all_data_meadow_cleaned$date)


## Convert cfs to L/second

all_data_meadow_cleaned$q_Ls = all_data_meadow_cleaned$q*28.3168


all_data_meadow_cleaned= all_data_meadow_cleaned %>%
  group_by(site, jday, Date, year)%>%
summarise(
          avg_discharge_Ls = mean(q_Ls), sd_discharge_Ls = sd(q_Ls), se_discharge_Ls = sd_discharge_Ls/sqrt(n()),
          avg_temp = mean(temp),max_temp = max(temp), min_temp = min(temp), sd_temp = sd(temp), se_temp = sd_temp/sqrt(n()),
          avg_DO = mean(DO_ppm), min_DO = min(DO_ppm))


# remove sites that we won't be analyzing
all_data_meadow_cleaned= all_data_meadow_cleaned %>%  filter(!site %in% c("s1", "s2", "wwtp"))
all_data_meadow_cleaned= all_data_meadow_cleaned %>%  filter(site != "h4")




##############################################################################
## Add Before/After term for each site
##############################################################################

## response dates were generated from the changepoint analysis script

# create blank columns
all_data_meadow_cleaned$period = ""
all_data_meadow_cleaned$site_type = ""

# h2 -- streamflow response period for full season: 8/5 - 10/22

#after period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h2" &
        Date >= as.Date("2012-08-10") &
        Date <= as.Date("2012-08-15") ,"after",
      period
    )
  )

#before period (same length as "after" period)
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h2" &
        Date >= as.Date("2012-08-04") &
        Date <= as.Date("2012-08-09"),"before",
      period
    )
  )


########################
# h6 -- streamflow response period for full season: 8/14 - 10/22
#after period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h6" &
        Date >= as.Date("2012-08-11") &
        Date <= as.Date("2012-08-15") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h6" &
        Date >= as.Date("2012-08-06") &
        Date <= as.Date("2012-08-10") ,"before",
      period
    )
  )


# 2013
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h6" &
        Date >= as.Date("2013-08-13") &
        Date <= as.Date("2013-08-16") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h6" &
        Date >= as.Date("2013-08-09") &
        Date <= as.Date("2013-08-12") ,"before",
      period
    )
  )


#######################################################################
# h8 -- streamflow response period for full season: 8/30 - 10/24
#after period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h8" &
        Date >= as.Date("2012-08-11") &
        Date <= as.Date("2012-08-16") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h8" &
        Date >= as.Date("2012-08-05") &
        Date <= as.Date("2012-08-10") ,"before",
      period
    )
  )



# 2013
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h8" &
        Date >= as.Date("2013-08-14") &
        Date <= as.Date("2013-08-16") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h8" &
        Date >= as.Date("2013-08-11") &
        Date <= as.Date("2013-08-13") ,"before",
      period
    )
  )

#######################################################################
# h10-- streamflow response period for full season: 9/5 - 10/24
#after period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h10" &
        Date >= as.Date("2012-08-13") &
        Date <= as.Date("2012-08-16") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h10" &
        Date >= as.Date("2012-08-09") &
        Date <= as.Date("2012-08-12"),"before",
      period
    )
  )



# 2013
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h10" &
        Date >= as.Date("2013-08-14") &
        Date <= as.Date("2013-08-17") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "h10" &
        Date >= as.Date("2013-08-10") &
        Date <= as.Date("2013-08-13") ,"before",
      period
    )
  )
####################################################################
## for control site, we will assign the before and after periods
## with the earliest and latest for all sites

all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "wflb" &
        Date >= as.Date("2012-08-10") &
        Date <= as.Date("2012-08-16") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "wflb" &
        Date >= as.Date("2012-08-03") &
        Date <= as.Date("2012-08-09"),"before",
      period
    )
  )

# 2013
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "wflb" &
        Date >= as.Date("2013-08-13") &
        Date <= as.Date("2013-08-17") ,"after",
      period
    )
  )

#before period
all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    period = if_else(
      site == "wflb" &
        Date >= as.Date("2013-08-08") &
        Date <= as.Date("2013-08-12") ,"before",
      period
    )
  )

##########################################################################
## site_type


all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    site_type = if_else(
      !is.na(period) & period != "",
      "impact",
      site_type
    )
  )

all_data_meadow_cleaned <- all_data_meadow_cleaned %>%
  mutate(
    site_type = if_else(
      site == "wflb" ,
      "control",
      site_type
    ))


all_data_meadow_cleaned



########################################################################
## remove NA rows for BACI prep

all_data_meadow_cleaned = all_data_meadow_cleaned %>% filter(!is.na(site_type), site_type != "")

all_data_meadow_cleaned = all_data_meadow_cleaned %>% filter(!is.na(period), period != "")

##########################################################################
# save cleaned up dataframe

write.csv(all_data_meadow_cleaned, "Big_Meadow/all_data_meadow_cleaned_BACI_V2.csv")




####################################################################################
# Calculate average values at each site seasonally
#####################################################################################
all_data_meadow_cleaned = read.csv("all_data_meadow_cleaned_BACI_V2.csv")

all_data_meadow_cleaned_seasonal = all_data_meadow_cleaned %>%
  filter(period == "after")%>%
  group_by(site, year) %>%
  summarise(
    # Calculate seasonal means
    seasonal_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    seasonal_temp      = mean(max_temp, na.rm = TRUE),
    seasonal_sd_discharge = sd(avg_discharge_Ls, na.rm = TRUE),
    seasonal_sd_temp      = sd(max_temp, na.rm = TRUE),
    n = n(),
    
    # Calculate seasonal Standard Error (SD / sqrt(n))
    seasonal_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    seasonal_se_temp      = sd(max_temp, na.rm = TRUE) / sqrt(n()))

all_data_meadow_cleaned_seasonal$dist = ""
all_data_meadow_cleaned_seasonal$dist = as.numeric(all_data_meadow_cleaned_seasonal$dist)


all_data_meadow_cleaned_seasonal = all_data_meadow_cleaned_seasonal %>%
  mutate(dist = ifelse(site == "h10", 10, dist))

all_data_meadow_cleaned_seasonal = all_data_meadow_cleaned_seasonal %>%
  mutate(dist = ifelse(site == "h2", 2, dist))

all_data_meadow_cleaned_seasonal = all_data_meadow_cleaned_seasonal %>%
  mutate(dist = ifelse(site == "h6", 6, dist))

all_data_meadow_cleaned_seasonal = all_data_meadow_cleaned_seasonal %>%
  mutate(dist = ifelse(site == "h8", 8, dist))

all_data_meadow_cleaned_seasonal = all_data_meadow_cleaned_seasonal %>%
  mutate(dist = ifelse(site == "res", 0, dist))


## add avg seasonal res releases 


## manually calculate avg reservoir values for season
# 8/9/2015 - beginning of reservoir release

all_data_meadow_cleaned%>% filter(site == "res" & jday %in% 222:230 )%>% 
  group_by(site, year)%>%
  summarise(
    # Calculate seasonal means
    seasonal_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    seasonal_temp      = mean(max_temp, na.rm = TRUE),
    seasonal_sd_discharge = sd(avg_discharge_Ls, na.rm = TRUE),
    seasonal_sd_temp      = sd(max_temp, na.rm = TRUE),
    
    # Calculate CORRECT seasonal Standard Error (SD / sqrt(n))
    seasonal_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    seasonal_se_temp      = sd(max_temp, na.rm = TRUE) / sqrt(n())
  )


all_data_meadow_cleaned_seasonal = all_data_meadow_cleaned_seasonal %>%
  bind_rows(
    data.frame(
      site = "res",
      dist = 0,
      year = c(2012, 2013), 
      seasonal_discharge = c(0.265*28.3168,0.21*28.3168), 
      seasonal_se_discharge = c(0.848, 0.771), 
      seasonal_temp = c(12.8, NA), 
      seasonal_se_temp = c(0.316, NA)))


# save seasonal averages
write.csv(all_data_meadow_cleaned_seasonal, "Big_Meadow/Results/all_meadow_seasonal_avg_V2.csv")





####################################################################################
# Calculate average values at each site per period (before v after)
#####################################################################################
all_data_meadow_cleaned = read.csv("all_data_meadow_cleaned_BACI_V2.csv")

all_data_meadow_cleaned_period = all_data_meadow_cleaned %>%
  filter(site_type== "impact")%>% # remove control sites since we're ignoring these in our analysis
  group_by(site, year, period) %>%
  summarise(
    # Calculate means, se, sd
    period_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    period_temp      = mean(max_temp, na.rm = TRUE),
    period_sd_discharge = sd(avg_discharge_Ls, na.rm = TRUE),
    period_sd_temp      = sd(max_temp, na.rm = TRUE),
    n = n(),
    
    # Calculate Standard Error (SD / sqrt(n))
    period_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    period_se_temp      = sd(max_temp, na.rm = TRUE) / sqrt(n()))

all_data_meadow_cleaned_period$dist = ""
all_data_meadow_cleaned_period$dist = as.numeric(all_data_meadow_cleaned_period$dist)


all_data_meadow_cleaned_period = all_data_meadow_cleaned_period %>%
  mutate(dist = ifelse(site == "h10", 10, dist))

all_data_meadow_cleaned_period = all_data_meadow_cleaned_period %>%
  mutate(dist = ifelse(site == "h2", 2, dist))

all_data_meadow_cleaned_period = all_data_meadow_cleaned_period %>%
  mutate(dist = ifelse(site == "h6", 6, dist))

all_data_meadow_cleaned_period = all_data_meadow_cleaned_period %>%
  mutate(dist = ifelse(site == "h8", 8, dist))

all_data_meadow_cleaned_period = all_data_meadow_cleaned_period %>%
  mutate(dist = ifelse(site == "res", 0, dist))


## add avg period res releases 


## manually calculate avg reservoir values for each period
# 8/9/2015 - beginning of reservoir release

all_data_meadow_cleaned%>% filter(site == "res" & jday %in% 222:230 )%>% 
  group_by(site, year)%>%
  summarise(
    # Calculate period means
    period_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    period_temp      = mean(max_temp, na.rm = TRUE),
    period_sd_discharge = sd(avg_discharge_Ls, na.rm = TRUE),
    period_sd_temp      = sd(max_temp, na.rm = TRUE),
    
    # Calculate CORRECT period Standard Error (SD / sqrt(n))
    period_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    period_se_temp      = sd(max_temp, na.rm = TRUE) / sqrt(n())
  )

# release values 
all_data_meadow_cleaned_period = all_data_meadow_cleaned_period %>%
  bind_rows(
    data.frame(
      site = "res",
      period = "after",
      dist = 0,
      year = c(2012, 2013), 
      period_discharge = c(0.265*28.3168,0.21*28.3168), 
      period_se_discharge = c(0.848, 0.771), 
      period_temp = c(12.8, NA), 
      period_se_temp = c(0.316, NA)))


## manually calculate avg reservoir values for each period

# jday 212 - 221 to match release periods

all_data_meadow_cleaned%>% filter(site == "res" & jday %in% 212:221 )%>% 
  group_by(site, year)%>%
  summarise(
    # Calculate period means
    period_discharge = mean(avg_discharge_Ls, na.rm = TRUE),
    period_temp      = mean(max_temp, na.rm = TRUE),
    period_sd_discharge = sd(avg_discharge_Ls, na.rm = TRUE),
    period_sd_temp      = sd(max_temp, na.rm = TRUE),
    
    # Calculate SE
    period_se_discharge = sd(avg_discharge_Ls, na.rm = TRUE) / sqrt(n()),
    period_se_temp      = sd(max_temp, na.rm = TRUE) / sqrt(n())
  )

# "before" values 
all_data_meadow_cleaned_period = all_data_meadow_cleaned_period %>%
  bind_rows(
    data.frame(
      site = "res",
      period = "before",
      dist = 0,
      year = c(2012, 2013), 
      period_discharge = c(1.88, 6.16), 
      period_se_discharge = c(0.314, 0.161), 
      period_temp = c(15, NA), 
      period_se_temp = c(0.176, NA)))

# save seasonal averages
write.csv(all_data_meadow_cleaned_period, "Results/all_meadow_before_after_avg_V1.csv")





# 
# 
# 
# 
# all_data_meadow_cleaned %>% filter(year == "2012") %>%
#   ggplot(aes(x = period, y = avg_discharge_Ls, color = period)) +
#   geom_boxplot()
# 
# 
# 
ggplot(bm_2012, aes(x = period, y = max_temp)) +
  geom_jitter(aes(color = site), width = 0.1, alpha = 0.6, size = 5) +
  geom_pointrange(data = emm_df_temp,
                  aes(y = emmean, ymin = lower.CL, ymax = upper.CL),
                  size = 1, linewidth = 1.2) +
  theme_bw()

