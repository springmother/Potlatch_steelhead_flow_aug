########################################
## Spring Valley Creek data cleaning
## Date created: 12/9/2025
#######################################

###############################################################################
## NOTE: This code was re-built on 2/2/2026 to calculate different daily stats
##       including max daily temp, 10th percentile DO, etc. 
###############################################################################


library(ggplot2)
library(tidyr)
library(dplyr)
library(lubridate)


########################################################
## 2015 data processing
########################################################



####################
## Flow
####################

# Import 2015 data
svc_2015_flow = read.csv("Spring_Valley/2015_flow_data.csv")
svc_2015_flow$Date = mdy_hm(svc_2015_flow$Date)
svc_2015_flow$Date = as.Date(svc_2015_flow$Date) # convert to daily (no times)
svc_2015_flow$jday = yday(svc_2015_flow$Date)
svc_2015_flow$year = year(svc_2015_flow$Date)
svc_2015_flow = svc_2015_flow %>% filter(year == 2015) # remove 2016 recors - a few 2016 rows from Jan were included 

#### Pivot to long format

svc_2015_flow <- svc_2015_flow %>%
  pivot_longer(
    cols = c(-Date, -jday, -year),     # keep all non-site columns
    names_to = "site",     # new column with site IDs
    values_to = "discharge_cfs", 
    names_transform = list(site = ~ sub("_q$", "", .x)) # removes suffix
  )

### convert to L/s
svc_2015_flow$discharge_Ls = svc_2015_flow$discharge_cfs*28.3168

svc_2015_flow = svc_2015_flow %>% select(-discharge_cfs) # remove cfs column

## Daily statistics

svc_2015_flow = svc_2015_flow %>%
  group_by(site, year, jday, Date) %>%
  summarise(n = n(),
    avg_discharge_Ls = mean(discharge_Ls, na.rm = TRUE), sd_discharge_Ls = sd(discharge_Ls, na.rm = TRUE), se_discharge_Ls = sd_discharge_Ls/sqrt(n))

################################################################################



####################
## DO (both years)
####################
svc_DO = read.csv("Spring_Valley/DO_all.csv")
svc_DO$Date = ymd(svc_DO$Date)
svc_DO$year = year(svc_DO$Date)
svc_DO$jday = yday(svc_DO$Date)


## Pivot long format

# DO data for 2015 only
svc_2015_DO <- svc_DO%>% filter(year == 2015)%>%
  pivot_longer(
    cols = c(-Date, -jday,-year),     # keep all non-site columns
    names_to = "site",     # new column with site IDs
    values_to = "DO_mgL", 
    names_transform = list(site = ~ sub("_do$", "", .x)) # removes suffix
  )

# change reservoir site name
svc_2015_DO = svc_2015_DO %>% mutate(site = if_else(site == "Flume", "res", site))


## Daily statistics


svc_2015_DO = svc_2015_DO %>%
  group_by(site, year, jday, Date) %>%
  summarise(n = n(),
            avg_DO_mgL = mean(DO_mgL, na.rm = TRUE), min_DO_mgL = min(DO_mgL, na.rm = TRUE), 
            DO_mgL_10th_pct = quantile(DO_mgL, 0.1, na.rm = TRUE), # 10th percentile of daily DO to exclude any extraneously low values
            DO_mgL_20th_pct = quantile(DO_mgL, 0.2, na.rm = TRUE), # 20th percentile
            sd_DO_mgL = sd(DO_mgL, na.rm = TRUE), se_DO_mgL = sd_DO_mgL/sqrt(n))




################################################################################

####################
## Temp
####################

# 2015
svc_temp_2015 = read.csv("Spring_Valley/svc_temp_2015.csv")
svc_temp_2015$Date = mdy(svc_temp_2015$Date)
svc_temp_2015$year = year(svc_temp_2015$Date)
svc_temp_2015$jday = yday(svc_temp_2015$Date)

## Daily statistics

svc_temp_2015 = svc_temp_2015 %>% group_by(Date, site, year, jday) %>%
 summarise(n = n(),
   avg_tempC = mean(temp_C, na.rm  = TRUE), max_tempC = max(temp_C, na.rm = TRUE), min_tempC = min(temp_C, na.rm = TRUE), 
   sd_tempC = sd(temp_C, na.rm = TRUE), se_tempC = sd_tempC/sqrt(n))



################################################################################

# merge all data

svc_2015_all <- svc_2015_flow %>% full_join(svc_2015_DO, by = c("Date","year", "jday", "site"))

svc_2015_all <- svc_2015_all %>% full_join(svc_temp_2015, by = c("Date","year", "jday", "site"))

svc_2015_all = svc_2015_all %>% select(-n, -n.x, -n.y)

# write to drive
write.csv(svc_2015_all, "Spring_Valley/svc_2015_DO_Q_temp_clean_V2.csv")




########################################################
## 2016 data processing
########################################################


####################
## Flow
####################

svc_2016_flow = read.csv("Spring_Valley/2016_flow.csv")
svc_2016_flow$Date = mdy_hm(svc_2016_flow$Date)
svc_2016_flow$Date = as.Date(svc_2016_flow$Date)
svc_2016_flow$jday = yday(svc_2016_flow$Date)
svc_2016_flow$year = year(svc_2016_flow$Date)
svc_2016_flow = svc_2016_flow %>% filter(year == 2016)

# pivot data

svc_2016_flow<- svc_2016_flow %>%
  pivot_longer(
    cols = c(-Date, -jday, -year),     # keep all non-site columns
    names_to = "site",     # new column with site IDs
    values_to = "discharge_cfs", 
    names_transform = list(site = ~ sub("_q$", "", .x)) # removes suffix
  )



### convert to L/s
svc_2016_flow$discharge_Ls = svc_2016_flow$discharge_cfs*28.3168

svc_2016_flow = svc_2016_flow %>% select(-discharge_cfs) # remove cfs column

## Daily statistics

svc_2016_flow = svc_2016_flow %>%
  group_by(site, year, jday, Date) %>%
  summarise(n = n(),
            avg_discharge_Ls = mean(discharge_Ls, na.rm = TRUE), sd_discharge_Ls = sd(discharge_Ls, na.rm = TRUE), se_discharge_Ls = sd_discharge_Ls/sqrt(n))



# change site names

svc_2016_flow= svc_2016_flow %>% mutate(site = if_else(site == "Upper.BBC", "Upper_BBC", site))
svc_2016_flow = svc_2016_flow %>% mutate(site = if_else(site == "Lower.BBC", "Lower_BBC", site))
svc_2016_flow = svc_2016_flow %>% mutate(site = if_else(site == "Above.Reservoir", "Above_res", site))



##########################################################################

####################
## Temp
####################

svc_temp_2016 = read.csv("Spring_Valley/svc_temp_2016.csv")

# remove NAs that were imported
svc_temp_2016 = svc_temp_2016 %>% filter(!is.na(Date))
svc_temp_2016 = svc_temp_2016 %>% filter(Date != "")

svc_temp_2016$Date = mdy_hm(svc_temp_2016$Date)
svc_temp_2016$Date = as.Date(svc_temp_2016$Date)
svc_temp_2016$year = year(svc_temp_2016$Date)
svc_temp_2016$jday = yday(svc_temp_2016$Date)

str(svc_temp_2016)


## need to pivot 2016 temp data

svc_temp_2016 <- svc_temp_2016%>%
  pivot_longer(
    cols = c(-Date, -jday, -year),     # keep all non-site columns
    names_to = "site",     # new column with site IDs
    values_to = "temp_C", 
    names_transform = list(site = ~ sub("_temp$", "", .x)) # removes suffix
  )

# Daily statistics

svc_temp_2016 = svc_temp_2016 %>% group_by(Date, site, year, jday) %>%
  summarise(n = n(),
            avg_tempC = mean(temp_C, na.rm  = TRUE), max_tempC = max(temp_C, na.rm = TRUE), min_tempC = min(temp_C, na.rm = TRUE), 
            sd_tempC = sd(temp_C, na.rm = TRUE), se_tempC = sd_tempC/sqrt(n))



View(svc_temp_2016)

svc_temp_2016 = svc_temp_2016 %>%
  mutate(site = ifelse(site == "SVC0", "res", site))

#############################################################################

####################
## DO
####################

svc_2016_DO <- svc_DO%>% filter(year == 2016)%>%
  pivot_longer(
    cols = c(-Date, -jday,-year),     # keep all non-site columns
    names_to = "site",     # new column with site IDs
    values_to = "DO_mgL", 
    names_transform = list(site = ~ sub("_do$", "", .x)) # removes suffix
  )

# change reservoir site name
svc_2016_DO = svc_2016_DO %>% mutate(site = if_else(site == "Flume", "res", site))

# change site names so matching with all other dataframes
svc_2016_DO = svc_2016_DO %>%
  mutate(site = ifelse(site == "Control", "WFLBC", site))


## Daily statistics


svc_2016_DO = svc_2016_DO %>%
  group_by(site, year, jday, Date) %>%
  summarise(n = n(),
            avg_DO_mgL = mean(DO_mgL, na.rm = TRUE), min_DO_mgL = min(DO_mgL, na.rm = TRUE), 
            DO_mgL_10th_pct = quantile(DO_mgL, 0.1, na.rm = TRUE), # 10th percentile of daily DO to exclude any extraneously low values
            DO_mgL_20th_pct = quantile(DO_mgL, 0.2, na.rm = TRUE), # 20th percentile
            sd_DO_mgL = sd(DO_mgL, na.rm = TRUE), se_DO_mgL = sd_DO_mgL/sqrt(n))


###########################
# Merge all data
###########################

svc_2016_all <- svc_2016_flow %>% full_join(svc_2016_DO, by = c("year", "jday", "site", "Date"))

svc_2016_all <- svc_2016_all %>% full_join(svc_temp_2016, by = c("year", "jday", "site", "Date"))

View(svc_2016_all)


###################
## Data is missing for SVC12, 14, 16, middle bbc and above res data!! remove from table

# svc_2016_all <- svc_2016_all %>% filter(site != "SVC12")
# svc_2016_all <- svc_2016_all %>% filter(site != "SVC14")
# svc_2016_all <- svc_2016_all %>% filter(site != "SVC16")
svc_2016_all <- svc_2016_all %>% filter(site != "Above_res")
svc_2016_all <- svc_2016_all %>% filter(site != "Middle_BBC")


svc_2016_all = svc_2016_all %>% select(-n, -n.x, -n.y)


# write to drive
write.csv(svc_2016_all, "Spring_Valley/svc_2016_DO_Q_temp_clean_V2.csv")



