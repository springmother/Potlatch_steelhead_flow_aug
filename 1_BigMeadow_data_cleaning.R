###############################################
## Headwater Reservoir Flow Augmentation : Big Meadow
## Data Cleaning and Exploration
## By: Grace Peven 
## Date created: 11/11/2025
###############################################

# load packages
library(ggplot2)
library(tidyr)
library(dplyr)
library(lubridate)
require(grid)
require(gridExtra)

# set working directory
setwd() 




# prior to importing flow and temp data, I deleted the columns that did not 
# match between the years for easier binding in R. Original data can be found
# in Treasure, 2014 UI thesis


#################################################
# read in all data
#################################################
flow_2012 = read.csv("flow_2012_all_sites.csv")
flow_2013 = read.csv("flow_2013_all_sites.csv")
temp_2012 = read.csv("temp_2012_all_sites.csv")
temp_2013 = read.csv("temp_2013_all_sites.csv")

# DO read in separately because weekly samples were not all 
# taken at same date/time

DO1 = read.csv("DO/DO_h2.csv")
DO2 = read.csv("DO/DO_h4.csv")
DO3 = read.csv("DO/DO_h6.csv")
DO4 = read.csv("DO/DO_h8.csv")
DO5 = read.csv("DO/DO_h10.csv")
DO6 = read.csv("DO/DO_res.csv")
DO7 = read.csv("DO/DO_wflb.csv")

DO_all = full_join(DO1, DO2, by = "date")
DO_all = full_join(DO_all, DO3, by = "date")
DO_all = full_join(DO_all, DO4, by = "date")
DO_all = full_join(DO_all, DO5, by = "date")
DO_all = full_join(DO_all, DO6, by = "date")
DO_all = full_join(DO_all, DO7, by = "date")



# recognize date field
flow_2012$date = mdy_hm(flow_2012$date)
flow_2013$date = mdy_hm(flow_2013$date)
temp_2012$date = mdy_hm(temp_2012$date)
temp_2013$date = mdy_hm(temp_2013$date)
DO_all$date = mdy_hm(DO_all$date)

#round date in DO dataset to nearest half hour to later match with other data

DO_all$date <- round_date(DO_all$date, "30 minutes")

#################################################
# merge flow data
#################################################

#h2 data isn't available for 2013, so create empty column
flow_2013$h2 = ""

flow_all = rbind(flow_2012, flow_2013)
  
# merge temp data  
temp_all = rbind(temp_2012, temp_2013)



#################################################
# clean up NAs and text values that should be zeros
#################################################

flow_all <- flow_all %>%
  mutate(across(where(is.character), ~ ifelse(. == "#N/A", "", .)))

flow_all <- flow_all %>%
  mutate(across(where(is.character), ~ ifelse(. == "#NUM!", 0, .)))

temp_all <- temp_all %>%
  mutate(across(where(is.character), ~ ifelse(. == "#N/A", "", .)))

temp_all <- temp_all %>%
  mutate(across(where(is.character), ~ ifelse(. == "#NUM!", 0, .)))

DO_all <- DO_all %>%
  mutate(across(where(is.character), ~ ifelse(. == "#N/A", "", .)))

DO_all <- DO_all %>%
  mutate(across(where(is.character), ~ ifelse(. == "#NUM!", 0, .)))

DO_all <- DO_all %>%filter(!if_all(everything(), is.na))


# convert back to numeric
flow_all <- flow_all %>%
  mutate(across(where(is.character), ~ as.numeric(.)))

temp_all <- temp_all %>%
  mutate(across(where(is.character), ~ as.numeric(.)))

DO_all <- DO_all %>%
  mutate(across(where(is.character), ~ as.numeric(.)))

## Rename columms

flow_all <- flow_all %>% 
  rename_with(~ paste0(., "_q"), -date)

temp_all <- temp_all %>% 
  rename_with(~ paste0(., "_temp"), -date)

#################################################
## Merge all datasets
#################################################


all_data = full_join(flow_all, temp_all, by = "date")
all_data = full_join(all_data, DO_all, by = "date")

# add in julian day

all_data$jday = yday(all_data$date)

# add year
all_data$year = year(all_data$date)



#################################################
# save data file
write.csv(all_data, "all_data_cleaned_meadow.csv")
#################################################




##########################################################
# Process DO data separately since the dates don't line up
##########################################################

# 
# DO_long <- DO_all %>%
#   pivot_longer(cols = -date, 
#                names_to = "site", 
#                values_to = "DO_ppm") %>%
#   mutate(date = as.POSIXct(date))
# 
# DO_long$year = year(DO_long$date)
# 
# DO_long$jday = yday(DO_long$date)
# 
# ggplot(DO_long, aes(x = factor(jday), y = DO_ppm)) +
#   geom_boxplot() +
#   labs(x = "Date", y = "DO (ppm)") +
#   theme_minimal()+
#   facet_wrap(~year, nrow = 2)+
#   ylim(0,15)+
#   geom_hline(yintercept = 6, color = "red", linetype = "dashed")+
#   geom_vline(xintercept = "222", color = "blue", lwd = 1.5)
# 
# ### By distance
# DO_long$dist = ""
# 
# DO_long = DO_long %>%
#   mutate(dist = ifelse(site == "h10_DO_ppm", 10, dist))
# 
# DO_long = DO_long %>%
#   mutate(dist = ifelse(site == "h2_DO_ppm", 2, dist))
# 
# DO_long = DO_long %>%
#   mutate(dist = ifelse(site == "h4_DO_ppm", 4, dist))
# 
# DO_long = DO_long %>%
#   mutate(dist = ifelse(site == "h6_DO_ppm", 6, dist))
# 
# DO_long = DO_long %>%
#   mutate(dist = ifelse(site == "h8_DO_ppm", 8, dist))
# 
# 
# ggplot(DO_long, aes(x = dist, y = DO_ppm)) +
#   geom_point() +
#   labs(x = "Date", y = "DO (ppm)") +
#   theme_minimal()+
#   facet_wrap(~year, nrow = 2)+
#   ylim(0,15)+
#   geom_hline(yintercept = 6, color = "red", linetype = "dashed")
# 
# 
# 
# # save data file
# write.csv(DO_long, "DO_cleaned_meadow.csv")
# #################################################


#DO_long = read.csv( "DO_cleaned_meadow.csv")



# Summarize DO data further for figures


DO_summary <- DO_long %>%
  group_by(dist, site, year) %>%
  summarise(mean_DO = mean(DO_ppm, na.rm = TRUE),
            se_DO = sd(DO_ppm, na.rm = TRUE) / sqrt(sum(!is.na(DO_ppm))),
            .groups = "drop") %>%
  mutate(year = as.factor(year))

DO_summary$dist = as.numeric(DO_summary$dist)




seasonal_DO_bm <- DO_summary %>%
  filter(dist != "") %>%
  ggplot(aes(dist, mean_DO, color = year, fill = year)) +
  geom_errorbar(aes(ymin = mean_DO - 1.96 * se_DO,
                    ymax = mean_DO + 1.96 * se_DO),
                width = 0.3, lwd = 0.75) +
  geom_line(lwd = 1.25) +
  geom_point(size = 3) +
  theme_classic() +
  scale_x_continuous(breaks = c(0, 2, 4, 6, 8, 10)) +
  theme(legend.position = c(0.15, 0.15),
        legend.background = element_rect(fill = "white", color = "black", linewidth = 0.3),
        legend.key = element_rect(fill = "white"),
        axis.text.x = element_text(size = 11, color = "black"),
        axis.text.y = element_text(size = 11, color = "black"),
        axis.title.x = element_text(size = 11, color = "black"),
        axis.title.y = element_text(size = 11, color = "black"),
        legend.text = element_text(size = 10, color = "black")) +
  ggtitle("(b)") +
  ylab("Average DO (ppm)") +
  xlab("Distance from reservoir (km)") +
  scale_color_manual(values = c("2012" = "#2C3E51", "2013" = "#1ABC9C")) +
  scale_fill_manual(values = c("2012" = "#2C3E50", "2013" = "#1ABC9C")) +
  labs(color = "Year", fill = "Year")+
  geom_hline(yintercept = 6, color = "red", linetype = "dashed", lwd = 1)

seasonal_DO_bm
