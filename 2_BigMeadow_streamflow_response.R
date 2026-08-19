############################################################
## Calculate streamflow response to campaigns: Big Meadow
## Date created: 12/4/2025
## By: Grace Peven
###########################################################

# the workflow is different for Big Meadow than for Spring Valley since
# data was in different format

# load packages
library(ggplot2)
library(tidyr)
library(dplyr)
library(lubridate)
require(grid)
require(gridExtra)

# set working directory
setwd() 


#############################################
# read in data 

all_data = read.csv("Big Meadow/all_data_cleaned_meadow.csv")

#############################################################################
## Calculate streamflow response for each campaign using the changepoint package

#install.packages("changepoint") # install package
require(changepoint)

#####################
# 2012 campaigns
######################

# first, we visually assessed the hydrograph to roughly estimate the time-period
# that streamflow is responding

M1_M2 = all_data %>% filter(year == 2012 & jday %in% 222:229)
M3 = all_data %>% filter(year == 2013 & jday %in% 223:230)


#############################################
# create streamflow vector for each campaign
############################################

# swap out monitoring station for each iteration

flow_M1M2 = M1_M2$h8_q
flow_M3 = M3$h6_q


#####################################
## Changepoint detection
#####################################
# set minimum 6 hours for segment creation and maximum number of changepoints
# as 4 (Q = changepoints +1)
# Max number of changepoints determined by number of campaigns in timeseries 
# window (each campaign will have 2 changepoints from rise and fall)

#####################################
# 2012
cp <- cpt.meanvar(
  flow_M1M2,
  method = "BinSeg",
  penalty = "BIC",
  minseglen = 12, 
  Q = 5)


# Extract changepoint indices
cp_indices <- cpts(cp)


########################################
#2013

cp_13 <- cpt.meanvar(
  flow_M3,
  method = "BinSeg",
  penalty = "BIC",
  minseglen = 12, 
  Q = 5)

cp_indices_13 <- cpts(cp_13)

###############################################
# 2. Convert changepoints into segment IDs
###############################################

#2012
n <- length(flow_M1M2)
segment_id <- rep(1:(length(cp_indices) + 1), 
                  times = diff(c(0, cp_indices, n)))

#2013 
n_13 <- length(flow_M3)
segment_id_13 <- rep(1:(length(cp_indices_13) + 1), 
                  times = diff(c(0, cp_indices_13, n_13)))


#######################################################
# 3. Combine with original data & compute segment means
#######################################################

#2012
flow_2012_segments <- data.frame(
  flow = M1_M2,
  segment = segment_id)

segment_summary_2012_h8 <- flow_2012_segments %>%     # change site label for each iteration
  group_by(segment) %>%
  summarize(
    site = "h8",                                    # change site label for each iteration
    start = min(flow.date),
    end = max(flow.date),
    length_hrs = (end - start)/3600,
    mean_flow = mean(flow.h8_q)                   # change site label for each iteration
  )

# Results table
segment_summary_2012_h8






# visualize results for each site
flow_2012_segments%>% filter(flow.year ==2012 & flow.jday %in% 222:229) %>%
  ggplot(aes(flow.date, flow.h10_q, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")

###########################################################################
# merge all summary tables together
###########################################################################

segment_summaries_2012_all_sites= rbind(segment_summary_2012_h2, 
                                        segment_summary_2012_h6,
                                        segment_summary_2012_h8,
                                        segment_summary_2012_h10)
                                
# filter relevant segments
segment_summaries_2012_all_sites$flow_response = ""

# rotate through sites and campaigns
segment_summaries_2012_all_sites = segment_summaries_2012_all_sites%>% 
  mutate(flow_response = ifelse(segment == 4 & site == "h8", "M2", flow_response))

segment_summaries_2012_all_sites =  segment_summaries_2012_all_sites%>% 
  filter(flow_response != "")

# add distance from reservoir
segment_summaries_2012_all_sites$distance= ""
segment_summaries_2012_all_sites = segment_summaries_2012_all_sites%>% 
  mutate(distance = ifelse( site == "h10", "10", distance))

segment_summaries_2012_all_sites$distance = as.numeric(segment_summaries_2012_all_sites$distance)

ggplot(segment_summaries_2012_all_sites, aes(distance, mean_flow, color = factor(flow_response)))+
    geom_line(lwd = 1.25)+
  geom_point(size = 3)+
  scale_color_manual(values = c("M1" = "purple", "M2" = "darkgreen"))

####################################################################

#2013
flow_2013_segments <- data.frame(
  flow = M3,
  segment = segment_id_13)

segment_summary_2013_h6 <- flow_2013_segments %>%
  group_by(segment) %>%
  summarize(
    site = "h6",
    start = min(flow.date),
    end = max(flow.date),
    length_hrs = (end - start)/3600,
    mean_flow = mean(flow.h6_q)
  )

# Results table 
segment_summary_2013_h8


flow_2013_segments%>% filter(flow.year ==2013 & flow.jday %in% 223:230) %>%
  ggplot(aes(flow.date, flow.h6_q, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")



segment_summaries_2013_all_sites= rbind( 
                                        segment_summary_2013_h6,
                                        segment_summary_2013_h8,
                                        segment_summary_2013_h10)


# filter relevant segments
segment_summaries_2013_all_sites$flow_response = ""

# rotate through sites and campaigns
segment_summaries_2013_all_sites = segment_summaries_2013_all_sites%>% 
  mutate(flow_response = ifelse(segment == 3 & site == "h6", "M3", flow_response))

segment_summaries_2013_all_sites =  segment_summaries_2013_all_sites%>% 
  filter(flow_response != "")

# add distance from reservoir
segment_summaries_2013_all_sites$distance= ""
segment_summaries_2013_all_sites = segment_summaries_2013_all_sites%>% 
  mutate(distance = ifelse( site == "h8", "8", distance))

segment_summaries_2013_all_sites$distance = as.numeric(segment_summaries_2013_all_sites$distance)


################################################################################
## combine both years
segment_summaries_all_years = rbind(segment_summaries_2012_all_sites, segment_summaries_2013_all_sites)

# add reservoir release values

segment_summaries_all_years  <- add_row(segment_summaries_all_years ,
              distance = 0,
              mean_flow = 0.21,
              flow_response = "M3")


#########################################################################
write.csv(segment_summaries_all_years, "downstream_responses_meadow.csv")
#########################################################################





############################################################################

################################################################
## Tag original data table with streamflow response from h10 site 
## above code needs to be run for h10 for the below code to work

# 2012
# filter the relevant segments 
flow_2012_segments = flow_2012_segments %>% filter(segment %in% 2:3) %>%
  rename(date = flow.date)


all_data <- all_data %>%
  left_join(flow_2012_segments %>% select(date, segment),
            by = "date")

# 2013

flow_2013_segments = flow_2013_segments %>% filter(segment ==2) %>%
  rename(date = flow.date)

all_data <- all_data %>%
  left_join(
    flow_2013_segments %>% select(date, seg_new = segment),
    by = "date"
  ) %>%
  mutate(
    segment = coalesce(seg_new, segment)   # replace only where seg_new exists
  ) %>%
  select(-seg_new)





################################################################
# save output
write.csv(all_data, "all_data_cleaned_meadow_V2.csv")
###############################################################



##############################################################
## Calculate lag time (how much time from when flow is released to downstream response)

# rotate through campaigns
# Get earliest timestamp where campaign == "M1"
t_campaign <- all_data %>%
  filter(campaign == "M3") %>%
  summarise(first_time = min(date, na.rm = TRUE)) %>%
  pull(first_time)

# Get earliest timestamp where flow_response == "M1"
t_flow <- all_data %>%
  filter(flow_response == "M3") %>%
  summarise(first_time = min(date, na.rm = TRUE)) %>%
  pull(first_time)

# Time difference
time_diff <- t_flow - t_campaign 
time_diff

# M1 = 89 hours
# M2 = 19.5 hours
# M3 = 53 hours







