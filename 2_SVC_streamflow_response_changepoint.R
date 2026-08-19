############################################################
## Calculate streamflow response to campaigns: Spring Valley
## Date created: 12/10/2025
## By: Grace Peven
###########################################################



# load packages
library(ggplot2)
library(tidyr)
library(dplyr)
library(lubridate)
require(grid)
require(gridExtra)
library(changepoint)

# set working directory
setwd() 


######################################################################
## 2015
######################################################################


# read in data produced in 1_SVC_initial_data_cleaning.R
svc_2015_all = read.csv( "Spring_Valley/svc_2015_DO_Q_temp_clean.csv")

# limit to response time period
svc_2015_flow_campaigns = svc_2015_all %>% filter(jday %in% 215:300)

  
# remove SVC4 since discharge data is funky, no DO, and large temp data gap mid-summer
svc_2015_flow_campaigns = svc_2015_flow_campaigns %>% 
  filter(site != "SVC4")

#########################################################
## Calculate changepoints for each site
#########################################################


output <- list()
flow_segments_list <- list()

sites <- unique(svc_2015_flow_campaigns$site)

for (i in sites) {
  
  site_df <- svc_2015_flow_campaigns %>%
    filter(site == i) %>%
    arrange(Date)
  
  site_vec <- site_df$discharge_cfs
  n <- length(site_vec)
  
  cp <- cpt.meanvar(
    site_vec,
    method = "BinSeg",
    penalty = "BIC",
    minseglen = 12,
    Q = 8
  )
  
  cp_indices <- cpts(cp)
  
  segment_id <- rep(
    1:(length(cp_indices) + 1),
    times = diff(c(0, cp_indices, n))
  )
  
  flow_segments <- site_df %>%
    ungroup() %>%      
    mutate(
      flow_value = discharge_cfs,
      segment = segment_id
    )
  
  flow_segments_list[[i]] <- flow_segments
  
  segment_summary <- flow_segments %>%
    group_by(segment) %>%
    summarise(
      site = i,
      start = min(Date),
      end = max(Date),
      length_hrs = as.numeric(difftime(end, start, units = "hours")),
      mean_flow = mean(discharge_cfs, na.rm = TRUE),
      mean_DO   = mean(DO_mgL, na.rm = TRUE),
      mean_temp = mean(temp_C, na.rm = TRUE),
      .groups = "drop"
    )
  
  output[[i]] <- segment_summary
}


output_df <- bind_rows(output)


##############################################################################
# flow_segments_list$flow_value is the flow associated with each site with the 
# segment labeled. Visualize results and confirm which segments are associated 
# with each campaign
##############################################################################

#res
ggplot(flow_segments_list[[1]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC2")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")




#SVC2
ggplot(flow_segments_list[[2]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC2")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")



#SVC6
ggplot(flow_segments_list[[3]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC6")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")


#SVC8
ggplot(flow_segments_list[[4]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC8")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")

#SCV8 data is funky


#SVC10
ggplot(flow_segments_list[[5]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC10")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")

#SVC12
ggplot(flow_segments_list[[6]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC12")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")

#SVC14
ggplot(flow_segments_list[[7]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC14")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")

#SVC16
ggplot(flow_segments_list[[8]], aes(Date, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC16")+
  geom_point(data = flow_segments_list[[1]], aes(Date, flow_value), color = "red")



# "segment" responses to campaign for each campaign:
# SVC2:  SV1: 2, SV2: 4, SV3: 5, SV4:6, SV5:7
# SVC4: excluded
# SVC6:  SV1: 2, SV2: 4, SV3: 5, SV4:6, SV5:7
# SVC8:  excluded
# SVC10: SV1: 1, SV2: 3, SV3: NA, SV4:5, SV5:7
# SVC12: SV1: 1, SV2: 3, SV3: 4, SV4:5, SV5:8



# It is unclear how the stream responds to individual campaigns for these sites:
# SVC14, SVC16 
# I can include them in the overall seasonal analysis by recording their start
# and end dates and later summarizing




#############################################################################
## Filter for relevant segments associated with each campaign
#############################################################################
# filter relevant segments
output_df$flow_response = ""

# rotate through sites and campaigns replacing segment and site
output_df = output_df%>% 
  mutate(flow_response = ifelse(segment == 8 & site == "SVC12_q", "SV5", flow_response))

output_df=  output_df%>% 
  filter(flow_response != "")

# add distance from reservoir
output_df$distance= ""
output_df = output_df%>% 
  mutate(distance = ifelse( site == "SVC12_q", "12", distance))

output_df$distance = as.numeric(output_df$distance)


# add reservoir release values (cycle through campaigns) 
output_df  <- add_row(output_df ,
                      distance = 0,
                      mean_flow = 0.49,
                      flow_response = "SV5")



## save .csv
write.csv(output_df, "Results/downstream_responses_spring_valley_2015.csv")

















################################################################################
################################################################################














######################################################################
## 2016
######################################################################


# read in data produced in 1_SVC_initial_data_cleaning.R
svc_2016_all = read.csv( "Spring_Valley/svc_2016_DO_Q_temp_clean_V2.csv")

# rename for loop
svc_2016_flow_campaigns = svc_2016_all 

# filter out any NAs, otherwise the cpt function won't work

svc_2016_flow_campaigns <- svc_2016_flow_campaigns %>%
  filter(!is.na(avg_discharge_Ls))

str(svc_2016_flow_campaigns)



#########################################################
## Calculate changepoints for each site
#########################################################


output <- list()
flow_segments_list <- list()

sites <- unique(svc_2016_flow_campaigns$site)

for (i in sites) {
  
  site_df <- svc_2016_flow_campaigns %>%
    filter(site == i) %>%
    arrange(Date)
  
  site_vec <- site_df$avg_discharge_Ls
  n <- length(site_vec)
  
  minseglen <- 12
  max_Q <- max(1, floor(n / minseglen) - 1)
  
  cp <- cpt.meanvar(
    site_vec,
    method = "BinSeg",
    penalty = "BIC",
    minseglen = 12,
    Q = min(12, max_Q)
  )
  
  cp_indices <- cpts(cp)
  
  segment_id <- rep(
    1:(length(cp_indices) + 1),
    times = diff(c(0, cp_indices, n))
  )
  
  flow_segments <- site_df %>%
    ungroup() %>%      
    mutate(
      flow_value = avg_discharge_Ls,
      segment = segment_id
    )
  
  flow_segments_list[[i]] <- flow_segments
  
  segment_summary <- flow_segments %>%
    group_by(segment) %>%
    summarise(
      site = i,
      start = min(Date),
      end = max(Date),
      length_hrs = as.numeric(difftime(end, start, units = "hours")),
      mean_flow = mean(avg_discharge_Ls, na.rm = TRUE),
      mean_DO   = mean(DO_mgL_10th_pct, na.rm = TRUE),
      mean_temp = mean(max_tempC, na.rm = TRUE),
      .groups = "drop"
    )
  
  output[[i]] <- segment_summary
}


output_df <- bind_rows(output)


##############################################################################
# flow_segments_list$flow_value is the flow associated with each site with the 
# segment labeled. Visualize results and confirm which segments are associated 
# with each campaign
##############################################################################
#res - data exploration
ggplot(flow_segments_list[[11]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  # scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("res")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black") # control


#SVC2 - data exploration
ggplot(flow_segments_list[[5]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
 # scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC2")+
  geom_point(data = flow_segments_list[[11]], aes(jday, flow_value), color = "red")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black")

#SVC4
ggplot(flow_segments_list[[6]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  # scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC4")+
  geom_point(data = flow_segments_list[[11]], aes(jday, flow_value), color = "red")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black")




#SVC6
ggplot(flow_segments_list[[7]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  #scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC6")+
  geom_point(data = flow_segments_list[[11]], aes(jday, flow_value), color = "red")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black")


#SVC8
ggplot(flow_segments_list[[8]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  #scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC8")+
  geom_point(data = flow_segments_list[[11]], aes(jday, flow_value), color = "red")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black")



#SVC10
ggplot(flow_segments_list[[2]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  #scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC10")+
  geom_point(data = flow_segments_list[[11]], aes(jday, flow_value), color = "red")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black")


#SVC16
ggplot(flow_segments_list[[3]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  #scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC16")+
  geom_point(data = flow_segments_list[[11]], aes(jday, flow_value), color = "red")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black")


#SVC18
ggplot(flow_segments_list[[4]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  #scale_x_datetime(date_breaks = "1 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("SVC18")+
  geom_point(data = flow_segments_list[[11]], aes(jday, flow_value), color = "red")+
  geom_point(data = flow_segments_list[[10]], aes(jday, flow_value), color = "black")

ggplot(flow_segments_list[[8]], aes(jday, flow_value, color = factor(segment)))+
  geom_point()+
  geom_line()+
  # scale_x_datetime(date_breaks = "3 day", date_labels = "%m-%d")+
  ylab("Downstream flow (cfs)")+
  xlab("Date")+
  ggtitle("control")+
  geom_point(data = flow_segments_list[[1]], aes(jday, flow_value), color = "red")

# "segment" response end for each site:


#SVC2: 8
#SVC4: 10
#SVC6: 9
#SVC8: 9
#SVC10: 10
#SVC18: 11


# reservoir release start: end of segment 3



#############################################################################
## Filter for relevant segments associated with each campaign
#############################################################################
# filter relevant segments
output_df$response_end = ""

# rotate through sites and campaigns replacing segment and site
output_df = output_df%>% 
  mutate(response_end = ifelse(segment == 8 & site == "SVC2", "Y", response_end))
output_df = output_df%>% 
  mutate(response_end = ifelse(segment == 10 & site == "SVC4", "Y", response_end))
output_df = output_df%>% 
  mutate(response_end = ifelse(segment == 9 & site == "SVC6", "Y", response_end))
output_df = output_df%>% 
  mutate(response_end = ifelse(segment == 9 & site == "SVC8", "Y", response_end))
output_df = output_df%>% 
  mutate(response_end = ifelse(segment == 10 & site == "SVC10", "Y", response_end))
output_df = output_df%>% 
  mutate(response_end = ifelse(segment == 11 & site == "SVC18", "Y", response_end))



# # add distance from reservoir
# output_df$distance= ""
# output_df = output_df%>% 
#   mutate(distance = ifelse( site == "SVC12_q", "12", distance))
# 
# output_df$distance = as.numeric(output_df$distance)
# 
# 
# # add reservoir release values (cycle through campaigns) 
# output_df  <- add_row(output_df ,
#                       distance = 0,
#                       mean_flow = 0.49,
#                       flow_response = "SV5")
# 


## save .csv
write.csv(output_df, "Spring_Valley/Results/downstream_responses_spring_valley_2016.csv")

