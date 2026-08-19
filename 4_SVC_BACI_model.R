###########################################################
## Spring Valley BACI Analysis
## Date created: 12/15/2025
## By: Grace Peven, gpeven@uidaho.edu
###########################################################


require(emmeans)
require(DHARMa)
require(lme4)
require(ggplot2)
require(dplyr)
require(tidyr)
require(performance)
require(effectsize)
require(lmerTest)




################################################################################
## Model set up
################################################################################

# read in data
svc_2015_all_clean = read.csv("Spring_Valley/svc_2015_DO_Q_temp_clean_BACI_V2.csv")

# set factor levels for model
svc_2015_all_clean$site_type <- factor(svc_2015_all_clean$site_type, levels = c("control", "impact"))
svc_2015_all_clean$period <- factor(svc_2015_all_clean$period, levels = c("before", "after"))

svc_2015_all_clean$site = as.factor(svc_2015_all_clean$site)
svc_2015_all_clean$site <- relevel(svc_2015_all_clean$site, ref = "Control")

# remove NA values 

svc_2015_all_clean = svc_2015_all_clean %>% filter(!is.na(period), period != "")




svc_2015_all_clean <- svc_2015_all_clean %>%
  mutate(Date = as.Date(Date))

# center timestep at first day of streamflow response for each site
# this allows baci trend analysis
svc_2015_all_clean <- svc_2015_all_clean %>%
  group_by(site) %>%
  arrange(Date) %>%   # make sure rows are in date order
  mutate(
    timestep = as.numeric(Date - min(Date))  # continuous from first observation
  ) %>%
  ungroup() 



############################################################
## Mixed BACI model: 2015
############################################################


# All sites - discharge

m_baci_q_2015 = lmer(log(avg_discharge_Ls+1) ~ site_type*period +(1|Date) +(1|site), data = svc_2015_all_clean)

summary(m_baci_q_2015)

# pairwise contrasts and convert back to original response values
emm_q = emmeans(m_baci_q_2015, ~site_type*period, type = "response")

contrast(emm_q, 
         interaction = "pairwise",
         adjust = "none")


emm_df_q <- as.data.frame(emm_q)


# plot with average and CI differences between baci
ggplot(emm_df_q, aes(x = period, y = response, color = site_type)) +
  geom_point(position = position_dodge(width = 0.3), size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1, 
                position = position_dodge(width = 0.3)) +
  theme_minimal() +
  ylab("Predicted discharge (cfs)") +
  xlab("Period") +
  ggtitle("")


# save results
write.csv(emm_df_q, "Spring_Valley/Results/BACI_2015_discharge_V2.csv")





###################################
### check model assumptions
###################################
performance(m_baci_q_2015)


# plot model assumption checks
sim_res = simulateResiduals(m_baci_q_2015)
plot(sim_res)

plot(m_baci_q_2015)

qqnorm(residuals(m_baci_q_2015))
qqline(residuals(m_baci_q_2015), col = "red")

# tails are skewed


####################################
## interpretable model results for table
####################################
# Expected impact-after if no augmentation:
# impact-before × (control-after / control-before)
expected <- emm_df_q$response[emm_df_q$site_type == "impact" & emm_df_q$period == "before"] *
  (emm_df_q$response[emm_df_q$site_type == "control" & emm_df_q$period == "after"] /
     emm_df_q$response[emm_df_q$site_type == "control" & emm_df_q$period == "before"])

# Actual impact-after
actual <- emm_df_q$response[emm_df_q$site_type == "impact" & emm_df_q$period == "after"]

# Net effect in L/s
actual - expected




##############################################
### DO
##############################################

m_baci_do_2015 = lmer(DO_mgL_10th_pct ~ site_type*period +(1|site), data = svc_2015_all_clean)
summary(m_baci_do_2015)

# post-hoc comparison
emm_do = emmeans(m_baci_do_2015, ~site_type*period, type = "response")

contrast(emm_do, 
         interaction = "pairwise",
         adjust = "none")


emm_df_do <- as.data.frame(emm_do)

# visualize results

ggplot(emm_df_do, aes(x = period, y = emmean, color = site_type)) +
  geom_point(position = position_dodge(width = 0.3), size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1, 
                position = position_dodge(width = 0.3)) +
  theme_minimal() +
  ylab("Predicted DO") +
  xlab("Period") +
  ggtitle("Predicted DO with 95% CI per site type")


# save results
write.csv(emm_df_do, "Spring_Valley/Results/BACI_2015_DO_V2.csv")


###################################
### check model assumptions
###################################
performance(m_baci_do_2015)

# plot model assumption checks
sim_res = simulateResiduals(m_baci_do_2015)
plot(sim_res)

plot(m_baci_do)

qqnorm(residuals(m_baci_do_2015))
qqline(residuals(m_baci_do_2015), col = "red")

# tails are skewed



##############################################
### TEMP
##############################################

m_baci_temp_2015 = lmer(max_tempC ~ site_type*period +(1|Date) +(1|site), data = svc_2015_all_clean)
summary(m_baci_temp_2015)

# post-hoc comparison
emm_temp = emmeans(m_baci_temp_2015, ~site_type*period, type = "response")

contrast(emm_temp, 
         interaction = "pairwise",
         adjust = "none")


emm_df_temp <- as.data.frame(emm_temp)

# visualize results

ggplot(emm_df_temp, aes(x = period, y = emmean, color = site_type)) +
  geom_point(position = position_dodge(width = 0.3), size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1, 
                position = position_dodge(width = 0.3)) +
  theme_minimal() +
  ylab("Predicted temp") +
  xlab("Period") +
  ggtitle("Predicted temp with 95% CI per site type")


# save results
write.csv(emm_df_temp, "Spring_Valley/Results/BACI_2015_temp_V2.csv")


###################################
### check model assumptions
###################################
performance(m_baci_temp_2015)

# plot model assumption checks
sim_res = simulateResiduals(m_baci_temp_2015)
plot(sim_res)

plot(m_baci_temp)

qqnorm(residuals(m_baci_temp))
qqline(residuals(m_baci_temp), col = "red")

# tails are slightly skewed




####################################
## interpretable model results for table
####################################
# Expected impact-after if no augmentation:
# impact-before × (control-after / control-before)
expected <- emm_df_temp$emmean[emm_df_temp$site_type == "impact" & emm_df_temp$period == "before"] *
  (emm_df_temp$emmean[emm_df_temp$site_type == "control" & emm_df_temp$period == "after"] /
     emm_df_temp$emmean[emm_df_temp$site_type == "control" & emm_df_temp$period == "before"])

# Actual impact-after
actual <- emm_df_temp$emmean[emm_df_temp$site_type == "impact" & emm_df_temp$period == "after"]

# Net effect in L/s
actual - expected







##############################################################################
## Site level summary

svc_2015_all_clean$dist = ""

svc_2015_all_clean = svc_2015_all_clean %>%
  mutate(dist = ifelse(site == "SVC10", 10, dist))

svc_2015_all_clean = svc_2015_all_clean %>%
  mutate(dist = ifelse(site == "SVC2", 2, dist))

svc_2015_all_clean = svc_2015_all_clean %>%
  mutate(dist = ifelse(site == "SVC6", 6, dist))

svc_2015_all_clean = svc_2015_all_clean %>%
  mutate(dist = ifelse(site == "SVC12", 12, dist))

svc_2015_all_clean = svc_2015_all_clean %>%
  mutate(dist = ifelse(site == "SVC14", 14, dist))

svc_2015_all_clean = svc_2015_all_clean %>%
  mutate(dist = ifelse(site == "SVC16", 16, dist))

svc_2015_all_clean$dist = as.numeric(svc_2015_all_clean$dist)

site_summary <- svc_2015_all_clean %>%
  group_by(dist, site_type, period) %>%
  summarise(
    mean_q    = mean(avg_discharge_Ls, na.rm = TRUE),
    mean_temp = mean(max_tempC, na.rm = TRUE),
    mean_do   = mean(DO_mgL_10th_pct, na.rm = TRUE),
    n         = n(),
    .groups   = "drop"
  ) %>%
  pivot_wider(
    names_from = period,
    values_from = c(mean_q, mean_temp, mean_do, n)
  ) %>%
  mutate(
    diff_q    = mean_q_after - mean_q_before,
    diff_temp = mean_temp_after - mean_temp_before,
    diff_do   = mean_do_after - mean_do_before
  ) %>%
  arrange(site_type, dist)

print(site_summary, width = Inf)






################################################################################
############ 2016 data
################################################################################

# read in data
svc_2016_all_clean = read.csv("Spring_Valley/svc_2016_DO_Q_temp_clean_CI_V2.csv")

# remove reservoir data
svc_2016_all_clean = svc_2016_all_clean %>% filter(site != "res")


# set factor levels for model
svc_2016_all_clean$site_type <- factor(svc_2016_all_clean$site_type, levels = c("control", "impact"))

svc_2016_all_clean$site = as.factor(svc_2016_all_clean$site)

svc_2016_all_clean$Date= as.factor(svc_2016_all_clean$Date)



# center timestep at first day of streamflow response for each site
# this allows baci trend analysis
svc_2016_all_clean <- svc_2016_all_clean %>%
  group_by(site) %>%
  arrange(Date) %>%   # make sure rows are in date order
  mutate(
    timestep = row_number() - 1) %>%
  ungroup() 



############################################################
## Mixed CI model: 2016
############################################################



# All sites - discharge

m_baci_q_2016 = lmer(log(avg_discharge_Ls+1) ~ site_type*timestep +(1|Date) +(1|site), data = svc_2016_all_clean)


summary(m_baci_q_2016)



emm_q = emmeans(m_baci_q_2016, ~site_type, type = "response")

contrast(emm_q, 
         interaction = "pairwise",
         adjust = "none")


emm_df_q <- as.data.frame(emm_q)


# save results
write.csv(emm_df_q, "Spring_Valley/Results/CI_2016_discharge.csv")


##########################################
## interpreting/back-transforming results
##########################################

#calculating trend over entire season (117 days)

# control sites
(exp(-0.034374*117)-1)*100  # -98% decline in discharge over the season


# impact sites
(exp((-0.034374 + 0.030517) * 117) - 1) * 100 # 36.3 % decline in discharge over the season

# ratio difference between seasonal trend at sites

98.2 / 36.3  # impact sites' discharge declined 2.7 times slower than control sites


exp(3.4079 + (-0.03437 * 117)) - 1 # effectively 0

exp((3.4079 - 1.0728) + (-0.03437 + 0.03051) * 117) - 1 # = 5.57

# by end of season impact sites have retained 5.57 L/s more discharge than control sites

###################################
### check model assumptions
###################################
performance(m_baci_q_2016)

# plot model assumption checks
sim_res = simulateResiduals(m_baci_q_2016)
plot(sim_res)

plot(m_baci_q)

qqnorm(residuals(m_baci_q_2016))
qqline(residuals(m_baci_q_2016), col = "red")

# tails are skewed




##############################################
### DO
##############################################
# Error in control site type DO data, when discharge = 0, DO is still reading high
# so we need to force DO data to be 0 when discharge = 0 

new_DO = svc_2016_all_clean %>%
  mutate(DO_mgL_10th_pct = ifelse(avg_discharge_Ls == 0 & site_type == "control", 0, DO_mgL_10th_pct))


m_baci_do_2016 <- lmer(DO_mgL_10th_pct ~ site_type + (1 | site), data = new_DO)

summary(m_baci_do_2016)

# Get estimated marginal means with confidence intervals
new_DO_means <- as.data.frame(emmeans(m_baci_do_2016, ~ site_type))


write.csv(new_DO_means, "Spring_Valley/Results/mod_DO_means_2016.csv")


###################################
### check model assumptions
###################################
performance(m_baci_do_2016)

# plot model assumption checks
sim_res = simulateResiduals(mod_DO)
plot(sim_res)

plot(m_baci_do_2016)

qqnorm(residuals(mod_DO))
qqline(residuals(m_baci_do_2016), col = "red")



##############################################
### TEMP
##############################################
m_baci_temp_2016 <- lmer(max_tempC ~ site_type + (1 | site), data = svc_2016_all_clean)

summary(m_baci_temp_2016)


# Get estimated marginal means with confidence intervals
mod_temp_means <- as.data.frame(emmeans(m_baci_temp_2016, ~ site_type))


write.csv(mod_temp_means, "Spring_Valley/Results/mod_temp_means_2016.csv")

###################################
### check model assumptions
###################################
performance(m_baci_temp_2016)

# plot model assumption checks
sim_res = simulateResiduals(m_baci_temp_2016)
plot(sim_res)

plot(m_baci_temp_2016)









