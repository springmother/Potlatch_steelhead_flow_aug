###########################################################
## Big Meadow BA Analysis
## Date created: 2/11/2026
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
bm_all = read.csv("Big_Meadow/all_data_meadow_cleaned_BACI_V2.csv")

str(bm_all)

# set factor levels for model
bm_all$period <- factor(bm_all$period, levels = c("before", "after"))

bm_all$site = as.factor(bm_all$site)


# make sure all dates are in date format
bm_all <- bm_all %>%
  mutate(Date = as.Date(Date))



############################################################
## Mixed BA model: 2012
############################################################

# filter out control site, since data is unreliable
bm_2012 = bm_all %>% filter(year == 2012 & site_type == "impact")

#########################
# All sites - discharge
#########################

m_2012_q = lmer(avg_discharge_Ls ~ period +(1|site), data = bm_2012) 

summary(m_2012_q)

# pairwise contrasts and convert back to original response values
emm_q = emmeans(m_2012_q, ~period, type = "response")

contrast(emm_q, 
         interaction = "pairwise",
         adjust = "none")


emm_df_q <- as.data.frame(emm_q)


# plot with average and CI differences between baci
ggplot(emm_df_q, aes(x = period, y = response)) +
  geom_point(position = position_dodge(width = 0.3), size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1, 
                position = position_dodge(width = 0.3)) +
  theme_minimal() +
  ylab("Predicted discharge (cfs)") +
  xlab("Period") +
  ggtitle("")


# save results
write.csv(emm_df_q, "Results/BACI_2012_discharge_V2.csv")



###################################
### check model assumptions
###################################
performance(m_2012_q)


# plot model assumption checks
sim_res = simulateResiduals(m_2012_q)
plot(sim_res)

plot(m_2012_q)

qqnorm(residuals(m_2012_q))
qqline(residuals(m_2012_q), col = "red")

## plot residuals over distance and over time

bm_2012 <- bm_2012 %>%
  mutate(
    resid = residuals(m_2012_q),
    fitted = fitted(m_2012_q),
    distance_km = case_when(
      site == "h2"  ~ 2,
      site == "h6"  ~ 6,
      site == "h8"  ~ 8,
      site == "h10" ~ 10
    )
  )

# --- Residuals vs distance ---
p1 <- ggplot(bm_2012, aes(x = distance_km, y = resid, color = period)) +
  geom_jitter(width = 0.2, size = 2.5, alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  #geom_smooth(method = "loess", se = FALSE, linewidth = 0.8) +
  labs(
    title = "Residuals vs Distance from Reservoir",
    x = "Distance from reservoir (km)",
    y = "Residuals"
  ) +
  theme_bw(base_size = 13)

# --- Residuals vs time (Julian day) ---
p2 <- ggplot(bm_2012, aes(x = jday, y = resid, color = period)) +
  geom_point(size = 2.5, alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE, linewidth = 0.8) +
  labs(
    title = "Residuals vs Julian Day",
    x = "Julian day",
    y = "Residuals"
  ) +
  theme_bw(base_size = 13)




##############################################
### TEMP
##############################################

# removed Date as RE from original model because singular fit/zero variance on date

m_2012_temp = lmer(max_temp ~ period +(1|site), data = bm_2012)
summary(m_2012_temp)



# post-hoc comparison
emm_temp = emmeans(m_2012_temp, ~period, type = "response")

contrast(emm_temp, 
         interaction = "pairwise",
         adjust = "none")


emm_df_temp <- as.data.frame(emm_temp)

# visualize results

ggplot(emm_df_temp, aes(x = period, y = emmean)) +
  geom_point(position = position_dodge(width = 0.3), size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1, 
                position = position_dodge(width = 0.3)) +
  theme_minimal() +
  ylab("Predicted temp") +
  xlab("Period") +
  ggtitle("Predicted temp with 95% CI per site type")


# save results
write.csv(emm_df_temp, "Results/BACI_2015_temp_V2.csv")


###################################
### check model assumptions
###################################
performance(m_2012_temp)

# plot model assumption checks
sim_res = simulateResiduals(m_2012_temp)
plot(sim_res)

plot(m_baci_temp)

qqnorm(residuals(m_2012_temp))
qqline(residuals(m_2012_temp), col = "red")

# tails are slightly skewed





####################################
## interpretable model results
####################################

# using average temperature 
 
# net effect of flow aug in mgL

#control site decline factor (after/before)
22.9/19.2
# 1.19 - assumed proportional change in seasonal temp


# impact site assumed change
16.9*1.19 # = 20.11 C

# actual after value
16.65

# net effect (actual - expected )
16.65-20.11

# = -3.46 deg cooler 




##########################################################################
## Per site t-tests: too small of sample size for Big Meadow to do this

# Run Welch's t-test per site
t_test_bm_2012_q <- bm_2012 %>%
  group_by(site) %>%
  summarise(
    distance_km = first(distance_km),
    mean_before = mean(avg_discharge_Ls[period == "before"]),
    mean_after  = mean(avg_discharge_Ls[period == "after"]),
    mean_diff   = mean_after - mean_before,
    t_stat      = t.test(avg_discharge_Ls ~ period)$statistic[[1]],
    p_value     = t.test(avg_discharge_Ls ~ period)$p.value[[1]],
    .groups     = "drop"
  ) %>%
  arrange(distance_km)

print(t_test_bm_2012_q)


# check normality assumption
ggplot(bm_2012, aes(x = avg_discharge_Ls)) +
  geom_histogram(bins = 6) +
  facet_grid(period ~ site, scales = "free")












#################################################################################
# will fully exclude 2013 data because precipitation event immediately prior
# to augmentation makes it nearly impossible to distinguish impact of precip
# vs. augmentation.




################################################################################
################################################################################
## 2013

bm_2013 = bm_all %>% filter(year == 2013 & site_type == "impact")


############################################################
## Mixed BACI model: 2013
############################################################


# All sites - discharge

m_2013_q = lmer(log(avg_discharge_Ls+0.1) ~ period  +(1|site), data = bm_2013)

summary(m_2013_q)

# pairwise contrasts and convert back to original response values
emm_q = emmeans(m_2013_q, ~period, type = "response")

contrast(emm_q, 
         interaction = "pairwise",
         adjust = "none")


emm_df_q <- as.data.frame(emm_q)


# plot with average and CI differences between baci
ggplot(emm_df_q, aes(x = period, y = response)) +
  geom_point(position = position_dodge(width = 0.3), size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1, 
                position = position_dodge(width = 0.3)) +
  theme_minimal() +
  ylab("Predicted discharge (cfs)") +
  xlab("Period") +
  ggtitle("")


# save results
write.csv(emm_df_q, "Results/BACI_2013_discharge_V2.csv")



###################################
### check model assumptions
###################################
performance(m_2013_q)


# plot model assumption checks
sim_res = simulateResiduals(m_2013_q)
plot(sim_res)

plot(m_2013_q)

qqnorm(residuals(m_2013_q))
qqline(residuals(m_2013_q), col = "red")

# tails are skewed


####################################
## interpretable model results
####################################


# using emmeans output

# net effect of flow aug in l/s
#control site decline factor (after/before)
1.77/1.64
# 1.08 - assumed proportional change in seasonal discharge

# percent change in control site from before to after
(1-(1.77/1.64))*100 # = +7.9%


# impact site assumed decline using control change factor
1.02*1.08 # = 1.1

# actual after value
3.67
# net effect (actual - expected )
3.67-1.1

# = 2.57 L/s












##############################################
### TEMP
##############################################


# removed Date as RE from original model because singular fit/zero variance on date

m_2013_temp = lmer(max_temp ~ period +(1|site), data = bm_2013)
summary(m_2013_temp)



# post-hoc comparison
emm_temp = emmeans(m_2013_temp, ~period, type = "response")

contrast(emm_temp, 
         interaction = "pairwise",
         adjust = "none")


emm_df_temp <- as.data.frame(emm_temp)

# visualize results

ggplot(emm_df_temp, aes(x = period, y = emmean)) +
  geom_point(position = position_dodge(width = 0.3), size = 3) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1, 
                position = position_dodge(width = 0.3)) +
  theme_minimal() +
  ylab("Predicted temp") +
  xlab("Period") +
  ggtitle("Predicted temp with 95% CI per site type")


# save results
write.csv(emm_df_temp, "Results/BACI_2013_temp_V2.csv")


###################################
### check model assumptions
###################################
performance(m_2013_temp)

# plot model assumption checks
sim_res = simulateResiduals(m_2013_temp)
plot(sim_res)

plot(m_baci_temp)

qqnorm(residuals(m_2013_temp))
qqline(residuals(m_2013_temp), col = "red")

# tails are slightly skewed





####################################
## interpretable model results
####################################

# using average temperature 

# net effect of flow aug in mgL

#control site decline factor (after/before)
22.9/19.2
# 1.19 - assumed proportional change in seasonal temp


# impact site assumed change
16.9*1.19 # = 20.11 C

# actual after value
16.65

# net effect (actual - expected )
16.65-20.11

# = -3.46 deg cooler 






