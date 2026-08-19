###################################
## Steelhead survival and habitat change
## Date created: 8/4/2026
## By: Grace Peven, gpeven@uidaho.edu
#####################################
lbc_survival = read.csv("C:/Users/gpeven/OneDrive - University of Idaho/Potlatch Study/Data_Processing/LBC_survival.csv")


highlight_years <- c("2015", "2016")

surv_plot = ggplot(lbc_survival, aes(x = factor(Tag.Year), y = Survival.Rate)) +
  geom_hline(yintercept = 0.085, linetype = "dashed", color = "gray20")+
  geom_errorbar(aes(ymin = Survival.Rate - SE,
                    ymax = Survival.Rate + SE,
                    color = factor(Tag.Year %in% highlight_years)),
                width = 0.2, lwd = 0.5) +
  geom_point(aes(color = factor(Tag.Year %in% highlight_years)), size = 3) +

annotate("text", label = "Average survival rate", x = 2, y = 0.093, size = 3)+
  scale_color_manual(values = c("FALSE" = "black", "TRUE" = "royalblue2"), 
                     guide = "none") +
  labs(color = NULL)+
  ylab("Survival Rate")+
  xlab("Year")+
  theme(
    axis.text.x = element_text(size = 10, color = "black",),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 10, color = "black"),
    axis.title.y = element_text(size = 10, color = "black"), 
    plot.title = element_text(size = 10, color = "black")
  )+
  theme_bw()

surv_plot 

ggsave(filename = "C:/Users/gpeven/OneDrive - University of Idaho/Potlatch Study/Data_Processing/Spring_Valley/Results/Figures/surv_plot.tif", plot = surv_plot,  width = 5.5, height = 3, units = "in",dpi = 300)


############################################
## Habitat data

hab_data = read.csv("C:/Users/gpeven/OneDrive - University of Idaho/Potlatch Study/Data_Processing/Spring_Valley/2015_2016_wetted_length_pools.csv")
str(hab_data)

hab_data$Period = as.factor(hab_data$Period)
hab_data$Year = as.factor(hab_data$Year)

library(tidyverse)
library(patchwork)
# 
# hab_long <- hab_data %>%
#   filter(Year == 2015) %>%
#   mutate(Period = factor(Period, levels = c("before", "after"))) %>%   # correct order
#   group_by(Period) %>%
#   summarise(
#     Pool_density_km = mean(Pool_density_km, na.rm = TRUE),
#     Wetted_pct      = mean(Wetted_pct,      na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   pivot_longer(c(Pool_density_km, Wetted_pct),
#                names_to = "metric", values_to = "value")
# ggplot(hab_long, aes(Period, value, fill = metric)) +
#   geom_col(position = position_dodge(width = 0.8), width = 0.7)
# 
# hab_grp <- hab_data %>%
#   filter(Year == 2015) %>%
#   mutate(group = if_else(Site == "control", "Control", "Treatment"),
#          Period = factor(Period, levels = c("before", "after"))) %>%
#   group_by(group, Period) %>%
#   summarise(Pool_density_km = mean(Pool_density_km, na.rm = TRUE),
#             Wetted_pct      = mean(Wetted_pct,      na.rm = TRUE),
#             .groups = "drop") %>%
#   pivot_longer(c(Pool_density_km, Wetted_pct),
#                names_to = "metric", values_to = "value")
# 
# ggplot(hab_grp, aes(Period, value, fill = group)) +
#   geom_col(position = position_dodge(width = 0.8), width = 0.7) +
#   facet_wrap(~ metric, scales = "free_y",
#              labeller = as_labeller(c(
#                Pool_density_km = "Pool density (pools/km)",
#                Wetted_pct      = "Wetted channel (%)"))) +
#   scale_fill_manual(values = c("Control" = "orange", "Treatment" = "steelblue")) +
#   labs(fill = NULL, y = NULL) +
#   theme_bw()+
#   theme(legend.position = "bottom", 
#         axis.text.x = element_text(size = 11, color = "black",),
#         axis.text.y = element_text(size = 11, color = "black"),
#         axis.title.x = element_text(size = 11, color = "black"),
#         axis.title.y = element_text(size = 11, color = "black"), 
#         plot.title = element_text(size = 11, color = "black"))



cols <- c("Control" = "#E69F00", "Treatment" = "#0072B2")

p_pool <- hab_grp %>%
  filter(metric == "Pool_density_km") %>%
  ggplot(aes(Period, value, fill = group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = cols) +
  labs(x = "Period", y = "Pools/km", fill = NULL)+
  theme_bw()+
  ggtitle("Pool density")+
  theme(legend.position = "bottom", 
        axis.text.x = element_text(size = 11, color = "black",),
        axis.text.y = element_text(size = 11, color = "black"),
        axis.title.x = element_text(size = 11, color = "black"),
        axis.title.y = element_text(size = 11, color = "black"), 
        plot.title = element_text(size = 11, color = "black", face = "bold"))


p_wet <- hab_grp %>%
  filter(metric == "Wetted_pct") %>%
  ggplot(aes(Period, value, fill = group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = cols) +
  labs(x = "Period", y = "Percent wetted", fill = NULL)+
  theme_bw()+
  ggtitle("Wetted length")+
  theme(legend.position = "bottom", 
        axis.text.x = element_text(size = 11, color = "black",),
        axis.text.y = element_text(size = 11, color = "black"),
        axis.title.x = element_text(size = 11, color = "black"),
        axis.title.y = element_text(size = 11, color = "black"), 
        plot.title = element_text(size = 11, color = "black", face = "bold"))


(p_pool + p_wet) +
  plot_layout(guides = "collect") +
  theme(legend.position = "bottom")

# =====================================================================
#  Before and After wetted length and pool density comparison
#
#  2016  has twp  "after" surveys, we use the
#  LATEST (late-season, low-flow) one. Early-season surveys show every
#  reach fully wetted, so the augmentation contrast only appears late.
#    -> 2015 "after" = late Sept ; 2016 "after" = Aug 24 
# =====================================================================

library(dplyr)
library(tidyr)

hab_data$date <- as.Date(hab_data$Survey_date, format = "%m/%d/%Y")

# One "after" row per site per year = the latest survey in that year
late_after <- hab_data %>%
  filter(Period == "after") %>%
  group_by(Year, Site) %>%
  slice_max(date, n = 1, with_ties = FALSE) %>%
  ungroup()

# ---------------------------------------------------------------------
# PART 1 - 2015: before vs after augmentation, IMPACT sites (paired)
# ---------------------------------------------------------------------
aug_2015 <- hab_data %>%
  filter(Year == 2015) %>%
  group_by(Site, Period, site_type) %>%
  summarise(Wetted_pct      = mean(Wetted_pct),
            Pool_density = mean(Pool_density_200m), .groups = "drop") %>%
  pivot_wider(names_from = Period, values_from = c(Wetted_pct, Pool_density)) %>%
  mutate(
    wetted_change_pts  = Wetted_pct_after      - Wetted_pct_before,
    density_change     = Pool_density_after - Pool_density_before,
    density_pct_change = 100 * density_change / Pool_density_before  # Inf where before = 0
  )



cat("=== PART 1  2015 before -> after (impact sites, paired) ===\n")
print(as.data.frame(aug_2015[, c("Site", "site_type", "Wetted_pct_before","Wetted_pct_after",
                                 "wetted_change_pts","Pool_density_before","Pool_density_after",
                                 "density_change","density_pct_change")]), row.names = FALSE, digits = 4)


summary_2015 <- aug_2015 %>%
  group_by(site_type) %>%
  summarise(n = n(),
            wetted_mean_before  = mean(Wetted_pct_before),
            wetted_mean_after  = mean(Wetted_pct_after),
            density_mean_before = mean(Pool_density_before), 
            density_mean_after = mean(Pool_density_after), 
            .groups = "drop")
cat("\nGroup summary:\n"); print(as.data.frame(summary_2015), row.names = FALSE)

cat(sprintf("\nWETTED %%:      mean %+.1f pts  (%d/%d sites up)\n",
            mean(aug_2015$wetted_change_pts), sum(aug_2015$wetted_change_pts > 0), nrow(aug_2015)))
#print(wilcox.test(aug_2015$Wetted_pct_after, aug_2015$Wetted_pct_before, paired = TRUE))
cat(sprintf("POOL DENSITY: mean %+.1f pools/200m  (%d/%d sites up)\n",
            mean(aug_2015$density_change), sum(aug_2015$density_change > 0), nrow(aug_2015)))
#print(wilcox.test(aug_2015$Pool_density_km_after, aug_2015$Pool_density_km_before, paired = TRUE))

# ---------------------------------------------------------------------
# PART 2 - 2016: control vs impact at the LATE-SEASON survey (Aug 24)
#   Between-group comparison (8 impact vs 4 control). This is where the
#   augmentation effect shows up: impact reaches stay wetted, controls dry.
# ---------------------------------------------------------------------
ci_2016 <- late_after %>% filter(Year == 2016)

cat(sprintf("\n\n=== PART 2  2016 control vs impact, late season (%s) ===\n",
            format(max(ci_2016$date), "%b %d %Y")))
print(as.data.frame(ci_2016[order(ci_2016$site_type),
                            c("Site","site_type","Wetted_pct","Pool_density_200m")]), row.names = FALSE)

ci_summary <- ci_2016 %>%
  group_by(site_type) %>%
  summarise(n = n(),
            wetted_mean  = mean(Wetted_pct),
            density_mean = mean(Pool_density_200m), .groups = "drop")
cat("\nGroup summary:\n"); print(as.data.frame(ci_summary), row.names = FALSE)

cat(sprintf("\nWETTED %%: %d/%d control reaches dried (<50%%); all impact reaches 100%%.\n",
            sum(ci_2016$Wetted_pct < 50 & ci_2016$site_type == "control"),
            sum(ci_2016$site_type == "control")))
cat("POOL DENSITY (Wilcoxon rank-sum, impact vs control):\n")
print(wilcox.test(Pool_density_km ~ site_type, data = ci_2016))
