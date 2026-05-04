## ESTIMATING ARMINGTON ELASTICITIES SIGMA

# 1. Pooled OLS structure with product and year fixed effects
# 2. Adding country FE


# Using continous dataset from CLOTHING DECOMP CONT

setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1_cont<-readRDS("Clothing9923_agg_1_cont.rds")

library(dplyr)
library(tidyr)
library(ggplot2)


# ESTIMATING SIGMA

# Building the regression variables

Clothing_cont_est <- Clothing9923_agg_1_cont %>%
  arrange(year) %>%
  group_by(VNR_SITC, country_i) %>%
  mutate(
    d_s_ijt = s_ijt - lag_s_ijt,
    d_ln_s_ijt = ln_s_ijt - lag_ln_s_ijt,
    d_ln_p_ijt = ln_p_ijt - lag_ln_p_ijt,
    d_ln_p_ijt_lag1 = lag(d_ln_p_ijt)
  )%>%
  ungroup()


P_Clothing_cont_est <- Clothing_cont_est %>%
  group_by(VNR_SITC, year) %>%
  summarise(
    ln_P_jt = first(ln_P_jt),
    .groups = "drop"
  ) %>%
  arrange(VNR_SITC, year) %>%
  group_by(VNR_SITC) %>%
  mutate(
    d_ln_P_jt = ln_P_jt - lag(ln_P_jt)
  )

P_Clothing_cont_est <- P_Clothing_cont_est %>%
  arrange(VNR_SITC, year) %>%
  group_by(VNR_SITC) %>%
  mutate(
    lag_d_ln_P_jt = lag(d_ln_P_jt),
  )


Clothing_cont_est <- Clothing_cont_est %>%
  left_join(P_Clothing_cont_est, by = c("year", "VNR_SITC"))



Clothing_cont_est <- Clothing_cont_est %>%
  filter(!is.na(d_ln_p_ijt) & !is.na(d_ln_p_ijt_lag1) & !is.na(lag_d_ln_P_jt))%>%
  arrange(year) %>%
  group_by(country_i, VNR_SITC) %>%
  mutate(
    d_ln_p_ijt_r = d_ln_p_ijt - d_ln_P_jt,
    d_ln_p_ijt_r_lag1 = d_ln_p_ijt_lag1 - lag_d_ln_P_jt
  )



setwd("N:/durable/work-importflation/data/temp")
saveRDS(Clothing_cont_est, "N:/durable/work-importflation/data/temp/Clothing_cont_est.rds")


library(fixest)
library(broom)
  

# Pooled OLS w product and year fixed effects
 
Clothing_results_OLS <- Clothing_cont_est %>%
  group_by(year) %>%
  group_modify(~ {
    d <- .x %>%
      filter(is.finite(d_ln_p_ijt_r), is.finite(d_ln_s_ijt))
    if (nrow(d) < 2) return(tibble())
    m <- feols(d_ln_s_ijt ~ d_ln_p_ijt_r, data = d)
    broom::tidy(m)
  }) %>%
  ungroup()


#Plotting the estimate over time

Plot_clothing_results_OLS <- Clothing_results_OLS %>%
  filter(term == "d_ln_p_ijt_r") %>%
  mutate(
    sigma_hat = 1 - estimate,
    ci_lower = sigma_hat - 1.96 * std.error,
    ci_upper = sigma_hat + 1.96 * std.error
  )


View(Plot_clothing_results_OLS)

library(ggplot2)

ggplot(Plot_clothing_results_OLS, aes( x= year, y = sigma_hat)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), alpha = 0.2) +
  geom_line(linewidth=1)+
  geom_point()+
  geom_hline(yintercept = 1, linetype = "dashed")+
  labs(
    x = "Year",
    y = "Sigma_hat",
    title = "Pooled OLS with Year x Product FE Estimated Import Source Elasticity Over Time, Clothing"
  )+
  theme_minimal()+
  theme(
    plot.title = element_text(size = 12),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(size = 10),
    axis.text     = element_text(size = 10),
    legend.text = element_text(size = 10),
    legend.position   = "bottom",
    legend.direction  = "horizontal",
    legend.title      = element_blank()
  )+
  guides(
    color = guide_legend(nrow = 2),
    fill  = guide_legend(nrow = 2)
  )



# Adding Country FE 

Clothing_results_FE <- Clothing_cont_est %>%
  group_by(year) %>%
  group_modify(~ {
    d <- .x %>%
      filter(is.finite(d_ln_p_ijt_r), is.finite(d_ln_s_ijt))
    if (nrow(d) < 2) return(tibble())
    m <- feols(d_ln_s_ijt ~ d_ln_p_ijt_r | country_i , data = d)
    broom::tidy(m)
  }) %>%
  ungroup()


#Plotting the estimate over time

Plot_clothing_results_FE <- Clothing_results_FE %>%
  filter(term == "d_ln_p_ijt_r") %>%
  mutate(
    sigma_hat = 1 - estimate,
    ci_lower = sigma_hat- 1.96 * std.error,
    ci_upper = sigma_hat + 1.96 * std.error
  )

View(Plot_clothing_results_FE)


library(ggplot2)

ggplot(Plot_clothing_results_FE, aes( x= year, y = sigma_hat)) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), alpha = 0.2) +
  geom_line(linewidth=1)+
  geom_point()+
  geom_hline(yintercept = 1, linetype = "dashed")+
  labs(
    x = "Year",
    y = "Sigma_hat",
    title = "Year x Product x Country FE Estimated Import Source Elasticity Over Time, Clothing"
  )+
  theme_minimal()+
  theme(
    plot.title = element_text(size = 12),
    plot.subtitle = element_text(size = 10),
    axis.title = element_text(size = 10),
    axis.text     = element_text(size = 10),
    legend.text = element_text(size = 10),
    legend.position   = "bottom",
    legend.direction  = "horizontal",
    legend.title      = element_blank()
  )+
  guides(
    color = guide_legend(nrow = 2),
    fill  = guide_legend(nrow = 2)
  )



setwd("N:/durable/work-importflation/data/temp")
saveRDS(Plot_clothing_results_OLS, "N:/durable/work-importflation/data/temp/Plot_clothing_results_OLS.rds")


setwd("N:/durable/work-importflation/data/temp")
saveRDS(Plot_clothing_results_FE, "N:/durable/work-importflation/data/temp/Plot_clothing_results_FE.rds")











