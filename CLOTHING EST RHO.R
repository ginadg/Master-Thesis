## ESTIMATING ARMINGTON ELASTICITIES RHO

# 1. Pooled OLS structure with year fixed effects

# Using continous dataset from CLOTHING DECOMP CONT

setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1_cont<-readRDS("Clothing9923_agg_1_cont.rds")

library(dplyr)
library(tidyr)
library(ggplot2)



# ESTIMATING RHO

# First, collapsing the dataset from product x year x country to only product x year

Clothing_est_rho <- Clothing9923_agg_1_cont %>%
  distinct(VNR_SITC, year, .keep_all = TRUE)%>%
  select(year, VNR_SITC, mu_jt, ln_mu_jt, lag_mu_jt, lag_ln_mu_jt, P_jt, ln_P_jt, lag_P_jt, lag_ln_P_jt, P_t, ln_P_t, lag_P_t,lag_ln_P_t)


# Conditionoing on continous set of products to avoid entry/exit extreme log cases


Clothing_cont_est_rho <- Clothing_est_rho %>%
  arrange(year)%>%
  group_by(VNR_SITC)%>%
  filter(!is.na(mu_jt) & !is.na(lag_mu_jt))



# Building the regression variables

Clothing_cont_est_rho <- Clothing_cont_est_rho %>%
  arrange(year) %>%
  group_by(VNR_SITC, year) %>%
  mutate(
    d_mu_jt = mu_jt - lag_mu_jt,
    d_ln_mu_jt = ln_mu_jt - lag_ln_mu_jt,
    d_ln_P_jt = ln_P_jt - lag_ln_P_jt
  )%>%
  ungroup()


Clothing_cont_est_rho <- Clothing_cont_est_rho %>%
  filter(!is.na(d_ln_P_jt) & !is.na(lag(d_ln_P_jt)))%>%
  arrange(year) %>%
  group_by(VNR_SITC) %>%
  mutate(
    d_ln_P_jt_lag1 = lag(d_ln_P_jt)
  )%>%
  ungroup()


P_Clothing_cont_est_rho <- Clothing_cont_est_rho %>%
  group_by(year) %>%
  summarise(
    ln_P_t = first(ln_P_t),
    .groups = "drop"
  )%>%
 arrange(year) %>%
  mutate(
    d_ln_P_t = ln_P_t- lag(ln_P_t)
  )


P_Clothing_cont_est_rho <- P_Clothing_cont_est_rho %>%
  arrange(year) %>%
  mutate(
    lag_d_ln_P_t = lag(d_ln_P_t),
  )


Clothing_cont_est_rho <- Clothing_cont_est_rho %>%
  left_join(P_Clothing_cont_est_rho, by = c("year"))


Clothing_cont_est_rho <- Clothing_cont_est_rho %>%
  mutate(
    d_ln_P_jt_r = d_ln_P_jt - d_ln_P_t,
    d_ln_P_jt_r_lag1 = d_ln_P_jt_lag1 - lag_d_ln_P_t
  )




library(fixest)
library(broom)


# Cross sectional OLS

Clothing_results_rho_OLS <- Clothing_cont_est_rho %>%
  group_by(year) %>%
  group_modify(~ {
    d <- .x %>%
      filter(is.finite(d_ln_P_jt_r), is.finite(d_ln_mu_jt))
    if (nrow(d) < 2) return(tibble())
    m <- feols(d_ln_mu_jt ~ d_ln_P_jt_r, data = d)
    broom::tidy(m)
  }) %>%
  ungroup()


#Plotting the estimate over time

Plot_clothing_results_rho_OLS <- Clothing_results_rho_OLS %>%
  filter(term == "d_ln_P_jt_r") %>%
  mutate(
    rho_hat = 1 - estimate,
    ci_lower = rho_hat - 1.96 * std.error,
    ci_upper = rho_hat + 1.96 * std.error
  )

View(Plot_clothing_results_rho_OLS)

library(ggplot2)

ggplot(subset(Plot_clothing_results_rho_OLS, year > 2002), aes( x= year, y = rho_hat)) +
  geom_line(linewidth=1)+
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), alpha = 0.2) +
  geom_point()+
  geom_hline(yintercept = 1, linetype = "dashed")+
  labs(
    x = "Year",
    y = "Rho_hat",
    title = "Pooled OLS with Year x Product FE Estimated Product Elasticity Over Time, Clothing"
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
saveRDS(Plot_clothing_results_rho_OLS, "N:/durable/work-importflation/data/temp/Plot_clothing_results_rho_OLS.rds")






