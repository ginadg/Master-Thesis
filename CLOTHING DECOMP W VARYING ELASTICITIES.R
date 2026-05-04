## DECOMPOSITION WITH ESTIMATED ELASTICITIES OF SUBSTITUTION

# continous set of supplier Suppliers
# fixed set of products


setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1_cont<-readRDS("Clothing9923_agg_1_cont.rds")
Plot_clothing_results_rho_OLS<-readRDS("Plot_clothing_results_rho_OLS.rds")
Plot_clothing_results_OLS<-readRDS("Plot_clothing_results_OLS.rds")

library(dplyr)
library(tidyr)
library(ggplot2)



## Adding a rolling average to avoid noise

library(dplyr)
library(zoo)

Plot_clothing_results_OLS <- Plot_clothing_results_OLS %>%
  arrange(year) %>%
  mutate(
    sigma_smooth_base = zoo::rollmean(sigma_hat, k = 5, fill = NA, align = "center"),
    sigma_smooth = pmax(sigma_smooth_base, 1.1)
  )

Plot_clothing_results_rho_OLS <- Plot_clothing_results_rho_OLS %>%
  arrange(year) %>%
  mutate(
    rho_smooth_base = zoo::rollmean(rho_hat, k = 5, fill = NA, align = "center"),
    rho_smooth = pmax(rho_smooth_base, 1.1)
  )


## Creating lag elasticity estimates

Plot_clothing_results_OLS <- Plot_clothing_results_OLS %>%
  arrange(year) %>%
  mutate(
    lag_sigma_hat = lag(sigma_hat),
    lag_sigma_smooth = lag(sigma_smooth)
  )

Plot_clothing_results_rho_OLS <- Plot_clothing_results_rho_OLS %>%
  arrange(year) %>%
  mutate(
    lag_rho_hat = lag(rho_hat),
    lag_rho_smooth = lag(rho_smooth)
  )




## Joining the datasets

Clothing_cont_elasticities <- Clothing9923_agg_1_cont %>%
  left_join(Plot_clothing_results_OLS, by = c("year"))

Clothing_cont_elasticities <- Clothing_cont_elasticities %>%
  left_join(Plot_clothing_results_rho_OLS, by = c("year"))

setwd("N:/durable/work-importflation/data/temp")
saveRDS(Clothing_cont_elasticities, "N:/durable/work-importflation/data/temp/Clothing_cont_elasticities.rds")

View(Clothing_cont_elasticities)


library(dplyr)
library(tidyr)
library(ggplot2)


# 1. constructing i,j,t level dataset for decomposition
# 2. constructing j,t level dataset for decomposition summing over vaiables in the i,j,t level dataset??
# 3. constructing t level dataset for decomposition summing over vaiables in the j,t level dataset??
# 4. combine and plot results of decomposition

clothing_decomp_ijt_el <- Clothing_cont_elasticities %>%
  filter(!is.na(lag_ln_p_ijt) & !is.na(lag_s_ijt)) %>%
  group_by(year, country_i, VNR_SITC) %>%
  mutate(
    within_price_ijt = s_ijt * (ln_p_ijt - lag_ln_p_ijt),
    across_source_realloc = (s_ijt - lag_s_ijt)*(lag_ln_p_ijt - lag_ln_P_jt),
    s_ln_s_ijt = s_ijt*ln_s_ijt,
    lag_s_ln_s_ijt = lag_s_ijt*lag_ln_s_ijt
  )

View(clothing_decomp_ijt_el)

## Product level terms

clothing_decomp_jt_el <- clothing_decomp_ijt_el %>%
  filter(!is.na(lag_sigma_hat))%>%
  group_by(year, VNR_SITC) %>%
  reframe(
    sigma_hat = first(sigma_hat),
    lag_sigma_hat = first(lag_sigma_hat),
    rho_hat = first(rho_hat),
    lag_rho_hat = first(lag_rho_hat),
    sigma_smooth = first(sigma_smooth),
    lag_sigma_smooth = first(lag_sigma_smooth),
    rho_smooth = first(rho_smooth),
    lag_rho_smooth = first(lag_rho_smooth),
    mu_jt = first(mu_jt),
    lag_mu_jt = first(lag_mu_jt),
    ln_mu_jt = first(ln_mu_jt),
    lag_ln_mu_jt = first(lag_ln_mu_jt),
    P_jt = first(P_jt),
    lag_P_jt = first(lag_P_jt),
    ln_P_jt = first(ln_P_jt),
    lag_ln_P_jt = first(lag_ln_P_jt),
    P_t = first(P_t),
    lag_P_t = first(lag_P_t),
    ln_P_t = first(ln_P_t),
    lag_ln_P_t = first(lag_ln_P_t),
    mu_within_price_jt = mu_jt * sum(within_price_ijt),
    mu_across_source_realloc = mu_jt * sum(across_source_realloc),
    mu_source_dispersion = mu_jt*(1/(sigma_smooth - 1))*(sum(s_ln_s_ijt)-sum(lag_s_ln_s_ijt)),
    mu_source_elasticity_change = mu_jt * ((1/(sigma_smooth - 1))-(1/(lag_sigma_smooth - 1)))*sum(lag_s_ln_s_ijt),
    .groups = "drop"
  )


clothing_decomp_jt_el <- clothing_decomp_jt_el %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    across_product_realloc = (mu_jt - lag_mu_jt)*(lag_ln_P_jt - lag_ln_P_t),
    mu_ln_mu_jt = mu_jt*ln_mu_jt,
    lag_mu_ln_mu_jt = lag_mu_jt*lag_ln_mu_jt
  )



## FULL DECOMPOSITION (year level terms)

clothing_decomp_total_el <- clothing_decomp_jt_el %>%
  filter(!is.na(lag_sigma_hat))%>%
  group_by(year)%>%
  reframe(
    sigma_hat = first(sigma_hat),
    lag_sigma_hat = first(lag_sigma_hat),
    rho_hat = first(rho_hat),
    lag_rho_hat = first(lag_rho_hat),
    sigma_smooth = first(sigma_smooth),
    lag_sigma_smooth = first(lag_sigma_smooth),
    rho_smooth = first(rho_smooth),
    lag_rho_smooth = first(lag_rho_smooth),
    P_t = first(P_t),
    ln_P_t = first(ln_P_t),
    lag_P_t = first(lag_P_t),
    lag_ln_P_t = first(lag_ln_P_t),
    within_price_total = sum(mu_within_price_jt),
    across_source_realloc_total = sum(mu_across_source_realloc),
    source_dispersion_total = sum(mu_source_dispersion),
    source_elasticity_change_total = sum(mu_source_elasticity_change),
    across_product_realloc_total = sum(across_product_realloc),
    product_dispersion_total = (1/(rho_smooth-1))*(sum(mu_ln_mu_jt)-sum(lag_mu_ln_mu_jt)),
    product_elasticity_change_total = ((1/(rho_smooth - 1))-(1/(rho_smooth - 1)))*sum(lag_mu_ln_mu_jt),
    .group = "drop"
  )




#Check decomposition consistency and compute residual

clothing_decomp_total_el <- clothing_decomp_total_el %>%
  mutate(
    total_inflation = ln_P_t - lag_ln_P_t,
    total_explained = within_price_total + across_source_realloc_total + source_dispersion_total + source_elasticity_change_total + across_product_realloc_total + product_dispersion_total + product_elasticity_change_total,
    residual = total_inflation - total_explained
  )

View(clothing_decomp_total_el)


#Plotting the results

#making a dataset for plotting

library(tidyr)
library(ggplot2)

# w/o residual
clothing_plot_2_el <- clothing_decomp_total_el %>%
  select(year, within_price_total, across_source_realloc_total, source_dispersion_total, source_elasticity_change_total, across_product_realloc_total, product_elasticity_change_total)%>%
  pivot_longer(
    cols=-year,
    names_to = "Component",
    values_to = "Contribution"
  )+
  theme(
    plot.title = element_text(size = 14),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    axis.text     = element_text(size = 10),
    legend.text = element_text(size = 10),
    legend.position   = "bottom",
    legend.direction  = "horizontal",
    legend.title      = element_blank()
  )

ggplot(clothing_plot_2_el%>% filter(year > 2000)  , aes(x=year, y=Contribution, fill=Component))+
  geom_bar(stat="identity")+
  labs(
    title="Base Decomposition of Import Price Growth Clothing, Continous Set of Suppliers",
    y= "Contribution to log price change",
    x= "Year"
  )+
  theme_minimal()+
  theme(
    plot.title = element_text(size = 14),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    axis.text     = element_text(size = 10),
    legend.text = element_text(size = 10),
    legend.position   = "bottom",
    legend.direction  = "horizontal",
    legend.title      = element_blank()
  )

ggplot(clothing_plot_2_el %>% filter(year > 2000) , aes( year, Contribution, color = Component)) +
  geom_line(linewidth=1) +
  geom_hline(yintercept = 0, linetype = "dashed")+
  labs(
    x = "Year",
    y = "Contribution to log price change",
    color = "Decomposition term"
  )+
  theme_minimal()+
  theme(
    plot.title = element_text(size = 14),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    axis.text     = element_text(size = 10),
    legend.text = element_text(size = 10),
    legend.position   = "bottom",
    legend.direction  = "horizontal",
    legend.title      = element_blank()
  )



# with residual
clothing_plot_w_residual_2_el <- clothing_decomp_total_el %>%
  select(residual, year, within_price_total, across_source_realloc_total, source_dispersion_total, source_elasticity_change_total, across_product_realloc_total, product_dispersion_total, product_elasticity_change_total)%>%
  pivot_longer(
    cols=-year,
    names_to = "Component",
    values_to = "Contribution"
  )

ggplot(clothing_plot_w_residual_2_el, aes(x=year, y=Contribution, fill=Component))+
  geom_bar(stat="identity")+
  labs(
    title="Base Decomposition of Import Price Growth Clothing, Continous Set of Suppliers",
    y= "Contribution to log price change",
    x= "Year"
  )+
  theme_minimal()+
  theme(
    plot.title = element_text(size = 14),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    axis.text     = element_text(size = 10),
    legend.text = element_text(size = 10),
    legend.position   = "bottom",
    legend.direction  = "horizontal",
    legend.title      = element_blank()
  )






