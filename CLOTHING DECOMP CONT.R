## CONTINUING SET DECOMPOSITION

## Second part of initial base decomposition
# continous set of supplier Suppliers


setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1_cont<-readRDS("Clothing9923_agg_1_cont.rds")


#Descriptive statistics base set:

unique(Clothing9923_agg_1_cont$country_i)
# 147 countries

library(dplyr)
sample_table_cont <-Clothing9923_agg_1_cont %>%
  group_by(year) %>%
  summarise(
    n_obs = n(), .groups = "drop",
    n_countries = n_distinct(country_i),
    n_products = n_distinct(VNR_SITC)
  )

print(sample_table_cont, n = Inf)

# Descriptive Statistics Continuing Set
     #year n_obs n_countries n_products
#1   2000  5527          91        329
#2   2001  6631          99        338
#3   2002  7612         107        340
#4   2003  7320          97        340
#5   2004  7668         102        340
#6   2005  7962         106        343
#7   2006  8165         105        341
#8   2007  8195         107        329
#9   2008  8509         100        336
#10  2009  8513          99        336
#11  2010  8558         101        337
#12  2011  8728         109        338
#13  2012  8858         110        338
#14  2013  8990         110        337
#15  2014  9141         110        338
#16  2015  9314         110        338
#17  2016  9340         109        334
#18  2017  9394         114        334
#19  2018  9577         112        339
#20  2019  9632         117        339
#21  2020  9610         114        337
#22  2021  9786         120        337
#23  2022  9916         121        336
#24  2023  9910         126        335





library(dplyr)
library(tidyr)
library(ggplot2)

sigma <- 4
rho <- 3


# 1. constructing i,j,t level dataset for decomposition
# 2. constructing j,t level dataset for decomposition summing over vaiables in the i,j,t level dataset??
# 3. constructing t level dataset for decomposition summing over vaiables in the j,t level dataset??
# 4. combine and plot results of decomposition

View(Clothing9923_agg_1_cont)

clothing_decomp_ijt <- Clothing9923_agg_1_cont %>%
  filter(!is.na(s_ijt) & !is.na(lag_s_ijt))%>%
  group_by(country_i, VNR_SITC, year)%>%
  mutate(
    within_price_ijt = s_ijt * (ln_p_ijt - lag_ln_p_ijt),
    across_source_realloc = (s_ijt - lag_s_ijt)*(lag_ln_p_ijt - lag_ln_P_jt),
    s_ln_s_ijt = s_ijt*ln_s_ijt,
    lag_s_ln_s_ijt = lag_s_ijt*lag_ln_s_ijt,
    source_elasticity_change = "0"
  )



## Product level terms

clothing_decomp_jt <- clothing_decomp_ijt %>%
  filter(!is.na(mu_jt) & !is.na(lag_mu_jt))%>%
  group_by(year, VNR_SITC) %>%
  reframe(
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
    mu_within_price_jt = mu_jt * sum(within_price_ijt, na.rm = TRUE),
    mu_across_source_realloc = mu_jt * sum(across_source_realloc, na.rm = TRUE),
    mu_source_dispersion = mu_jt*(1/(sigma - 1))*(sum(s_ln_s_ijt, na.rm = TRUE)-sum(lag_s_ln_s_ijt, na.rm = TRUE)),
    mu_source_elasticity_change = "0",
    .groups = "drop"
  )


clothing_decomp_jt <- clothing_decomp_jt %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    across_product_realloc = (mu_jt - lag_mu_jt)*(lag_ln_P_jt - lag_ln_P_t),
    mu_ln_mu_jt = mu_jt*ln_mu_jt,
    lag_mu_ln_mu_jt = lag_mu_jt*lag_ln_mu_jt,
    product_elasticity_change = "0",
  )


## FULL DECOMPOSITION (year level terms)

clothing_decomp_total <- clothing_decomp_jt %>%
  group_by(year) %>%
  summarise(
    P_t = first(P_t),
    lag_P_t = first(lag_P_t),
    ln_P_t = first(ln_P_t),
    lag_ln_P_t = first(lag_ln_P_t),
    within_price_total = sum(mu_within_price_jt, na.rm = TRUE),
    across_source_realloc_total = sum(mu_across_source_realloc, na.rm = TRUE),
    source_dispersion_total = sum(mu_source_dispersion, na.rm = TRUE),
    source_elasticity_change_total = 0,
    across_product_realloc_total = sum(across_product_realloc, na.rm = TRUE),
    product_dispersion_total = (1/(rho-1))*(sum(mu_ln_mu_jt, na.rm = TRUE)-sum(lag_mu_ln_mu_jt, na.rm = TRUE)),
    product_elasticity_change_total = 0,
    .group = "drop"
  )



#Check decomposition consistency and compute residual

clothing_decomp_total <- clothing_decomp_total %>%
  mutate(
    total_inflation = ln_P_t - lag_ln_P_t,
    total_explained = within_price_total + across_source_realloc_total + source_dispersion_total + source_elasticity_change_total + across_product_realloc_total + product_dispersion_total + product_elasticity_change_total,
    residual = total_inflation - total_explained
  )





#Plotting the results

#making a dataset for plotting

library(tidyr)
library(ggplot2)

# w/o residual
clothing_plot_2 <- clothing_decomp_total %>%
  select(year, within_price_total, across_source_realloc_total, source_dispersion_total,across_product_realloc_total, product_dispersion_total)%>%
  pivot_longer(
    cols=-year,
    names_to = "Component",
    values_to = "Contribution"
  )%>%
  mutate(Component = case_when(
    Component == "within_price_total" ~ "Within Price Growth",
    Component == "across_source_realloc_total" ~ "Reallocation Across Suppliers",
    Component == "across_product_realloc_total" ~ "Reallocation Across Products",
    Component == "source_dispersion_total" ~ "Dispersion Across Suppliers",
    Component == "product_dispersion_total" ~ "Dispersion Across Products",
    TRUE ~ Component          
  ))

#BAR
ggplot(clothing_plot_2, aes(x=year, y=Contribution, fill=Component))+
  geom_bar(stat="identity")+
  scale_fill_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3"
  ))+
  labs(
    title="Base Decomposition of Import Price Growth",
    subtitle = "Clothing, Continuous Set, Constant Elasticities",
    y= "Contribution to log price change",
    x= "Year"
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

#LINE
ggplot(clothing_plot_2, aes(x=year, y=Contribution, color=Component))+
  geom_line(stat="identity", linewidth = 1)+
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_color_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3"
  ))+
  labs(
    title="Base Decomposition of Import Price Growth",
    subtitle = "Clothing, Continuous Set, Constant Elasticities",
    y= "Contribution to log price change",
    x= "Year"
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



# with residual
clothing_plot_w_residual_2 <- clothing_decomp_total %>%
  select(residual, year, within_price_total, across_source_realloc_total, source_dispersion_total, across_product_realloc_total, product_dispersion_total)%>%
  pivot_longer(
    cols=-year,
    names_to = "Component",
    values_to = "Contribution"
  )%>%
  mutate(Component = case_when(
    Component == "within_price_total" ~ "Within Price Growth",
    Component == "across_source_realloc_total" ~ "Reallocation Across Suppliers",
    Component == "across_product_realloc_total" ~ "Reallocation Across Products",
    Component == "source_dispersion_total" ~ "Dispersion Across Suppliers",
    Component == "product_dispersion_total" ~ "Dispersion Across Products",
    Component == "residual" ~ "Residual",
    TRUE ~ Component          
  ))

#BAR
ggplot(clothing_plot_w_residual_2, aes(x=year, y=Contribution, fill=Component))+
  geom_bar(stat="identity")+
  scale_fill_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3",
    "Residual" = "purple"
  ))+
  labs(
    title="Base Decomposition of Import Price Growth, with Residual",
    subtitle = "Clothing, Continuous Set, Constant Elasticities",
    y= "Contribution to log price change",
    x= "Year"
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


#LINE
ggplot(clothing_plot_w_residual_2, aes(x=year, y=Contribution, color=Component))+
  geom_line(stat="identity", linewidth = 1)+
  geom_hline(yintercept = 0, linetype = "dashed")+
  scale_color_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3",
    "Residual" = "purple"
  ))+
  labs(
    title="Base Decomposition of Import Price Growth, with Residual",
    subtitle = "Clothing, Continuous Set, Constant Elasticities",
    y= "Contribution to log price change",
    x= "Year"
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


