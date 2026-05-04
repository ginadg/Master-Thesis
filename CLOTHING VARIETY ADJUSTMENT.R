## CLOTHING VARIETY ADJUSTMENT

# Continous set of suppliers


setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1_cont<-readRDS("Clothing9923_agg_1_cont.rds")

library(dplyr)
library(tidyr)
library(ggplot2)

sigma <- 4
rho <- 3


library(dplyr)
library(tidyverse)
library(ggplot2)

# Constructing feenstra weights

setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1<-readRDS("Clothing9923_agg_1.rds")
Clothing9923_agg_1_cont<-readRDS("Clothing9923_agg_1_cont.rds")

Clothing_Feenstra_weights <- Clothing9923_agg_1_cont %>%
  left_join(Clothing9923_agg_1 %>% select(country_i, year, VNR_SITC, s_ijt_full_sample), 
              by = c("year", "country_i", "VNR_SITC"))


all.equal(Clothing_Feenstra_weights$s_ijt, Clothing_Feenstra_weights$s_ijt_full_sample)


Clothing_Feenstra_by_product <- Clothing_Feenstra_weights %>%
  arrange(year, country_i, VNR_SITC) %>%
  group_by(year, VNR_SITC) %>%
  summarise(
    gamma_jt = sum(s_ijt_full_sample),
  ) %>%
  ungroup()


Clothing_Feenstra_by_product <- Clothing_Feenstra_by_product %>%
  arrange(year, VNR_SITC) %>%
  group_by(VNR_SITC) %>%
  mutate(
    lag_gamma_jt = lag(gamma_jt),
    d_gamma_jt = gamma_jt - lag_gamma_jt,
    ln_gamma_jt = log(gamma_jt, base = 2.71828),
    lag_ln_gamma_jt = lag(ln_gamma_jt),
    d_ln_gamma_jt = ln_gamma_jt - lag_ln_gamma_jt
  ) %>%
  ungroup()



## Joining the datasets

Clothing_decomp_ijt_Feenstra <- Clothing9923_agg_1_cont %>%
  left_join(Clothing_Feenstra_by_product, by = c("year", "VNR_SITC"))




# 1. constructing i,j,t level dataset for decomposition
# 2. constructing j,t level dataset for decomposition summing over vaiables in the i,j,t level dataset??
# 3. constructing t level dataset for decomposition summing over vaiables in the j,t level dataset??
# 4. combine and plot results of decomposition


Clothing_decomp_ijt_Feenstra <- Clothing_decomp_ijt_Feenstra  %>%
  group_by(country_i, VNR_SITC, year)%>%
  mutate(
    within_price_ijt = s_ijt * (ln_p_ijt - lag_ln_p_ijt),
    across_source_realloc = (s_ijt - lag_s_ijt)*(lag_ln_p_ijt - lag_ln_P_jt),
    s_ln_s_ijt = s_ijt*ln_s_ijt,
    lag_s_ln_s_ijt = lag_s_ijt*lag_ln_s_ijt,
    source_elasticity_change = "0"
  ) %>%
  ungroup()


## Product level terms

Clothing_decomp_jt_Feenstra <- Clothing_decomp_ijt_Feenstra %>%
  group_by(year, VNR_SITC) %>%
  reframe(
    ln_gamma_jt = first(ln_gamma_jt),
    lag_ln_gamma_jt = first(lag_ln_gamma_jt),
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
    ln_gamma_jt = first(ln_gamma_jt),
    lag_ln_gamma_jt = first(lag_ln_gamma_jt),
    lag_ln_P_t = first(lag_ln_P_t),
    mu_within_price_jt = mu_jt * sum(within_price_ijt, na.rm = TRUE),
    mu_across_source_realloc = mu_jt * sum(across_source_realloc, na.rm = TRUE),
    mu_source_dispersion = mu_jt*(1/(sigma - 1))*(sum(s_ln_s_ijt, na.rm = TRUE)-sum(lag_s_ln_s_ijt, na.rm = TRUE)),
    mu_source_elasticity_change = "0",
    .groups = "drop"
  )%>%
  ungroup()





Clothing_decomp_jt_Feenstra <- Clothing_decomp_jt_Feenstra %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    across_product_realloc = (mu_jt - lag_mu_jt)*(lag_ln_P_jt - lag_ln_P_t),
    mu_ln_mu_jt = mu_jt*ln_mu_jt,
    lag_mu_ln_mu_jt = lag_mu_jt*lag_ln_mu_jt,
    product_elasticity_change = "0",
    extensive_margin = (ln_gamma_jt - lag_ln_gamma_jt),
    extensive_margin_prod = mu_jt*(1/(sigma-1))*(ln_gamma_jt - lag_ln_gamma_jt),
  ) %>%
  ungroup()


# Plotting the contribution of the extensive margin 

ggplot(Clothing_decomp_jt_Feenstra, aes(x = year, y = extensive_margin)) +
  geom_line() +
  geom_point() +        # adds dots at each observation
  labs(x = "Time", y = "Value", title = "Variable Over Time") + 
  labs(
    title="Variety adjustment Contribution to Price Change",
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


ggplot(Clothing_decomp_jt_Feenstra, aes(x = year, y = extensive_margin_prod)) +
  geom_line() +
  geom_point() + 
  scale_y_continuous(labels = scales::number) +
  labs(x = "Time", y = "Value", title = "Variable Over Time") + 
  labs(
    title="Variety adjustment Contribution to Price Change",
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



## FULL DECOMPOSITION (year level terms)

Clothing_decomp_total_Feenstra <- Clothing_decomp_jt_Feenstra %>%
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
    extensive_margin = sum(extensive_margin_prod, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  ungroup()



ggplot(Clothing_decomp_total_Feenstra, aes(x = year, y = extensive_margin)) +
  geom_line(linewidth = 1) +
  geom_point() + 
  scale_y_continuous(labels = scales::number) +
  labs(x = "Time", y = "Value", title = "Variable Over Time") + 
  labs(
    title="Variety adjustment Contribution to Price Change",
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


#Check decomposition consistency and compute residual

Clothing_decomp_total_Feenstra <- Clothing_decomp_total_Feenstra %>%
  mutate(
    total_inflation = ln_P_t - lag_ln_P_t,
    total_explained = within_price_total + across_source_realloc_total + source_dispersion_total + across_product_realloc_total + product_dispersion_total + extensive_margin,
    residual = total_inflation - total_explained
  )





#Plotting the results

#making a dataset for plotting

library(tidyr)
library(ggplot2)

# w/o residual
clothing_plot_3 <- Clothing_decomp_total_Feenstra %>%
  select(year, within_price_total, across_source_realloc_total, source_dispersion_total,across_product_realloc_total, product_dispersion_total, extensive_margin)%>%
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
    Component == "extensive_margin" ~ "Entry/Exit of Suppliers",
    TRUE ~ Component          
  ))


# BAR
ggplot(clothing_plot_3 %>% filter(year > 2003), aes(x=year, y=Contribution, fill=Component))+
  geom_bar(stat="identity")+
  scale_fill_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3",
    "Entry/Exit of Suppliers" = "deeppink2"
  ))+
  labs(
    title="Variety Adjusted Decomposition of Import Price Growth",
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



# LINE
ggplot(clothing_plot_3 %>% filter(year > 2003), aes(x=year, y=Contribution, color=Component))+
  geom_line(stat="identity", linewidth = 1)+
  scale_color_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3",
    "Entry/Exit of Suppliers" = "deeppink2"
  ))+
  labs(
    title="Variety Adjusted Decomposition of Import Price Growth",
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
clothing_plot_w_residual_3 <- Clothing_decomp_total_Feenstra %>%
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
ggplot(clothing_plot_w_residual_3 %>% filter(year != 2000), aes(x=year, y=Contribution, fill=Component))+
  geom_bar(stat="identity")+
  scale_fill_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3",
    "Entry/Exit of Suppliers" = "deeppink2",
    "Residual" = "purple"
  ))+
  labs(
    title="Variety Adjusted Decomposition of Import Price Growth",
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



# LINE
ggplot(clothing_plot_w_residual_3 %>% filter(year != 2000), aes(x=year, y=Contribution, color=Component))+
  geom_line(stat="identity", linewidth = 1)+
  scale_color_manual(values = c(
    "Within Price Growth" = "lightblue", 
    "Reallocation Across Suppliers" = "steelblue", 
    "Reallocation Across Products" = "darkolivegreen3",
    "Dispersion Across Suppliers" = "darksalmon",
    "Dispersion Across Products" = "aquamarine3",
    "Entry/Exit of Suppliers" = "deeppink2",
    "Residual" = "purple"
  ))+
  labs(
    title="Variety Adjusted Decomposition of Import Price Growth",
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

