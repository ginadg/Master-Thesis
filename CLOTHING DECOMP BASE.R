## BASE DECOMPOSITION


## First initial decomposition
# Product level, Clothing, start with constant elasticities and no entry/exit
# Only include Suppliers in each period that were also included in last period.
# Fixed set, shares allowed to take on zero-value. 



setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1<-readRDS("Clothing9923_agg_1.rds")

#Descriptive statistics base set:
  
unique(Clothing9923_agg_1$country_i)
# 162 countries

library(dplyr)
sample_table <-Clothing9923_agg_1 %>%
  group_by(year) %>%
  summarise(
    n_obs = n(), .groups = "drop",
    n_countries = n_distinct(country_i),
    n_products = n_distinct(VNR_SITC)
  )

print(sample_table, n = Inf)


# Descriptive Statistics Union Set
    #year n_obs n_countries n_products

#1   1999  5623          93        329
#2   2000  6980         103        338
#3   2001  7612         107        340
#4   2002  8124         107        341
#5   2003  8349         107        342
#6   2004  8706         111        344
#7   2005  8982         110        343
#8   2006  9247         115        344
#9   2007  9506         113        339
#10  2008  9659         102        338
#11  2009  9584         102        337
#12  2010  9877         109        338
#13  2011 10012         117        339
#14  2012 10167         112        339
#15  2013 10356         115        339
#16  2014 10547         117        339
#17  2015 10663         120        338
#18  2016 10574         119        339
#19  2017 10862         117        339
#20  2018 10929         122        340
#21  2019 11068         121        340
#22  2020 10970         126        340
#23  2021 11431         131        340
#24  2022 11468         134        337
#25  2023 11338         142        337



library(dplyr)

# First, no assumptions about continuous supply country set
# Computing within term and reallocation term contribution from specific Suppliers

Clothing_prod_country_decomp_1 <- Clothing9923_agg_1 %>%
  arrange(VNR_SITC, country_i, year) %>%
  group_by(VNR_SITC, country_i)%>%
  mutate(
    within_term = s_ijt_full_sample*(ln_p_ijt - lag_ln_p_ijt),
    country_realloc_term = (s_ijt_full_sample - lag_s_ijt_full_sample)*(lag_ln_p_ijt-lag_ln_P_jt)
  )


#setting an arbitrarely set sigma konstant
sigma <- 1.5

Clothing_prod_disp_1 <- Clothing_prod_country_decomp_1 %>%
  arrange(VNR_SITC, country_i, year) %>%
  group_by(VNR_SITC, year)%>%
  summarise(
    sum_slns= sum(s_ijt_full_sample*ln_s_ijt_full_sample), na.rm = TRUE,
    .groups="drop"
  )%>%
  arrange(VNR_SITC, year)%>%
  group_by(VNR_SITC)%>%
  mutate(
    dispersion_term=(1/(sigma-1))*(sum_slns-lag(sum_slns))
  )%>%
  ungroup()

Clothing_prod_disp_1 <- Clothing_prod_disp_1 %>%
  mutate(elasticity_term=0)

#aggregate to product level

Clothing_prod_decomp_1 <- Clothing_prod_country_decomp_1 %>%
  group_by(VNR_SITC,year)%>%
  summarise(
    ln_P_jt = first(ln_P_jt),
    ln_P_t = first(ln_P_t),
    mu_jt_full_sample = first(mu_jt_full_sample),
    ln_mu_jt_full_sample = first(ln_mu_jt_full_sample),
    within = sum(within_term, na.rm = TRUE),
    realloc = sum(country_realloc_term, na.rm = TRUE),
    .groups = "drop"
  )


#Join datasets with product level within source price change and reallocation between Suppliers with product level dispersion term

Clothing_prod_decomp_1 <- Clothing_prod_decomp_1 %>%
  left_join(Clothing_prod_disp_1, by = c("VNR_SITC","year"))

#Construct total price change

Clothing_prod_decomp_1 <- Clothing_prod_decomp_1 %>%
  arrange(VNR_SITC, year) %>%
  group_by(VNR_SITC) %>%
  mutate(
    d_ln_P_jt = ln_P_jt-lag(ln_P_jt)
  )%>%
  ungroup()


#Check decomposition consistency and compute residual

Clothing_prod_decomp_1 <- Clothing_prod_decomp_1 %>%
  mutate(
    total_explained = within + realloc + dispersion_term + elasticity_term,
    residual = d_ln_P_jt - total_explained
  )


# Aggregate to total (total as in total Clothing group)

Clothing_prod_decomp_1 <- Clothing_prod_decomp_1 %>%
  arrange(VNR_SITC, year) %>%
  group_by(VNR_SITC)%>%
  mutate(
    prod_realloc_term = (mu_jt_full_sample - lag(mu_jt_full_sample))*(lag(ln_P_jt)-lag(ln_P_t)),
  )


#setting an arbitrarely set rho konstant
rho <- 1.5

Clothing_disp_1 <- Clothing_prod_decomp_1 %>%
  arrange(VNR_SITC, year) %>%
  group_by(year)%>%
  summarise(
    sum_mulnmu = sum(mu_jt_full_sample*ln_mu_jt_full_sample), na.rm = TRUE,
    .groups="drop"
  )%>%
  arrange(year)%>%
  mutate(
    prod_dispersion_term=(1/(rho-1))*(sum_mulnmu-lag(sum_mulnmu))
  )%>%
  ungroup()

Clothing_disp_1 <- Clothing_disp_1 %>%
  mutate(prod_elasticity_term=0)





#aggregate to product level

Clothing_decomp_1 <- Clothing_prod_decomp_1 %>%
  group_by(year)%>%
  summarise(
    country_elasticity_term = first(elasticity_term),
    prod_realloc_term_total = sum(prod_realloc_term, na.rm = TRUE),
    within_total = sum(mu_jt_full_sample*within, na.rm = TRUE),
    realloc_total = sum(mu_jt_full_sample*realloc, na.rm = TRUE),
    dispersion_total = sum(mu_jt_full_sample*dispersion_term, na.rm = TRUE),
    total_inflation = sum(mu_jt_full_sample*d_ln_P_jt, na.rm = TRUE)
  )


#Join datasets with product level within source price change and reallocation between Suppliers with product level dispersion term

Clothing_decomp_1 <- Clothing_decomp_1 %>%
  left_join(Clothing_disp_1, by = c("year"))


#Check decomposition consistency and compute residual

Clothing_decomp_1 <- Clothing_decomp_1 %>%
  mutate(
    total_explained = within_total + realloc_total + prod_realloc_term_total + dispersion_total + prod_dispersion_term + country_elasticity_term + prod_elasticity_term,
    residual = total_inflation - total_explained
  )







#Plotting the results

#making a dataset for plotting

library(tidyr)
library(ggplot2)

# w/o residual
Clothing_plot <- Clothing_decomp_1 %>%
  select(year, within_total, realloc_total, prod_realloc_term_total,dispersion_total, prod_dispersion_term)%>%
  pivot_longer(
    cols=-year,
    names_to = "Component",
    values_to = "Contribution"
  )%>%
  mutate(Component = case_when(
    Component == "within_total" ~ "Within Price Growth",
    Component == "realloc_total" ~ "Reallocation Across Suppliers",
    Component == "prod_realloc_term_total" ~ "Reallocation Across Products",
    Component == "dispersion_total" ~ "Dispersion Across Suppliers",
    Component == "prod_dispersion_term" ~ "Dispersion Across Products",
    Component == "realloc_total" ~ "Reallocation Across Suppliers",
    TRUE ~ Component          
  ))

#BAR
ggplot(Clothing_plot, aes(x=year, y=Contribution, fill=Component))+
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
    subtitle = "Clothing, Union Set, Constant Elasticities",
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
ggplot(Clothing_plot, aes(x=year, y=Contribution, color=Component))+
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
    subtitle = "Clothing, Union Set, Constant Elasticities",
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
Clothing_plot_w_residual <- Clothing_decomp_1 %>%
  select(residual, year, within_total, realloc_total, dispersion_total, prod_dispersion_term)%>%
  pivot_longer(
    cols=-year,
    names_to = "Component",
    values_to = "Contribution"
  ) %>%
  mutate(Component = case_when(
    Component == "within_total" ~ "Within Price Growth",
    Component == "realloc_total" ~ "Reallocation Across Suppliers",
    Component == "prod_realloc_term_total" ~ "Reallocation Across Products",
    Component == "dispersion_total" ~ "Dispersion Across Suppliers",
    Component == "prod_dispersion_term" ~ "Dispersion Across Products",
    Component == "residual" ~ "Residual",
    TRUE ~ Component           
  ))

#BAR
ggplot(Clothing_plot_w_residual, aes(x=year, y=Contribution, fill=Component))+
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
    subtitle = "Clothing, Union Set, Constant Elasticities",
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
ggplot(Clothing_plot_w_residual, aes(x=year, y=Contribution, color=Component))+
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
    subtitle = "Clothing, Union Set, Constant Elasticities",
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

