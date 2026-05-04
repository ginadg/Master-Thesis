## ROBUSTNESS TESTS - VARYING SIGMA AND RHO BASE DECOMPOSITION

setwd("N:/durable/work-importflation/data/temp")
Clothing9923_agg_1<-readRDS("Clothing9923_agg_1.rds")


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

## Robustness test 1 - medium large sigma and rho
## SIGMA = 6
## RHO = 5

sigma <- 6
rho <- 5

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
    title="Robustness-test 1: Sigma = 6, Rho = 5",
    subtitle = "Base Decomposition of Import Price Growth: Clothing, Union Set, Constant Elasticities",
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





## Robustness test 2 - super large sigma and rho
## SIGMA = 10
## RHO = 8


sigma <- 10
rho <- 8

rob1_Clothing_prod_disp_1 <- Clothing_prod_country_decomp_1 %>%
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
    title="Robustness-test 2: Sigma = 10, Rho = 8",
    subtitle = "Base Decomposition of Import Price Growth: Clothing, Union Set, Constant Elasticities",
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






## Robustness test 3 - small sigma and rho
## SIGMA = 2
## RHO = 1.5

sigma <- 2
rho <- 1.5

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
    title="Robustness-test 3: Sigma = 2, Rho = 1.5",
    subtitle = "Base Decomposition of Import Price Growth: Clothing, Union Set, Constant Elasticities",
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




## Robustness test 4 - supersmall sigma and rho
## SIGMA = 2
## RHO = 1.5

sigma <- 1.1
rho <- 1.1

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
    title="Robustness-test 4: Sigma = 1.1, Rho = 1.1",
    subtitle = "Base Decomposition of Import Price Growth: Clothing, Union Set, Constant Elasticities",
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





