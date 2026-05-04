## CONSTRUCTING THE DATASET


# Retrieving dataset I constructed from ssb microdata
# The code for the initial cleaning can be requested, I did not add it here as it simply took up too much space

getwd()
setwd("N:/durable/work-importflation/data/temp")

Clothing9923<-readRDS("Clothing9923.rds")


library(dplyr)

Clothing9923_agg_1_base <- Clothing9923 %>%
  group_by(country_i, year, VNR_SITC) %>%
  summarise(
    value = sum(value, na.rm = TRUE),
    volume = sum(volume, na.rm = TRUE),
    .groups = "drop"
  )

View(Clothing9923_agg_1_base)


## FIRST; FIXED (UNION) SET DATASET
## Fixing the data and adding variables

# Adding import product and country shares by expenditure value
Clothing9923_agg_1 <- Clothing9923_agg_1_base %>%
  group_by(year) %>%
  mutate(
    M_t = sum(value, na.rm = TRUE),
  ) %>%
  ungroup()

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    m_jt = sum(value, na.rm = TRUE),
  ) %>%
  ungroup()

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year, country_i, VNR_SITC) %>%
  mutate(
    s_ijt_full_sample = value/m_jt
  ) %>%
  ungroup()

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year, country_i) %>%
  mutate(
    s_it_full_sample = value/M_t
  ) %>%
  ungroup()


# product shares by expenditure value
Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    mu_jt_full_sample = m_jt/M_t
  ) %>%
  ungroup()


# Adding price measures (expenditure shares)
Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year, country_i, VNR_SITC) %>%
  mutate(
    p_ijt = value/volume
  ) %>%
  ungroup()


# For constant elasticity first

sigma <- 4  # example elasticity

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    P_jt = (sum(p_ijt^(1 - sigma)))^(1 / (1 - sigma))
  ) %>%
  ungroup()

rho <- 3 # example elasticity

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year) %>%
  mutate(
    P_t = (sum(P_jt^(1 - first(rho))))^(1 / (1 - first(rho)))
  ) %>%
  ungroup()


# log measures (e = approx 2.71828)

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  mutate(
    ln_P_t = log(P_t, base = 2.71828),
    ln_P_jt = log(P_jt, base = 2.71828),
    ln_p_ijt = log(p_ijt, base = 2.71828),
    ln_s_ijt_full_sample = log(s_ijt_full_sample, base = 2.71828),
    ln_mu_jt_full_sample  = log(mu_jt_full_sample, base = 2.71828)
  )

# lag measures

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  arrange(year)%>%
  group_by(country_i, VNR_SITC)%>%
  mutate(
    lag_s_ijt_full_sample = lag(s_ijt_full_sample),
    lag_ln_s_ijt_full_sample = lag(ln_s_ijt_full_sample),
    lag_p_ijt = lag(p_ijt),
    lag_ln_p_ijt = lag(ln_p_ijt),
  )

Prod_Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  group_by(year, VNR_SITC)%>%
  summarise(
    mu_jt_full_sample = first(mu_jt_full_sample),
    ln_mu_jt_full_sample = first(ln_mu_jt_full_sample),
    P_jt = first(P_jt),
    ln_P_jt = first(ln_P_jt),
    P_t = first(P_t),
    ln_P_t = first(ln_P_t),
    .groups="drop"
  )%>%
  ungroup()%>%
  arrange(year)%>%
  group_by(VNR_SITC)%>%
  mutate(
    lag_mu_jt_full_sample = lag(mu_jt_full_sample),
    lag_ln_mu_jt_full_sample = lag(ln_mu_jt_full_sample),
    lag_P_jt = lag(P_jt),
    lag_ln_P_jt = lag(ln_P_jt)
  )

Year_Clothing9923_agg_1 <- Prod_Clothing9923_agg_1 %>%
  group_by(year)%>%
  summarise(
    P_t = first(P_t),
    ln_P_t = first(ln_P_t),
    .groups="drop"
  )%>%
  arrange(year)%>%
  mutate(
    lag_P_t = lag(P_t),
    lag_ln_P_t = lag(ln_P_t)
  )


Prod_Clothing9923_agg_1 <- Prod_Clothing9923_agg_1 %>%
  select(year, VNR_SITC, lag_mu_jt_full_sample, lag_ln_mu_jt_full_sample, lag_P_jt, lag_ln_P_jt)

Year_Clothing9923_agg_1 <- Year_Clothing9923_agg_1 %>%
  select(year, lag_P_t, lag_ln_P_t)


Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  left_join(Prod_Clothing9923_agg_1, by = c("year", "VNR_SITC"))

Clothing9923_agg_1 <- Clothing9923_agg_1 %>%
  left_join(Year_Clothing9923_agg_1, by = "year")


setwd("N:/durable/work-importflation/data/temp")
saveRDS(Clothing9923_agg_1, "N:/durable/work-importflation/data/temp/Clothing9923_agg_1.rds")




## THEN; CONTINOUS SET DATASET
## Only continuous set of supply countries, not products
## Fixing the data and adding variables


Clothing9923_agg_1_cont <- Clothing9923_agg_1_base %>%
  group_by(country_i, VNR_SITC) %>%
  arrange(year, .by_group = TRUE) %>%
  filter(!is.na(value) & !is.na(lag(value)), year - lag(year) == 1)%>%
  ungroup()


## Renormalising shares

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(VNR_SITC, year) %>%
  mutate(
    total_value_cont = sum(value)
  )


Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(VNR_SITC, year, country_i) %>%
  mutate(
    s_ijt = value/total_value_cont
  )


all.equal(Clothing9923_agg_1_cont$s_ijt, Clothing9923_agg_1_cont$s_ijt_full_sample)


# Adding import product and country shares by expenditure value

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(year) %>%
  mutate(
    M_t = sum(value, na.rm = TRUE),
  ) %>%
  ungroup()

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    m_jt = sum(value, na.rm = TRUE),
  ) %>%
  ungroup()


# product shares by expenditure value
Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    mu_jt = m_jt/M_t
  ) %>%
  ungroup()


# Adding price measures (expenditure shares)
Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(year, country_i, VNR_SITC) %>%
  mutate(
    p_ijt = value/volume
  ) %>%
  ungroup()


# For constant elasticity first

sigma <- 4  # example elasticity

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(year, VNR_SITC) %>%
  mutate(
    P_jt = (sum(p_ijt^(1 - sigma)))^(1 / (1 - sigma))
  ) %>%
  ungroup()

rho <- 3  # example elasticity

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(year) %>%
  mutate(
    P_t = (sum(P_jt^(1 - first(rho))))^(1 / (1 - first(rho)))
  ) %>%
  ungroup()


# log measures (e = approx 2.71828)

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  mutate(
    ln_P_t = log(P_t, base = 2.71828),
    ln_P_jt = log(P_jt, base = 2.71828),
    ln_p_ijt = log(p_ijt, base = 2.71828),
    ln_s_ijt = log(s_ijt, base = 2.71828),
    ln_mu_jt = log(mu_jt, base = 2.71828)
  )

# lag measures

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  arrange(year)%>%
  group_by(country_i, VNR_SITC)%>%
  mutate(
    lag_s_ijt = lag(s_ijt),
    lag_ln_s_ijt = lag(ln_s_ijt),
    lag_p_ijt = lag(p_ijt),
    lag_ln_p_ijt = lag(ln_p_ijt),
  )



Prod_Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  group_by(year, VNR_SITC)%>%
  summarise(
    mu_jt = first(mu_jt),
    ln_mu_jt = first(ln_mu_jt),
    P_jt = first(P_jt),
    ln_P_jt = first(ln_P_jt),
    P_t = first(P_t),
    ln_P_t = first(ln_P_t),
    .groups="drop"
  )%>%
  ungroup()


Prod_Clothing9923_agg_1_cont  <- Prod_Clothing9923_agg_1_cont  %>%
  arrange(year)%>%
  group_by(VNR_SITC)%>%
  mutate(
    lag_mu_jt = lag(mu_jt),
    lag_ln_mu_jt = lag(ln_mu_jt),
    lag_P_jt = lag(P_jt),
    lag_ln_P_jt = lag(ln_P_jt)
  )


Year_Clothing9923_agg_1_cont <- Prod_Clothing9923_agg_1_cont %>%
  group_by(year)%>%
  summarise(
    P_t = first(P_t),
    ln_P_t = first(ln_P_t),
    .groups="drop"
  )%>%
  arrange(year)%>%
  mutate(
    lag_P_t = lag(P_t),
    lag_ln_P_t = lag(ln_P_t)
  )


Prod_Clothing9923_agg_1_cont <- Prod_Clothing9923_agg_1_cont %>%
  select(year, VNR_SITC, lag_mu_jt, lag_ln_mu_jt, lag_P_jt, lag_ln_P_jt)

Year_Clothing9923_agg_1_cont <- Year_Clothing9923_agg_1_cont %>%
  select(year, lag_P_t, lag_ln_P_t)


Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  left_join(Prod_Clothing9923_agg_1_cont, by = c("year", "VNR_SITC"))

Clothing9923_agg_1_cont <- Clothing9923_agg_1_cont %>%
  left_join(Year_Clothing9923_agg_1_cont, by = "year")


setwd("N:/durable/work-importflation/data/temp")
saveRDS(Clothing9923_agg_1_cont, "N:/durable/work-importflation/data/temp/Clothing9923_agg_1_cont.rds")

View(Clothing9923_agg_1_cont)
