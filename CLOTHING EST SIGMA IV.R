

setwd("N:/durable/work-importflation/data/temp")
clothing_cont_est<-readRDS("clothing_cont_est.rds")

library(dplyr)
library(tidyr)
library(ggplot2)
library(fixest)
library(broom)
library(haven)

Valutakurser <- read_dta("N:/durable/work-importflation/data/raw/Valutakurser.dta")

Valutakurser <- Valutakurser %>%
  rename(
    country_i = country_code,
    year = TIME_PERIOD
  )

Valutakurser <- Valutakurser %>%
  group_by(country_i, year)%>%
  mutate(
    ln_exrate = log(exrate_index, base = 2.71828),
  )%>%
  ungroup()

Valutakurser <- Valutakurser %>%
  group_by(country_i)%>%
  mutate(
    d_ln_exrate = ln_exrate - lag(ln_exrate)
  )%>%
  ungroup()


merged_data <- clothing_cont_est %>%
  inner_join(Valutakurser, by = c("country_i", "year"))

unique(merged_data$country_i)
#[1] "AU" "BG" "CA" "CH" "CZ" "DK" "GB" "HK" "HU" "ID" "IS" "JP" "KR" "MY" "NZ" "PH" "PL"
#[18] "SE" "SG" "TH" "TW" "US" "ZA" "BR" "CN" "MX" "RU" "TR" "HR" "RO" "IN" "PK" "IL" "BY"
#[35] "BD" "MM" "VN"


#  Using fixest 2SLS
  
Clothing_results_IV <- merged_data %>%
  filter(is.finite(d_ln_p_ijt_r), is.finite(d_ln_s_ijt), is.finite(d_ln_exrate))%>%
  group_by(year) %>%
  group_modify(~ {
    d <- .x %>%
      filter(is.finite(d_ln_p_ijt_r), is.finite(d_ln_s_ijt))
    if (nrow(d) < 2) return(tibble())
    m <- feols(d_ln_s_ijt ~ 1|d_ln_p_ijt_r ~ d_ln_exrate, data = d)
    broom::tidy(m)
  }) %>%
  ungroup()


iv_model <- feols(
  d_ln_s_ijt ~ 1 | VNR_SITC + year | d_ln_p_ijt_r ~ d_ln_exrate,
  data = merged_data
)

summary(iv_model, stage = 1)
#TSLS estimation - Dep. Var.: d_ln_p_ijt_r
#Endo.    : d_ln_p_ijt_r
#Instr.   : d_ln_exrate
#First stage: Dep. Var.: d_ln_p_ijt_r
#Observations: 88,322
#Fixed-effects: VNR_SITC: 351,  year: 22
#Standard-errors: IID 
#Estimate Std. Error t value Pr(>|t|)    
#d_ln_exrate 0.105681   0.041709 2.53377 0.011286 *  
#  ---
#  Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#RMSE: 0.853261     Adj. R2: -0.001209
#Within R2:  7.299e-5
#F-test (1st stage): stat = 6.4200, p = 0.011286, on 1 and 87,949 DoF.
 

summary(iv_model, stage = 2)
#TSLS estimation - Dep. Var.: d_ln_s_ijt
#Endo.    : d_ln_p_ijt_r
#Instr.   : d_ln_exrate
#Second stage: Dep. Var.: d_ln_s_ijt
#Observations: 88,322
#Fixed-effects: VNR_SITC: 351,  year: 22
#Standard-errors: IID 
#Estimate Std. Error  t value Pr(>|t|) 
#fit_d_ln_p_ijt_r 0.088874   0.580203 0.153177  0.87826 
#---
#  Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#RMSE: 1.25438     Adj. R2: -0.002285
#Within R2:  2.709e-7
#F-test (1st stage), d_ln_p_ijt_r: stat = 6.41998, p = 0.011286, on 1 and 87,949 DoF.
#Wu-Hausman: stat = 0.16051, p = 0.688689, on 1 and 87,948 DoF.


summary(Clothing_results_IV)

#year          term              estimate           std.error           statistic           p.value       
#Min.   :2002   Length:44          Min.   :-21.02301   Min.   :  0.02884   Min.   :-2.34169   Min.   :0.01927  
#1st Qu.:2007   Class :character   1st Qu.: -0.64800   1st Qu.:  0.26130   1st Qu.:-0.61175   1st Qu.:0.43259  
#Median :2012   Mode  :character   Median : -0.03492   Median :  1.19012   Median :-0.06059   Median :0.56596  
#Mean   :2012                      Mean   : -0.23393   Mean   : 19.88797   Mean   :-0.08717   Mean   :0.59291  
#3rd Qu.:2018                      3rd Qu.:  0.24309   3rd Qu.:  5.12862   3rd Qu.: 0.49576   3rd Qu.:0.86124  
#Max.   :2023                      Max.   : 20.29604   Max.   :218.09527   Max.   : 1.81982   Max.   :0.98570  

View(Clothing_results_IV)

View(iv_by_year)

# Plotting the results

Plot_clothing_results_IV <- Clothing_results_IV %>%
  filter(term == "fit_d_ln_p_ijt_r") %>%
  mutate(
    sigma_hat = 1 - estimate,
    ci_lower = sigma_hat - 1.96 * std.error,
    ci_upper = sigma_hat + 1.96 * std.error,
    ci_low_plot  = sigma_hat - 1.96 * pmin(std.error, 10),
    ci_high_plot = sigma_hat + 1.96 * pmin(std.error, 10)
  )

View(Plot_clothing_results_IV)


library(ggplot2)


ggplot(Plot_clothing_results_IV, aes( x= year, y = sigma_hat)) +
  geom_ribbon(aes(ymin = ci_low_plot, ymax = ci_high_plot), alpha = 0.2) +
  geom_line(linewidth=1)+
  geom_point()+
  geom_hline(yintercept = 1, linetype = "dashed")+
  labs(
    x = "Year",
    y = "Sigma_hat",
    title = "2SLS Estimated Import Source Elasticity Over Time, Clothing"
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



