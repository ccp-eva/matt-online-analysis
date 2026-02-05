#### Adjusted posterior means and CIs

library(tidyverse)
library(brms)

#### Variables with Embedded Model (entity, category, h_nh_ratio) ####

# Purpose: After adjusting, the posterior means (and CIs) reflect the effect
# for participants with median level of the individual-level variables. 
# Otherwise, they would reflect the effect for participants with the lowest 
# level of the individual-level variables, which would reflect a non-typical 
# and extreme case.

#### mini - mct ####
m <- read_rds("model_objects/mct_model_full_mini.rds")
d <- m$data
demogs <- d %>%
  select(id, contains("_sum"), contains("_diff")) %>%
  unique

nd <- tibble(zage=0, gender=0, diet=1,
             exposure_sum = round(median(demogs$exposure_sum)),
             smart_sum = round(median(demogs$smart_sum)),
             sentient_sum = round(median(demogs$sentient_sum)),
             sim_sum = round(median(demogs$sim_sum)),
             exposure_diff = round(median(demogs$exposure_diff)),
             smart_diff = round(median(demogs$smart_diff)),
             sentient_diff = round(median(demogs$sentient_diff)),
             sim_diff = round(median(demogs$sim_diff)))

# Extracting "typical entity effect"
nd$nh_category <- 0
nd$entity <- -0.5
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$entity <- 0.5
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
entity_effect <- preds2 - preds1
print(mean(entity_effect))
print(quantile(entity_effect, p=c(0.025, 0.975)))
mean(sign(entity_effect) == sign(mean(entity_effect))) 
# effect entity
# posterior mean: 2.3
# ci_lower: 1.4
# ci_upper: 3.3
# dircert: 100

# Extract "typical nh_category effect"
nd$nh_category <- -0.5
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$nh_category <- 0.5
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nhcat_effect <- preds2 - preds1
print(mean(nhcat_effect))
print(quantile(nhcat_effect, p=c(0.025, 0.975)))
mean(sign(nhcat_effect) == sign(mean(nhcat_effect)))
# effect nh_category
# posterior mean: 0.91
# ci_lower: 0.19
# ci_upper: 1.66
# dircert: 0.99


#### mct - full (WITH GOLDFISH) ####
m <- read_rds("model_objects/mct_model_linear_age.rds")
d <- m$data
demogs <- d %>%
  select(id, contains("_sum"), contains("_diff")) %>%
  unique

nd <- tibble(zage=0, gender=0, diet=1,
             exposure_sum = round(median(demogs$exposure_sum)),
             smart_sum = round(median(demogs$smart_sum)),
             sentient_sum = round(median(demogs$sentient_sum)),
             sim_sum = round(median(demogs$sim_sum)),
             exposure_diff = round(median(demogs$exposure_diff)),
             smart_diff = round(median(demogs$smart_diff)),
             sentient_diff = round(median(demogs$sentient_diff)),
             sim_diff = round(median(demogs$sim_diff)))

# Extracting "typical entity effect"
nd$nh_category <- 0
nd$entity <- -0.5
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$entity <- 0.5
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
entity_effect <- preds2 - preds1
print(mean(entity_effect))
print(quantile(entity_effect, p=c(0.025, 0.975)))
mean(sign(entity_effect) == sign(mean(entity_effect))) 
# effect entity
# posterior mean: 3.5
# ci_lower: 2.3
# ci_upper: 4.9
# dircert: 100

# Extract "typical nh_category effect"
nd$nh_category <- -0.5
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$nh_category <- 0.5
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nhcat_effect <- preds2 - preds1
print(mean(nhcat_effect))
print(quantile(nhcat_effect, p=c(0.025, 0.975)))
mean(sign(nhcat_effect) == sign(mean(nhcat_effect)))
# effect nh_category
# posterior mean: 0.15
# ci_lower: -1.2
# ci_upper: 1.4
# dircert: 0.6


#### mct - full (WITHOUT GOLDFISH) ####
m <- read_rds("model_objects/mct_model_linear_age_without_goldfish.rds")
d <- m$data
demogs <- d %>%
  select(id, contains("_sum"), contains("_diff")) %>%
  unique

nd <- tibble(zage=0, gender=0, diet=1,
             exposure_sum = round(median(demogs$exposure_sum)),
             smart_sum = round(median(demogs$smart_sum)),
             sentient_sum = round(median(demogs$sentient_sum)),
             sim_sum = round(median(demogs$sim_sum)),
             exposure_diff = round(median(demogs$exposure_diff)),
             smart_diff = round(median(demogs$smart_diff)),
             sentient_diff = round(median(demogs$sentient_diff)),
             sim_diff = round(median(demogs$sim_diff)))

# Extracting "typical entity effect"
nd$nh_category <- 0
nd$entity <- -0.5
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$entity <- 0.5
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
entity_effect <- preds2 - preds1
print(mean(entity_effect))
print(quantile(entity_effect, p=c(0.025, 0.975)))
mean(sign(entity_effect) == sign(mean(entity_effect))) 
# effect entity
# posterior mean: 3
# ci_lower: 1.9
# ci_upper: 4.3
# dircert: 100

# Extract "typical nh_category effect"
nd$nh_category <- -0.5
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$nh_category <- 0.5
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nhcat_effect <- preds2 - preds1
print(mean(nhcat_effect))
print(quantile(nhcat_effect, p=c(0.025, 0.975)))
mean(sign(nhcat_effect) == sign(mean(nhcat_effect)))
# effect nh_category
# posterior mean: 0.95
# ci_lower: 0.04
# ci_upper: 1.8
# dircert: 0.98


#### dilemma (model including all human vs. animal dilemmas) ####
m <- read_rds("model_objects/dil_model_full.rds")
d <- m$data
demogs <- d %>%
  select(id, contains("_sum"), contains("_diff")) %>%
  unique

nd <- tibble(zage=0, gender=0, diet=1,
             exposure_sum = round(median(demogs$exposure_sum)),
             smart_sum = round(median(demogs$smart_sum)),
             sentient_sum = round(median(demogs$sentient_sum)),
             sim_sum = round(median(demogs$sim_sum)),
             exposure_diff = round(median(demogs$exposure_diff)),
             smart_diff = round(median(demogs$smart_diff)),
             sentient_diff = round(median(demogs$sentient_diff)),
             sim_diff = round(median(demogs$sim_diff)))

# Extracting "typical ratio effect"
nd$dilemma_category <- 0
nd$h_nh_ratio <- 1.000001
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$h_nh_ratio <- 2
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
h_nh_ratio_effect <- preds2 - preds1
print(mean(h_nh_ratio_effect))
print(quantile(h_nh_ratio_effect, p=c(0.025, 0.975)))
mean(sign(h_nh_ratio_effect) == sign(mean(h_nh_ratio_effect))) 
# effect ratio
# posterior mean: 2.5
# ci_lower: 2
# ci_upper: 3
# dircert: 1

# dilemma category
nd$h_nh_ratio <- 0
nd$dilemma_category <- -0.5
preds1 <- posterior_linpred(m, newdata=nd, re_formula=NA)
nd$dilemma_category <- 0.5
preds2 <- posterior_linpred(m, newdata=nd, re_formula=NA)
dilcat_effect <- preds2 - preds1
print(mean(dilcat_effect))
print(quantile(dilcat_effect, p=c(0.025, 0.975)))
mean(sign(dilcat_effect) == sign(mean(dilcat_effect))) 
# effect dilemma category
# posterior mean: 0.18
# ci_lower: -0.43
# ci_upper: 0.8
# dircert: 0.72

# add info for intercept 
nd$dilemma_category <- 0
nd$h_nh_ratio <- 0
intercept_gp <- posterior_linpred(m, newdata=nd, re_formula=NA)
print(mean(intercept_gp))
print(quantile(intercept_gp, p=c(0.025, 0.975)))
mean(sign(intercept_gp) == sign(mean(intercept_gp))) 
# intercept
# posterior mean: 6.2
# ci_lower: 2.7
# ci_upper: 9.5
# dircert: 1



#### Ordinal Predictors () ####

# Purpose: adjust posterior means (and CIs) of ordinal predictor variables 
# to reflect their full effect when changing from lowest to highes level.
# The default is the average effect per level (which might differ per step).

my_summary <- function(x, ...) {
  x %>%
    select(...) %>%
    pivot_longer(cols=everything(), names_to="effect", values_to="b") %>%
    group_by(effect) %>%
    summarise(posterior_mean = mean(b),
              ci_lower = quantile(b, p=0.025),
              ci_upper= quantile(b, p=0.975),
              dircert = mean(sign(b) == sign(mean(b)))) %>%
    kable() %>%
    return
}

#### mini - mct ####
m_mini_mct <- read_rds("model_objects/mct_model_full_mini.rds")
x <- as_draws_df(m_mini_mct)

my_summary(x,
           bsp_modiet,
           bsp_moexposure_sum,
           bsp_mosmart_sum,
           bsp_mosentient_sum,
           bsp_mosim_sum)

# diet - range: 1-3, length: 3 -> multiply with 2 // dircert = 55%
# posterior mean
-0.01*2 # -0.02
# ci_lower
-0.60*2 # -1.2
# ci_upper
0.71*2 # 1.4

# exposure sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 97%
# posterior mean
0.22*6 # 1.3
# ci_lower
0.00*6 # 0
# ci_upper
0.56*6 # 3.4

# smart sum - range: -6 - 6, length: 13 -> multiply with 12 // dircert = 100%
# posterior mean
0.31*12 # 3.7
# ci_lower
0.16*12 # 1.9
# ci_upper
0.49*12 # 5.9

# sentient sum - range: -12 - 12, length: 25 -> multiply with 24 // dircert = 99%
# posterior mean
-0.12*24 # -2.9
# ci_lower
-0.24*24 # -5.8
# ci_upper
-0.02*24 # -0.48

# similarity sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 80%
# posterior mean
0.06*6 # 0.36
# ci_lower
-0.09*6 # -0.54
# ci_upper
0.22*6 # 1.3


#### mct - full (WITH GOLDFISH) ####
m_mct <- read_rds("model_objects/mct_model_linear_age.rds")
x <- as_draws_df(m_mct)

my_summary(x,
           bsp_modiet,
           bsp_moexposure_sum,
           bsp_mosmart_sum,
           bsp_mosentient_sum,
           bsp_mosim_sum)

# diet - range: 1-3, length: 3 -> multiply with 2 // dircert = 59%
# posterior mean
-0.02*2 # -0.04
# ci_lower
-0.71*2 # -1.4
# ci_upper
0.98*2 # 2

# exposure sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 87%
# posterior mean
0.23*6 # 1.4
# ci_lower
-0.11*6 # -0.66
# ci_upper
0.77*6 # 4.6

# smart sum - range: -6 - 6, length: 13 -> multiply with 12 // dircert = 100%
# posterior mean
0.28*12 # 3.4
# ci_lower
0.11*12 # 1.3
# ci_upper
0.49*12 # 5.9

# sentient sum - range: -12 - 12, length: 25 -> multiply with 24 // dircert = 98%
# posterior mean
-0.12*24 # -2.9
# ci_lower
-0.27*24 # -6.5
# ci_upper
-0.00*24 # 0

# similarity sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 84%
# posterior mean
0.09*6 # 0.54
# ci_lower
-0.10*6 # -0.6
# ci_upper
0.30*6 # 1.8


#### mct - full (WITHOUT GOLDFISH) ####
m_mct_wg <- read_rds("model_objects/mct_model_linear_age_without_goldfish.rds")
x <- as_draws_df(m_mct_wg)

my_summary(x,
           bsp_modiet,
           bsp_moexposure_sum,
           bsp_mosmart_sum,
           bsp_mosentient_sum,
           bsp_mosim_sum)

# diet - range: 1-3, length: 3 -> multiply with 2 // dircert = 43%
# posterior mean
0.01*2 # 0.02
# ci_lower
-0.68*2 # -1.4
# ci_upper
1.04*2 # 2.1

# exposure sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 88%
# posterior mean
0.21*6 # 1.3
# ci_lower
-0.10*6 # -0.6
# ci_upper
0.70*6 # 4.2

# smart sum - range: -6 - 6, length: 13 -> multiply with 12 // dircert = 100%
# posterior mean
0.31*12 # 3.7
# ci_lower
0.13*12 # 1.6
# ci_upper
0.51*12 # 6.1

# sentient sum - range: -12 - 12, length: 25 -> multiply with 24 // dircert = 99%
# posterior mean
-0.13*24 # -3.1
# ci_lower
-0.28*24 # -6.7
# ci_upper
-0.01*24 # -0.24

# similarity sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 78%
# posterior mean
0.07*6 # 0.42
# ci_lower
-0.11*6 # -0.66
# ci_upper
0.26*6 # 1.6


#### dilemma (model including all human vs. animal dilemmas) ####
m_dil <- read_rds("model_objects/dil_model_full.rds")
x <- as_draws_df(m_dil)

my_summary(x,
           bsp_modiet,
           bsp_moexposure_sum,
           bsp_mosmart_sum,
           bsp_mosentient_sum,
           bsp_mosim_sum)

# diet - range: 1-3, length: 3 -> multiply with 2 dircert = 94%
# posterior mean
-0.94*2 # -1.9
# ci_lower
-2.31*2 # -4.6
# ci_upper
0.25*2 # 0.5

# exposure sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 90%
# posterior mean
-0.61*6 # -3.7
# ci_lower
-1.98*6 # -12
# ci_upper
0.18*6 # 1.1

# sentient sum - range: -12 - 12, length: 25 -> multiply with 24 // dircert = 87%
# posterior mean
-0.16*24 # -3.8
# ci_lower
-0.43*24 # -10
# ci_upper
0.13*24 # 3.1

# similarity sum - range: 2-8, length: 7 -> multiply with 6 // dircert = 99%
# posterior mean
-0.45*6 # -2.7
# ci_lower
-0.87*6 # -5.2
# ci_upper
-0.09*6 # -0.54

# smart sum - range: -6 - 6, length: 13 -> multiply with 12 // dircert = 100%
# posterior mean
0.89*12 # 11
# ci_lower
0.57*12 # 6.8
# ci_upper
1.24*12 # 15


#### cat_cow dilemma ####
m_dil_cat_cow <- read_rds("model_objects/dil_model_linear_age_comp_food.rds")
x <- as_draws_df(m_dil_cat_cow)

my_summary(x,
           bsp_modiet,
           bsp_moexposure_diff,
           bsp_mosmart_diff,
           bsp_mosentient_diff,
           bsp_mosim_diff)

# diet - range: 1-3, length: 3 -> multiply with 2 // dircert = 58%
# posterior mean
-0.07*2 # -0.14
# ci_lower
-0.79*2 # -1.6
# ci_upper
0.68*2 # 1.4

# exposure diff - range: -3 - 3, length: 7 -> multiply with 6 // dircert = 99%
# posterior mean
0.44*6 # 2.6
# ci_lower
0.08*6 # 0.48
# ci_upper
1.13*6 # 6.8

# sentient diff - range: -6 - 6, length: 13 -> multiply with 12 // dircert = 57%
# posterior mean
0.02*12 # 0.24
# ci_lower
-0.40*12 # -4.8
# ci_upper
0.39*12 # 4.7

## similarity diff - range: -3 - 3, length: 7 -> multiply with 6 // dircert = 65%
# posterior mean
0.07*6 # 0.42
# ci_lower
-0.32*6 # -1.9
# ci_upper
0.49*6 # 2.9

# smart diff - range: -3 - 3, length: 7 -> multiply with 6 // dircert = 97%
# posterior mean
0.40*6 # 2.4
# ci_lower
-0.02*6 # -0.12
# ci_upper
0.90*6 # 5.4
