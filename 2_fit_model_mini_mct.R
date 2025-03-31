library(tidyverse)
library(brms)

set.seed(123)

d <- read_csv("data/combined_mct.csv")
dir.create("model_objects", showWarnings=FALSE)

base_priors <- prior(normal(0, 1.5),  class="b", coef="entity") +
	       prior(normal(0, 1.5),  class="b", coef="nh_category") +
	       prior(exponential(1.5), class="sd")

indiv_priors <-	prior(normal(0, 1.5),  class="b", coef="gender") +
	        prior(normal(0, 1.5),  class="b", coef="modiet") +
	        prior(normal(0, 1.5),  class="b", coef="moexposure_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosmart_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosentient_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosim_sum") +
	        prior(normal(0, 0.75),  class="b")	# Interactions

gp_priors <- prior(exponential(5), class="sdgp")

# reduced dataset
d_mini <- d %>% filter (mct_animal == "cow" | mct_animal == "cat" | mct_animal == "human")

# re-mapping values to increase stability
table(d_mini$sentient_sum)
hist(d_mini$sentient_sum)
table(d_mini$smart_sum)
hist(d_mini$smart_sum)
# 
d_mini$sentient_sum[d_mini$sentient_sum < -1] <- -1
d_mini$smart_sum[d_mini$smart_sum < -2] <- -2

# alternative
# d_mini$sentient_sum[d_mini$sentient_sum < -1] <- -1
# d_mini$smart_sum[d_mini$smart_sum < -2] <- -2

# Full - reduced (mini) MCT - only cat & cow)
m_mini <- brm(mct_position_numeric ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
                entity + gp(zage, by=entity) + gender:entity + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity +
                nh_category + gp(zage, by=nh_category) + gender:nh_category + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
                (1 + entity + nh_category|id),
              prior=base_priors + indiv_priors +
                prior(exponential(5), class="sdgp"),
              data=d_mini, family="cumulative", iter=5000, 
              chains=4, cores=4,  control = list(adapt_delta = 0.95), 
              save_pars = save_pars(all = TRUE))
m_mini <- add_criterion(m_mini, "loo", moment_match = TRUE, reloo = TRUE)
write_rds(m_mini, "model_objects/mct_model_full_mini.rds")
summary(m_mini)

loo_mini <- loo(m_mini)
print(loo_mini, digits = 3)
d_mini[16, ]


# Without age
m_mini_no_age <- brm(mct_position_numeric ~ gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
                       entity + gender:entity + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity +
                       nh_category + gender:nh_category + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
                       (1 + entity + nh_category|id),
                     prior=base_priors + indiv_priors,
                     data=d_mini, family="cumulative", iter=5000,  
                     chains=4, cores=4,  control = list(adapt_delta = 0.95), 
                     save_pars = save_pars(all = TRUE))
m_mini_no_age <- add_criterion(m_mini_no_age, "loo", moment_match = TRUE, reloo = TRUE)
write_rds(m_mini_no_age, "model_objects/mct_model_no_age_mini.rds")

d_mini[16, ]
loo_mini_no_age <- loo(m_mini_no_age)
print(loo_mini_no_age, digits = 3)

# With linear age
m_mini_linear_age <- brm(mct_position_numeric ~ zage + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
                           entity + zage:entity + gender:entity + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity +
                           nh_category + zage:nh_category + gender:nh_category +  mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
                           (1+entity + nh_category|id),
                         prior=base_priors + indiv_priors +
                           prior(normal(0, 1.5),  class="b", coef="zage"),
                         data=d_mini, family="cumulative", iter=10000,  
                         chains=5, cores=5,  control = list(adapt_delta = 0.95), 
                         save_pars = save_pars(all = TRUE))
m_mini_linear_age <- add_criterion(m_mini_linear_age, "loo", moment_match = TRUE, reloo = TRUE)
write_rds(m_mini_linear_age, "model_objects/mct_model_linear_age_mini.rds")

d_mini[16, ]

# Without individual predictors
m_mini_no_preds <- brm(mct_position_numeric ~ gp(zage) +
                         entity + gp(zage, by=entity) +
                         nh_category + gp(zage, by=nh_category) +
                         (1 + entity + nh_category|id),
                       prior=base_priors +
                         prior(exponential(5), class="sdgp"),
                       data=d_mini, family="cumulative", iter=10000,
                       chains=5, cores=5,  control = list(adapt_delta = 0.9999), 
                       save_pars = save_pars(all = TRUE))
m_mini_no_preds <- add_criterion(m_mini_no_preds, "loo", moment_match = TRUE)
write_rds(m_mini_no_preds, "model_objects/mct_model_no_preds_mini.rds")

# Comparison
# m_mini <- read_rds("model_objects/mct_model_full_mini.rds")
# m_mini_no_age <- read_rds("model_objects/mct_model_no_age_mini.rds")
# m_mini_linear_age <- read_rds("model_objects/mct_model_linear_age_mini.rds")
loo_compare(m_mini, m_mini_no_age, m_mini_linear_age, m_mini_no_preds)



# Inspections of best-fitting model
# Model fit
pp_check(m_mini, ndraws = 50)
pp_check(m_mini, ndraws=70, type="dens_overlay_grouped", group="entity")
pp_check(m_mini, ndraws=70, type="dens_overlay_grouped", group="nh_category")
pp_check(m_mini, ndraws=100, type="dens_overlay_grouped", group="smart_sum")
pp_check(m_mini, ndraws=100, type="dens_overlay_grouped", group="sentient_sum")


###
pairs(m_mini, variable = c("b_gender", "b_nh_category", "b_entity"))
pairs(m_mini, variable = c("b_gender:nh_category", "b_nh_category"))
pairs(m_mini, variable = c("cor_id__Intercept__entity", "cor_id__Intercept__nh_category", "cor_id__entity__nh_category"))
pairs(m_mini, variable=c("bsp_modiet", "bsp_moexposure_sum", "bsp_mosmart_sum", "bsp_mosentient_sum", "bsp_mosim_sum"))

# pairs(m_mini_no_age, variable=c("bsp_nh_category:moexposure_diff", "bsp_nh_category:mosmart_diff", "bsp_nh_category:mosentient_diff", "bsp_nh_category:mosim_diff"))
# pairs(m_mini_no_age, variable=c("bsp_moexposure_sum:entity", "bsp_mosmart_sum:entity", "bsp_mosentient_sum:entity", "bsp_mosim_sum:entity"))

# effect summaries
library(posterior)
library(matrixStats)
library(knitr)

my_summary <- function(x, ...) {
  x %>%
    select(...) %>%
    pivot_longer(cols=everything(), names_to="effect", values_to="b") %>%
    group_by(effect) %>%
    summarise(posterior_mean = mean(b),
              hpd_lower = quantile(b, p=0.025),
              hpd_upper= quantile(b, p=0.975),
              dircert = mean(sign(b) == sign(mean(b)))) %>%
    kable() %>%
    return
}
names(x)
x <- as_draws_df(m_mini)
my_summary(x,
           b_entity,
           `b_gender:entity`,
           `bsp_modiet:entity`,
           `bsp_moexposure_sum:entity`,
           `bsp_mosmart_sum:entity`,
           `bsp_mosentient_sum:entity`,
           `bsp_mosim_sum:entity`)
my_summary(x,
           b_nh_category,
           `b_gender:nh_category`,
           `bsp_modiet:nh_category`,
           `bsp_nh_category:moexposure_diff`,
           `bsp_nh_category:mosmart_diff`,
           `bsp_nh_category:mosentient_diff`,
           `bsp_nh_category:mosim_diff`)
my_summary(x,
           "sd_id__Intercept",
           "sd_id__entity",
           "sd_id__nh_category",
           "cor_id__Intercept__entity",
           "cor_id__Intercept__nh_category",
           "cor_id__entity__nh_category"
)
