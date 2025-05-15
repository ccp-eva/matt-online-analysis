library(tidyverse)
library(brms)

set.seed(123)

d <- read_csv("data/combined_mct.csv")
dir.create("model_objects", showWarnings=FALSE)

base_priors <- prior(normal(0, 1.5),  class="b", coef="entity") +
	       prior(normal(0, 1.5),  class="b", coef="nh_category") +
	       prior(exponential(5), class="sd")

indiv_priors <-	prior(normal(0, 1.5),  class="b", coef="gender") +
	        prior(normal(0, 1.5),  class="b", coef="modiet") +
	        prior(normal(0, 1.5),  class="b", coef="moexposure_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosmart_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosentient_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosim_sum") +
	        prior(normal(0, 0.75),  class="b")	# Interactions

gp_priors <- prior(exponential(10), class="sdgp")
	     prior(inv_gamma(1.6083562, 5*0.073606), class="lscale", coef="gpzage") +
	     prior(inv_gamma(1.6083562, 5*0.073606), class="lscale", coef="gpzageentity") +
	     prior(inv_gamma(1.6083562, 5*0.073606), class="lscale", coef="gpzagenh_category")

# reduced data set - only human, cat & cow
d_mini <- d %>% filter (mct_animal == "cow" | mct_animal == "cat" | mct_animal == "human")

# Full - reduced (mini) MCT 
m_mini <- brm(mct_position_numeric ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
                entity + gp(zage, by=entity) + gender:entity + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity +
                nh_category + gp(zage, by=nh_category) + gender:nh_category + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
                (1 + entity + nh_category|id),
              prior=base_priors + indiv_priors +
                prior(exponential(5), class="sdgp"),
              data=d_mini, family="cumulative", iter=5000, 
              chains=4, cores=4,  control = list(adapt_delta = 0.95), 
              save_pars = save_pars(all = TRUE))
m_mini <- add_criterion(m_mini, "loo", moment_match = TRUE)
write_rds(m_mini, "model_objects/mct_model_full_mini.rds")

# Without age
m_mini_no_age <- brm(mct_position_numeric ~ gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
                       entity + gender:entity + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity +
                       nh_category + gender:nh_category + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
                       (1 + entity + nh_category|id),
                     prior=base_priors + indiv_priors,
                     data=d_mini, family="cumulative", iter=5000,  
                     chains=4, cores=4,  control = list(adapt_delta = 0.95), 
                     save_pars = save_pars(all = TRUE))
m_mini_no_age <- add_criterion(m_mini_no_age, "loo", moment_match = TRUE)
write_rds(m_mini_no_age, "model_objects/mct_model_no_age_mini.rds")

# With linear age
m_mini_linear_age <- brm(mct_position_numeric ~ zage + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
                           entity + zage:entity + gender:entity + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity +
                           nh_category + zage:nh_category + gender:nh_category +  mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
                           (1+entity + nh_category|id),
                         prior=base_priors + indiv_priors +
                           prior(normal(0, 0.375),  class="b", coef="zage"),
                         data=d_mini, family="cumulative", iter=10000,  
                         chains=5, cores=5,  control = list(adapt_delta = 0.95), 
                         save_pars = save_pars(all = TRUE))
m_mini_linear_age <- add_criterion(m_mini_linear_age, "loo", moment_match = TRUE)
write_rds(m_mini_linear_age, "model_objects/mct_model_linear_age_mini.rds")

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
loo_compare(m_mini, m_mini_no_age, m_mini_linear_age, m_mini_no_preds)
