library(tidyverse)
library(brms)

d <- read_csv("data/combined_mct.csv")
dir.create("model_objects", showWarnings=FALSE)

# Full
m <- brm(mct_position_numeric ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		   nonhuman + gp(zage, by=nonhuman) + mo(diet):nonhuman + mo(exposure_sum):nonhuman + mo(smart_sum):nonhuman + mo(sentient_sum):nonhuman + mo(sim_sum):nonhuman +
		   nh_category + gp(zage, by=nh_category) + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
		   (0 + nh_category|mct_animal) +
		   (1+nonhuman+nh_category|id),
	  prior=prior(normal(0, 10), class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="nonhuman") +	# Main effects
	        prior(normal(0, 5),  class="b", coef="nh_category") +
	        prior(normal(0, 5),  class="b", coef="gender") +
	        prior(normal(0, 5),  class="b", coef="modiet") +
	        prior(normal(0, 5),  class="b", coef="moexposure_sum") +
	        prior(normal(0, 5),  class="b", coef="mosmart_sum") +
	        prior(normal(0, 5),  class="b", coef="mosentient_sum") +
	        prior(normal(0, 5),  class="b", coef="mosim_sum") +
	        prior(normal(0, 2.5),  class="b") +	# Interactions
	        prior(exponential(5), class="sdgp") +
	        prior(exponential(5), class="sd"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.95), save_pars = save_pars(all = TRUE))
m <- add_criterion(m, "loo")
write_rds(m, "model_objects/mct_model_full.rds")

# Without age
m_no_age <- brm(mct_position_numeric ~ gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		   nonhuman + mo(diet):nonhuman + mo(exposure_sum):nonhuman + mo(smart_sum):nonhuman + mo(sentient_sum):nonhuman + mo(sim_sum):nonhuman +
		   nh_category + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
		   (0 + nh_category|mct_animal) +
		   (1+nonhuman+nh_category|id),
	  prior=prior(normal(0, 10), class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="nonhuman") +	# Main effects
	        prior(normal(0, 5),  class="b", coef="nh_category") +
	        prior(normal(0, 5),  class="b", coef="gender") +
	        prior(normal(0, 5),  class="b", coef="modiet") +
	        prior(normal(0, 5),  class="b", coef="moexposure_sum") +
	        prior(normal(0, 5),  class="b", coef="mosmart_sum") +
	        prior(normal(0, 5),  class="b", coef="mosentient_sum") +
	        prior(normal(0, 5),  class="b", coef="mosim_sum") +
	        prior(normal(0, 2.5),  class="b") +	# Interactions
	        prior(exponential(5), class="sd"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.85), save_pars = save_pars(all = TRUE))
m_no_age <- add_criterion(m_no_age, "loo")
write_rds(m_no_age, "model_objects/mct_model_no_age.rds")

# With linear age
m_linear_age <- brm(mct_position_numeric ~ zage + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		   nonhuman + zage:nonhuman + mo(diet):nonhuman + mo(exposure_sum):nonhuman + mo(smart_sum):nonhuman + mo(sentient_sum):nonhuman + mo(sim_sum):nonhuman +
		   nh_category + zage:nh_category + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category +
		   (0 + nh_category|mct_animal) +
		   (1+nonhuman+nh_category|id),
	  prior=prior(normal(0, 10), class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="nonhuman") +	# Main effects
	        prior(normal(0, 5),  class="b", coef="nh_category") +
	        prior(normal(0, 5),  class="b", coef="gender") +
	        prior(normal(0, 5),  class="b", coef="modiet") +
	        prior(normal(0, 5),  class="b", coef="moexposure_sum") +
	        prior(normal(0, 5),  class="b", coef="mosmart_sum") +
	        prior(normal(0, 5),  class="b", coef="mosentient_sum") +
	        prior(normal(0, 5),  class="b", coef="mosim_sum") +
	        prior(normal(0, 2.5),  class="b", coef="zage") +
	        prior(normal(0, 2.5),  class="b") +	# Interactions
	        prior(exponential(5), class="sd"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.85), save_pars = save_pars(all = TRUE))
m_linear_age <- add_criterion(m_linear_age, "loo")
write_rds(m_linear_age, "model_objects/mct_model_linear_age.rds")

# Without individual predictors
m_no_preds <- brm(mct_position_numeric ~ gp(zage) +
		   nonhuman + gp(zage, by=nonhuman) +
		   nh_category + gp(zage, by=nh_category) +
		   (0 + nh_category|mct_animal) +
		   (1+nonhuman+nh_category|id),
	  prior=prior(normal(0, 10),  class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="nonhuman") +
	        prior(normal(0, 5),  class="b", coef="nh_category") +
	        prior(exponential(5), class="sdgp") +
	        prior(exponential(5), class="sd"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.85), save_pars = save_pars(all = TRUE))
m_no_preds <- add_criterion(m_no_preds, "loo")
write_rds(m_no_preds, "model_objects/mct_model_no_preds.rds")
