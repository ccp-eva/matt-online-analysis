library(tidyverse)
library(brms)

d <- read_csv("data/combined_dil.csv")
dir.create("model_objects", showWarnings=FALSE)

# Full model
m <- brm(choice ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		   dilemma_category + gp(zage, by=dilemma_category) + mo(diet):dilemma_category + mo(exposure_diff):dilemma_category + mo(smart_diff):dilemma_category + mo(sentient_diff):dilemma_category + mo(sim_diff):dilemma_category +
		   log_relation + gp(zage, by=log_relation) + mo(diet):log_relation + mo(exposure_sum):log_relation + mo(smart_sum):log_relation + mo(sentient_sum):log_relation + mo(sim_sum):log_relation +
		   (1+dilemma_category+log_relation|id),
	  prior=prior(normal(0, 10), class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="dilemma_category") +	# Main effects
	        prior(normal(0, 5),  class="b", coef="gender") +
	        prior(normal(0, 5),  class="b", coef="log_relation") +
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
write_rds(m, "model_objects/dil_model_full.rds")

# Without age
m_no_age <- brm(choice ~ gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		  dilemma_category + mo(diet):dilemma_category + mo(exposure_diff):dilemma_category + mo(smart_diff):dilemma_category + mo(sentient_diff):dilemma_category + mo(sim_diff):dilemma_category +
		   log_relation + mo(diet):log_relation + mo(exposure_sum):log_relation + mo(smart_sum):log_relation + mo(sentient_sum):log_relation + mo(sim_sum):log_relation +
		   (1+dilemma_category+log_relation|id),
	  prior=prior(normal(0, 10), class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="dilemma_category") +	# Main effects
	        prior(normal(0, 5),  class="b", coef="gender") +
	        prior(normal(0, 5),  class="b", coef="log_relation") +
	        prior(normal(0, 5),  class="b", coef="modiet") +
	        prior(normal(0, 5),  class="b", coef="moexposure_sum") +
	        prior(normal(0, 5),  class="b", coef="mosmart_sum") +
	        prior(normal(0, 5),  class="b", coef="mosentient_sum") +
	        prior(normal(0, 5),  class="b", coef="mosim_sum") +
	        prior(normal(0, 2.5),  class="b") +	# Interactions
	        prior(exponential(5), class="sd"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.85), save_pars = save_pars(all = TRUE))
m_no_age <- add_criterion(m_no_age, "loo")
write_rds(m_no_age, "model_objects/dil_model_no_age.rds")

# With linear age
m_linear_age <- brm(choice ~ zage + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		   dilemma_category + zage:dilemma_category + mo(diet):dilemma_category + mo(exposure_diff):dilemma_category + mo(smart_diff):dilemma_category + mo(sentient_diff):dilemma_category + mo(sim_diff):dilemma_category +
		   log_relation + zage:log_relation + mo(diet):log_relation + mo(exposure_sum):log_relation + mo(smart_sum):log_relation + mo(sentient_sum):log_relation + mo(sim_sum):log_relation +
		   (1+dilemma_category+log_relation|id),
	  prior=prior(normal(0, 10), class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="dilemma_category") +	# Main effects
	        prior(normal(0, 5),  class="b", coef="gender") +
	        prior(normal(0, 5),  class="b", coef="log_relation") +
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
write_rds(m_linear_age, "model_objects/dil_model_linear_age.rds")

# Without individual predictors
m_no_preds <- brm(choice ~ gp(zage) + 
		   dilemma_category + gp(zage, by=dilemma_category) +
		   log_relation + gp(zage, by=log_relation) +
		   (1+dilemma_category+log_relation|id),
	  prior=prior(normal(0, 10), class="Intercept") +
	        prior(normal(0, 5),  class="Intercept") +
	        prior(normal(0, 5),  class="b", coef="dilemma_category") +
	        prior(normal(0, 5),  class="b", coef="log_relation") +
	        prior(exponential(5), class="sdgp") +
	        prior(exponential(5), class="sd"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.85), save_pars = save_pars(all = TRUE))
m_no_preds <- add_criterion(m_no_preds, "loo")
write_rds(m_no_preds, "model_objects/dil_model_no_preds.rds")
