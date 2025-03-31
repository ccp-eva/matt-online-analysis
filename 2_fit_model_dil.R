library(tidyverse)
library(brms)

set.seed(1234)

d <- read_csv("data/combined_dil.csv")
dir.create("model_objects", showWarnings=FALSE)

base_priors <- prior(normal(0, 1.5),  class="b", coef="dilemma_category") +
	       prior(normal(0, 1.5),  class="b", coef="h_nh_ratio") +
	       prior(normal(0, 0.75),  class="b") +	# Interactions
	       prior(exponential(5), class="sd")

indiv_priors <-	prior(normal(0, 1.5),  class="b", coef="gender") +
	        prior(normal(0, 1.5),  class="b", coef="modiet") +
	        prior(normal(0, 1.5),  class="b", coef="moexposure_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosmart_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosentient_sum") +
	        prior(normal(0, 1.5),  class="b", coef="mosim_sum")

# ADJUSTMENT as in mini mct
d$sentient_sum[d$sentient_sum < -1] <- -1
d$smart_sum[d$smart_sum < -2] <- -2
#d$exposure_diff[d$exposure_diff > 1] <- 2

#
#hist(d$smart_diff)
#table(d$smart_diff)
#hist(d$sentient_diff)
#table(d$sentient_diff)
#hist(d$exposure_diff)
#table(d$exposure_diff) # all above 1 -> 2
#hist(d$exposure_sum)
#table(d$exposure_sum) 
#hist(d$sim_sum)
#table(d$sim_sum) 
#hist(d$sim_diff)
#table(d$sim_diff) 

# Full model
m <- brm(choice ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		   dilemma_category + gp(zage, by=dilemma_category) + gender:dilemma_category + mo(diet):dilemma_category + mo(exposure_diff):dilemma_category + mo(smart_diff):dilemma_category + mo(sentient_diff):dilemma_category + mo(sim_diff):dilemma_category +
		   h_nh_ratio + gp(zage, by=h_nh_ratio) + gender:h_nh_ratio + mo(diet):h_nh_ratio + mo(exposure_sum):h_nh_ratio + mo(smart_sum):h_nh_ratio + mo(sentient_sum):h_nh_ratio + mo(sim_sum):h_nh_ratio +
		   dilemma_category:h_nh_ratio +
		   (1 + dilemma_category*h_nh_ratio | id),
	  prior=base_priors + indiv_priors +
	        prior(exponential(5), class="sdgp"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.999), save_pars = save_pars(all = TRUE))
m <- add_criterion(m, "loo", moment_match = TRUE)
write_rds(m, "model_objects/dil_model_full.rds")

loo_m <- loo(m)
print(loo_m, digits = 3)
problematic_obs <- which(loo_m$diagnostics$pareto_k > 0.7)
print(problematic_obs)


# Without age
m_no_age <- brm(choice ~ gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		  dilemma_category + gender:dilemma_category + mo(diet):dilemma_category + mo(exposure_diff):dilemma_category + mo(smart_diff):dilemma_category + mo(sentient_diff):dilemma_category + mo(sim_diff):dilemma_category +
		   h_nh_ratio + gender:h_nh_ratio + mo(diet):h_nh_ratio + mo(exposure_sum):h_nh_ratio + mo(smart_sum):h_nh_ratio + mo(sentient_sum):h_nh_ratio + mo(sim_sum):h_nh_ratio +
		   dilemma_category:h_nh_ratio +
		   (1 + dilemma_category*h_nh_ratio | id),
	  prior=base_priors + indiv_priors,
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.85), save_pars = save_pars(all = TRUE))
m_no_age <- add_criterion(m_no_age, "loo", moment_match = TRUE)
write_rds(m_no_age, "model_objects/dil_model_no_age.rds")

# With linear age
m_linear_age <- brm(choice ~ zage + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) +
		   dilemma_category + zage:dilemma_category + gender:dilemma_category + mo(diet):dilemma_category + mo(exposure_diff):dilemma_category + mo(smart_diff):dilemma_category + mo(sentient_diff):dilemma_category + mo(sim_diff):dilemma_category +
		   h_nh_ratio + zage:h_nh_ratio + gender:h_nh_ratio + mo(diet):h_nh_ratio + mo(exposure_sum):h_nh_ratio + mo(smart_sum):h_nh_ratio + mo(sentient_sum):h_nh_ratio + mo(sim_sum):h_nh_ratio +
		   dilemma_category:h_nh_ratio +
		   (1 + dilemma_category*h_nh_ratio|id),
	  prior=base_priors + indiv_priors +
	        prior(normal(0, 0.375),  class="b", coef="zage"),
	  data=d, family="cumulative", iter=3000, chains=4, cores=4, control=list(adapt_delta=0.85), save_pars = save_pars(all = TRUE))
m_linear_age <- add_criterion(m_linear_age, "loo", moment_match = TRUE)
write_rds(m_linear_age, "model_objects/dil_model_linear_age.rds")

# Without individual predictors
m_no_preds <- brm(choice ~ gp(zage) + 
		           dilemma_category + gp(zage, by=dilemma_category) +
	                   h_nh_ratio + gp(zage, by=h_nh_ratio) + 
		           dilemma_category:h_nh_ratio +
                          (1 + dilemma_category*h_nh_ratio|id),
	  prior=base_priors +
	        prior(exponential(5), class="sdgp"),
	  data=d, family="cumulative", iter=8000, chains=4, cores=4, control=list(adapt_delta=0.95), save_pars = save_pars(all = TRUE))
m_no_preds <- add_criterion(m_no_preds, "loo", moment_match = TRUE)
write_rds(m_no_preds, "model_objects/dil_model_no_preds.rds")

#
loo_compare(m, m_no_age, m_linear_age, m_no_preds)
