library(tidyverse)
library(brms)

m <- read_rds("model_objects/mct_model_full.rds")
d <- m$data

unique_ages <- read_csv("data/meta_data_odc.csv") %>%
	select(id, age) %>%
	filter(age > 0) %>%
	unique %>%
	pull(age)
scaled_ages <- scale(unique_ages)
age_center <- attr(scaled_ages, "scaled:center")
age_scale <- attr(scaled_ages, "scaled:scale")

add_missing_vars <- function(m, nd) {
	participants <- m$data %>%
		select(id, zage,
		       exposure_sum,  smart_sum,  sentient_sum,  sim_sum,
		       exposure_diff, smart_diff, sentient_diff, sim_diff,
		       diet) %>%
		unique()
	provided_cols <- colnames(nd)
	all_cols <- c(
	       "exposure_sum",  "smart_sum",  "sentient_sum",  "sim_sum",
	       "exposure_diff", "smart_diff", "sentient_diff", "sim_diff"
	       )
	for(x in all_cols) {
		if(!(x %in% provided_cols)) {
			nd[[x]] <- median(participants[[x]])
		}
	}
	if(!("zage" %in% provided_cols)) {  
		nd$zage <- 0
	}
	if(!("gender" %in% provided_cols)) {  
		nd$gender <- 0
	}
	if(!("diet" %in% provided_cols)) {  
		nd$diet <- 1
	}
	return(nd)
}

get_preds <- function(m, nd) {
	nd <- add_missing_vars(m, nd)
	preds <- posterior_epred(m, newdata=nd, transform=TRUE,
				 re_formula=mct_position_numeric ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) + nonhuman + gp(zage, by = nonhuman) + mo(diet):nonhuman + mo(exposure_sum):nonhuman + mo(smart_sum):nonhuman + mo(sentient_sum):nonhuman + mo(sim_sum):nonhuman + nh_category + gp(zage, by = nh_category) + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category + (0 + nh_category | mct_animal))
	nd$`First circle` <- colMeans(preds[,,1])
	nd$`Second circle` <- colMeans(preds[,,2])
	nd$`Third circle` <- colMeans(preds[,,3])
	return(nd)
}

prep_for_plot <- function(d) {
	d %>%
	pivot_longer(cols=c("First circle", "Second circle", "Third circle"), names_to="circle", values_to="prob") %>%
	mutate(circle = factor(circle, c("First circle", "Second circle", "Third circle")),
	       group = case_when(mct_animal == "human" ~ "Human",
	                         mct_animal %in% c("sheep", "chicken", "cow", "pig") ~ "Food animal",
	                         mct_animal %in% c("cat", "dog", "rabbit", "goldfish") ~ "Companion animal"),
	       mct_animal = factor(mct_animal, c("pig", "sheep", "chicken", "cow", "goldfish", "rabbit", "cat", "dog", "human"))) %>%
	return
}


###############################################################################
# Average predictions plot
###############################################################################

nd <- d %>%
	select(nonhuman, nh_category, mct_animal) %>%
	unique()

p <- get_preds(m, nd) %>%
	select(mct_animal, `First circle`, `Second circle`, `Third circle`) %>%
	prep_for_plot() %>%
	ggplot() +
	geom_col(aes(x=circle, y=prob, fill=group)) +
	facet_wrap(~mct_animal)
ggsave("plots/average_mct_preds.png", plot=p, scale=0.5)


###############################################################################
# Smart sum plot
###############################################################################

nd <- tibble(nonhuman=numeric(), nh_category=numeric(), mct_animal=character(), smart_sum=integer())
for(z in min(d$smart_sum):max(d$smart_sum)) {
	r <- d %>%
		select(nonhuman, nh_category, mct_animal) %>%
		unique()
	r$smart_sum <- z
	nd <- add_row(nd, r)
}

p <- get_preds(m, nd) %>%
	select(mct_animal, smart_sum, `First circle`, `Second circle`, `Third circle`) %>%
	prep_for_plot() %>%
	ggplot() +
	geom_col(aes(x=circle, y=prob, fill=group)) +
	facet_grid(smart_sum ~ mct_animal)
ggsave("plots/circle_preds_by_smart_sum.png", plot=p, scale=0.5)

###############################################################################
# Age plots
###############################################################################

do_binned_age_plot <- function(N=10) {
	# Split sampled age range into N equal bins
	unique_ages <- d %>%
		select(id, zage) %>%
		unique %>%
		pull(zage)
	cutpoints <- quantile(unique_ages, probs=(1/N)*0:N)
	cutpoints_years <- round(cutpoints*age_scale + age_center)
	age_bracket_labels <- character()
	for(i in 1:N) {
		age_bracket_labels[i] <- paste(cutpoints_years[i], "-", cutpoints_years[i+1] - 1, " years", sep="")
	}

	# For each age bin, take equally spaced ages along the way (steps of 0.1)
	# and get predictions from the model for each.
	# Then average over them all to get predictions for the bin as a whole.
	# Add each bin's predictions to an overall result table, plot_t
	plot_t <- tibble(nonhuman=numeric(), nh_category=numeric(), mct_animal=character(), `First circle`=numeric(), `Second circle`=numeric(), `Third Circle`=numeric())
	for(i in 1:N) {
		nd <- tibble(nonhuman=numeric(), nh_category=numeric(), mct_animal=character(), zage=numeric())
		for(j in seq(cutpoints[i], cutpoints[i+1], 0.1)) {
			nd_inner <- m$data %>%
				select(nonhuman, nh_category, mct_animal) %>%
				unique
			nd_inner$zage <- j
			nd <- add_row(nd, nd_inner)
		}
		nd <- add_missing_vars(m, nd)
		nd <- get_preds(m, nd) %>%
			group_by(nonhuman, nh_category, mct_animal) %>%
			summarise(`First circle` = mean(`First circle`),
				  `Second circle` = mean(`Second circle`),
				  `Third circle` = mean(`Third circle`))
		nd$age_bracket <- i
		plot_t <- rbind(plot_t, nd)
	}

	# Now plot the averaged predictions
	p <- plot_t %>%
		ungroup() %>%
		prep_for_plot() %>%
		mutate(age_bracket = factor(age_bracket, labels=age_bracket_labels)) %>%
		ggplot() +
		geom_col(aes(x=circle, y=prob, fill=group)) +
		facet_grid(age_bracket~mct_animal)

	# Done
	return(p)
}

p <- do_binned_age_plot(5)
ggsave("plots/mct_age_5bins.png", plot=p, scale=0.5)

p <- do_binned_age_plot(10)
ggsave("plots/mct_age_10bins.png", plot=p, scale=0.5)

do_alt_binned_age_plot <- function(N=10) {
	# Split sampled age range into N equal bins
	unique_ages <- d %>%
		select(id, zage) %>%
		unique %>%
		pull(zage)
	cutpoints <- quantile(unique_ages, probs=(1/N)*0:N)
	cutpoints_years <- round(cutpoints*age_scale + age_center)
	age_bracket_labels <- character()
	for(i in 1:N) {
		age_bracket_labels[i] <- paste(cutpoints_years[i], "-", cutpoints_years[i+1] - 1, " years", sep="")
	}

	# For each age bin, take equally spaced ages along the way (steps of 0.1)
	# and get predictions from the model for each.
	# Then average over them all to get predictions for the bin as a whole.
	# Add each bin's predictions to an overall result table, plot_t
	plot_t <- tibble(nonhuman=numeric(), nh_category=numeric(), mct_animal=character(), `First circle`=numeric(), `Second circle`=numeric(), `Third Circle`=numeric())
	for(i in 1:N) {
		nd <- tibble(nonhuman=numeric(), nh_category=numeric(), mct_animal=character(), zage=numeric())
		for(j in seq(cutpoints[i], cutpoints[i+1], 0.1)) {
			nd_inner <- m$data %>%
				select(nonhuman, nh_category, mct_animal) %>%
				filter(mct_animal %in% c("human", "cow", "cat")) %>%
				unique
			nd_inner$zage <- j
			nd <- add_row(nd, nd_inner)
		}
		nd <- add_missing_vars(m, nd)

		preds <- posterior_epred(m, newdata=nd, #transform=TRUE,
				 re_formula=mct_position_numeric ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) + nonhuman + gp(zage, by = nonhuman) + mo(diet):nonhuman + mo(exposure_sum):nonhuman + mo(smart_sum):nonhuman + mo(sentient_sum):nonhuman + mo(sim_sum):nonhuman + nh_category + gp(zage, by = nh_category) + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category + (0 + nh_category | mct_animal))

		lord_t <- tibble(nonhuman=numeric(), nh_category=numeric(), `Third circle`=numeric())
		for(j in 1:nrow(nd)) {
			lord_t <- add_row(lord_t,
					  nonhuman=nd$nonhuman[j],
					  nh_category=nd$nh_category[j],
					  `Third circle` = preds[,j,3])
		}

		lord <- lord_t %>%
			group_by(nonhuman, nh_category) %>%
			summarise(mean = mean(`Third circle`),
				  hpd_lo = quantile(`Third circle`, probs=0.025),
				  hpd_hi = quantile(`Third circle`, probs=0.975))


		lord$age_bracket <- i
		plot_t <- rbind(plot_t, lord)
	}

	# Now plot the averaged predictions
	p <- plot_t %>%
		ungroup() %>%
#		prep_for_plot() %>%
		mutate(age_bracket = factor(age_bracket, labels=age_bracket_labels),
	       group = case_when(nh_category == -0.5 ~ "Food animal",
	                         nh_category == +0.5 ~ "Companion animal",
	                         nh_category == 0.0~ "Human")
		       ) %>%
		ggplot() +
		geom_line(aes(x=age_bracket, y=mean, color=group, group=group)) +
		geom_ribbon(aes(x=age_bracket, ymin=hpd_lo, ymax=hpd_hi, fill=group, group=group), alpha=0.25)

	# Done
	return(p)
}

p <- do_alt_binned_age_plot(10)
ggsave("plots/mct_age_alt_10.png", plot=p, scale=0.5)
