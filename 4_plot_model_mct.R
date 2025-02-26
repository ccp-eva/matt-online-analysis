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
				 re_formula=mct_position_numeric ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) + entity + gp(zage, by = entity) + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity + nh_category + gp(zage, by = nh_category) + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category + (0 + nh_category | mct_animal))
	nd$`First` <- colMeans(preds[,,1])
	nd$`Second` <- colMeans(preds[,,2])
	nd$`Third` <- colMeans(preds[,,3])
	return(nd)
}

prep_for_plot <- function(d) {
	d %>%
	pivot_longer(cols=c("First", "Second", "Third"), names_to="circle", values_to="prob") %>%
	mutate(circle = factor(circle, c("First", "Second", "Third")),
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
	select(entity, nh_category, mct_animal) %>%
	unique()

p <- get_preds(m, nd) %>%
	select(mct_animal, `First`, `Second`, `Third`) %>%
	prep_for_plot() %>%
	ggplot() +
	geom_col(aes(x=circle, y=prob, fill=group)) +
	facet_wrap(~mct_animal, nrow=1) +
	theme_light() +
	scale_fill_manual(name="Group", values = c("orange1", "orangered2", "royalblue2")) +
	xlab("Circle") +
	ylab("Probability of choosing circle") +
	theme(aspect.ratio = 1,
	      axis.title = element_text(size=6),
	      axis.text = element_text(size=4),
	      axis.text.x = element_text(size=3, angle=45),
	      legend.title = element_text(size=6),
	      legend.text = element_text(size=4),
	      legend.key.height = unit(3, "mm"),
	      legend.key.width = unit(3, "mm"),
	      strip.background = element_rect(fill="grey90"),
	      strip.text = element_text(colour="black", size=4))

ggsave("plots/average_mct_preds.png", plot=p, dpi=600, width=160, height=30, units="mm")


###############################################################################
# Smart sum plot
###############################################################################

nd <- tibble(entity=numeric(), nh_category=numeric(), mct_animal=character(), smart_sum=integer())
for(z in min(d$smart_sum):max(d$smart_sum)) {
	r <- d %>%
		select(entity, nh_category, mct_animal) %>%
		unique()
	r$smart_sum <- z
	nd <- add_row(nd, r)
}

p <- get_preds(m, nd) %>%
	select(mct_animal, smart_sum, `First`, `Second`, `Third`) %>%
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
	plot_t <- tibble(entity=numeric(), nh_category=numeric(), mct_animal=character(), `First`=numeric(), `Second`=numeric(), `Third`=numeric())
	for(i in 1:N) {
		nd <- tibble(entity=numeric(), nh_category=numeric(), mct_animal=character(), zage=numeric())
		for(j in seq(cutpoints[i], cutpoints[i+1], 0.1)) {
			nd_inner <- m$data %>%
				select(entity, nh_category, mct_animal) %>%
				unique
			nd_inner$zage <- j
			nd <- add_row(nd, nd_inner)
		}
		nd <- add_missing_vars(m, nd)
		nd <- get_preds(m, nd) %>%
			group_by(entity, nh_category, mct_animal) %>%
			summarise(`First` = mean(`First`),
				  `Second` = mean(`Second`),
				  `Third` = mean(`Third`))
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
		facet_grid(age_bracket~mct_animal) +
		scale_fill_manual(name="Group", values = c("orange1", "orangered2", "royalblue2")) +
		xlab("Circle") +
		ylab("Probability of choosing circle") +
		theme(
		      axis.title = element_text(size=6),
		      axis.text = element_text(size=4),
		      legend.title = element_text(size=6),
		      legend.text = element_text(size=4),
		      legend.key.height = unit(3, "mm"),
		      legend.key.width = unit(3, "mm"),
		      strip.background = element_rect(fill="grey90"),
		      strip.text = element_text(colour="black", size=4))
	if(N > 6) {
		p <- p + theme(axis.text.x = element_text(size=3, angle=45))
	} else {
		p <- p + theme(axis.text.x = element_text(size=4, angle=45))
	}

	# Done
	return(p)
}

p <- do_binned_age_plot(5)
ggsave("plots/mct_age_5bins.png", plot=p, dpi=600, width=160, height=80, units="mm")
p <- do_binned_age_plot(6)
ggsave("plots/mct_age_6bins.png", plot=p, dpi=600, width=160, height=80, units="mm")
p <- do_binned_age_plot(8)
ggsave("plots/mct_age_8bins.png", plot=p, dpi=600, width=160, height=80, units="mm")
p <- do_binned_age_plot(10)
ggsave("plots/mct_age_10bins.png", plot=p, dpi=600, width=160, height=80, units="mm")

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
	plot_t <- tibble(entity=numeric(), nh_category=numeric(), mct_animal=character(), `First`=numeric(), `Second`=numeric(), `Third`=numeric())
	for(i in 1:N) {
		nd <- tibble(entity=numeric(), nh_category=numeric(), mct_animal=character(), zage=numeric())
		for(j in seq(cutpoints[i], cutpoints[i+1], 0.1)) {
			nd_inner <- m$data %>%
				select(entity, nh_category, mct_animal) %>%
				filter(mct_animal %in% c("human", "cow", "cat")) %>%
				unique
			nd_inner$zage <- j
			nd <- add_row(nd, nd_inner)
		}
		nd <- add_missing_vars(m, nd)

		preds <- posterior_epred(m, newdata=nd, #transform=TRUE,
				 re_formula=mct_position_numeric ~ gp(zage) + gender + mo(diet) + mo(exposure_sum) + mo(smart_sum) + mo(sentient_sum) + mo(sim_sum) + entity + gp(zage, by = entity) + mo(diet):entity + mo(exposure_sum):entity + mo(smart_sum):entity + mo(sentient_sum):entity + mo(sim_sum):entity + nh_category + gp(zage, by = nh_category) + mo(diet):nh_category + mo(exposure_diff):nh_category + mo(smart_diff):nh_category + mo(sentient_diff):nh_category + mo(sim_diff):nh_category + (0 + nh_category | mct_animal))

		lord_t <- tibble(entity=numeric(), nh_category=numeric(), `Third`=numeric())
		for(j in 1:nrow(nd)) {
			lord_t <- add_row(lord_t,
					  entity=nd$entity[j],
					  nh_category=nd$nh_category[j],
					  `Third` = preds[,j,3])
		}

		lord <- lord_t %>%
			group_by(entity, nh_category) %>%
			summarise(mean = mean(`Third`),
				  hpd_lo = quantile(`Third`, probs=0.025),
				  hpd_hi = quantile(`Third`, probs=0.975))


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
