library(tidyverse)
library(brms)
library(marginaleffects)

source("util.R")

m <- read_rds("model_objects/mct_model_full.rds")
d <- m$data

get_preds <- function(m, nd, by="mct_animal") {
	nd <- add_missing_vars(m, nd)
	avg_predictions(m, newdata=nd, re_formula=~(0 + nh_category | mct_animal),
		     by=by) %>%
		as_tibble() %>%
		select(-conf.low, -conf.high, -df) %>%
		mutate(group = case_when(group == "1" ~ "First",
		                         group == "2" ~ "Second",
		                         group == "3" ~ "Third")) %>%
		pivot_wider(names_from="group", values_from="estimate") %>%
		return()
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

p <- get_preds(m, nd, by=c("mct_animal", "smart_sum")) %>%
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
	cutpoints <- get_age_windows(N)
	age_bracket_labels <- character()
	for(i in 1:N) {
		age_bracket_labels[i] <- paste(cutpoints[i], "-", cutpoints[i+1] - 1, " years", sep="")
	}

	# For each age bin, take equally spaced ages along the way (steps of 0.1)
	# and get predictions from the model for each.
	# Then average over them all to get predictions for the bin as a whole.
	# Add each bin's predictions to an overall result table, plot_t
	for(i in 1:N) {
		nd_inner <- tibble(entity=numeric(), nh_category=numeric(), mct_animal=character(), age=numeric(), age_bracket=numeric())
		for(j in cutpoints[i]:cutpoints[i+1]) {
			nd_inner2 <- m$data %>%
				select(entity, nh_category, mct_animal) %>%
				unique
			nd_inner2$age <- j
			nd_inner <- add_row(nd_inner, nd_inner2)
		}
		nd_inner <- add_missing_vars(m, nd_inner, age_min=cutpoints[i], age_max=cutpoints[i+1])
		nd_inner$age_bracket <- i
		if(i == 1) {
			nd <- nd_inner
		} else {
			nd <- add_row(nd, nd_inner)
		}
	}
	nd$zage <- age_to_zage(nd$age)

	# Now plot the averaged predictions
	p <- get_preds(m, nd, by=c("entity", "nh_category", "mct_animal", "age_bracket")) %>%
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
	cutpoints <- get_age_windows(N)
	age_bracket_labels <- character()
	for(i in 1:N) {
		age_bracket_labels[i] <- paste(cutpoints[i], "-", cutpoints[i+1] - 1, " years", sep="")
	}

	# For each age bin, take equally spaced ages along the way (steps of 0.1)
	# and get predictions from the model for each.
	# Then average over them all to get predictions for the bin as a whole.
	# Add each bin's predictions to an overall result table, plot_t
	for(i in 1:N) {
		nd_inner <- tibble(entity=numeric(), nh_category=numeric(), mct_animal=character(), age=numeric(), age_bracket=numeric())
		for(j in cutpoints[i]:cutpoints[i+1]) {
			nd_inner2 <- m$data %>%
				select(entity, nh_category, mct_animal) %>%
				filter(mct_animal %in% c("human", "cow", "cat")) %>%
				unique
			nd_inner2$age <- j
			nd_inner <- add_row(nd_inner, nd_inner2)
		}
		nd_inner <- add_missing_vars(m, nd_inner, age_min=cutpoints[i], age_max=cutpoints[i+1])
		nd_inner$age_bracket <- i
		if(i == 1) {
			nd <- nd_inner
		} else {
			nd <- add_row(nd, nd_inner)
		}
	}
	nd$zage <- age_to_zage(nd$age)

	# Now plot the averaged predictions
	nd <- add_missing_vars(m, nd)
	p <- avg_predictions(m, newdata=nd, re_formula=~(0 + nh_category | mct_animal),
			     by=c("mct_animal", "age_bracket")) %>%
		as_tibble() %>%
		filter(group == "3") %>%
		mutate(age_bracket = factor(age_bracket, labels=age_bracket_labels),
	               group = case_when(mct_animal == "human" ~ "Human",
	                                 mct_animal %in% c("sheep", "chicken", "cow", "pig") ~ "Food animal",
	                                 mct_animal %in% c("cat", "dog", "rabbit", "goldfish") ~ "Companion animal")) %>%
		ggplot() +
		geom_line(aes(x=age_bracket, y=estimate, color=group, group=group)) +
		geom_ribbon(aes(x=age_bracket, ymin=conf.low, ymax=conf.high, fill=group, group=group), alpha=0.25)

	# Done
	return(p)
}

p <- do_alt_binned_age_plot(10)
ggsave("plots/mct_age_alt_10.png", plot=p, scale=0.5)
