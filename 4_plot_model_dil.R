library(tidyverse)
library(brms)
library(marginaleffects)
options("marginaleffects_posterior_center" = "mean")

dir.create("plots", showWarnings=FALSE)

m <- read_rds("model_objects/dil_model_full.rds")
d <- m$data

unscaled_ages <- read_csv("data/combined_dil.csv") %>%
	pull(age)
age_center <- mean(unscaled_ages)
age_scale <- sd(unscaled_ages)

unique_ages <- d %>%
	select(id, zage) %>%
	unique %>%
	pull(zage)

# Some utility functions used for all/most plots
add_missing_vars <- function(m, nd, zage_min=-10, zage_max=10) {
	participants <- m$data %>%
		select(id, zage,
		       exposure_sum,  smart_sum,  sentient_sum,  sim_sum,
		       exposure_diff, smart_diff, sentient_diff, sim_diff,
		       ) %>%
		unique() %>%
	  filter(zage >= zage_min, zage < zage_max)
	provided_cols <- colnames(nd)
	all_cols <- c(
	       "exposure_sum",  "smart_sum",  "sentient_sum",  "sim_sum",
	       "exposure_diff", "smart_diff", "sentient_diff", "sim_diff"
	       )
	for(x in all_cols) {
		if(!(x %in% provided_cols)) {
			nd[[x]] <- round(median(participants[[x]]))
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
	provided_vars <- colnames(nd)
	nd <- add_missing_vars(m, nd)
	preds <- predictions(m, newdata=nd, re_formula=NA) %>%
		pivot_wider(id_cols=all_of(provided_vars), names_from=group, values_from=estimate) %>%
		rename(`Save nonhumans` = `1`,
	               Unsure = `2`,
	               `Save humans` = `3`)
	return(left_join(nd, preds))
}

prep_for_plot <- function(d) {
	d %>%
	pivot_longer(cols=c("Save nonhumans", "Unsure", "Save humans"), names_to="choice", values_to="prob") %>%
	mutate(choice = factor(choice, c("Save nonhumans", "Unsure", "Save humans")),
	       h_nh_ratio=factor(h_nh_ratio, labels=c("1:100", "1:10", "1:2", "1:1", "2:1", "10:1", "100:1")),
	       dilemma_category=if_else(dilemma_category==-0.5, "Food animals", "Companion animals")) %>%
	return
}

###############################################################################
# A simple plot showing predictions for an average age ominivore participant
# whose questionnaire answers are all median values
###############################################################################

nd <- expand_grid(dilemma_category=unique(m$data$dilemma_category),
		  h_nh_ratio=unique(d$h_nh_ratio),
		  )
p <- get_preds(m, nd) %>%
	select(diet, dilemma_category, h_nh_ratio, `Save nonhumans`, Unsure, `Save humans`) %>%
	prep_for_plot() %>%
	ggplot() +
        geom_bar(aes(x=h_nh_ratio, y=prob, fill=choice), position="stack", stat="identity") +
	xlab("Human to non-human ratio") +
	ylab("Probability of choice") +
        scale_fill_manual(values = c("orange1", "orangered2", "royalblue2")) +
	facet_wrap(~as.factor(dilemma_category))
ggsave("plots/average_dilemma_preds_interaction.png", plot=p, scale=0.5)

###############################################################################
# A plot showing the effect of diet for an average age ominivore participant
# whose questionnaire answers are all median values
###############################################################################

nd <- expand_grid(diet=c(1, 2, 3), h_nh_ratio=unique(m$data$h_nh_ratio), dilemma_category=c(-0.5, 0.5))
p <- get_preds(m, nd) %>%
	select(diet, dilemma_category, h_nh_ratio, `Save nonhumans`, Unsure, `Save humans`) %>%
	prep_for_plot() %>%
	ggplot() +
        geom_bar(aes(x=h_nh_ratio, y=prob, fill=choice), position="stack", stat="identity") +
	xlab("Human to non-human ratio") +
	ylab("Probability of choice") +
	scale_fill_manual(name="Choice", values = c("orange1", "orangered2", "royalblue2")) +
	facet_grid(diet ~ dilemma_category) +
	theme_light() +
	theme(
	      axis.title = element_text(size=6),
	      axis.text = element_text(size=4),
	      legend.title = element_text(size=6),
	      legend.text = element_text(size=4),
	      legend.key.height = unit(3, "mm"),
	      legend.key.width = unit(3, "mm"),
	      strip.background = element_rect(fill="grey90"),
	      strip.text = element_text(colour="black", size=4))
ggsave("plots/dilemma_diet_interaction.png", plot=p, dpi=600, width=160, height=80, units="mm")

###############################################################################
# A plot showing the effect of smart sum for an average age ominivore
# participant whose other questionnaire answers are all median values
###############################################################################

nd <- expand_grid(smart_sum=unique(d$smart_sum), h_nh_ratio=unique(d$h_nh_ratio), dilemma_category=c(-0.5, 0.5))
p <- get_preds(m, nd) %>%
	select(smart_sum, dilemma_category, h_nh_ratio, `Save nonhumans`, Unsure, `Save humans`) %>%
	prep_for_plot() %>%
	ggplot() +
        geom_bar(aes(x=h_nh_ratio, y=prob, fill=choice), position="stack", stat="identity") +
	xlab("Human to non-human ratio") +
	ylab("Probability of choice") +
	scale_fill_manual(name="Choice", values = c("orange1", "orangered2", "royalblue2")) +
	facet_grid(smart_sum ~ dilemma_category) +
	theme_light() +
	theme(
	      axis.title = element_text(size=6),
	      axis.text = element_text(size=4),
	      legend.title = element_text(size=6),
	      legend.text = element_text(size=4),
	      legend.key.height = unit(3, "mm"),
	      legend.key.width = unit(3, "mm"),
	      strip.background = element_rect(fill="grey90"),
	      strip.text = element_text(colour="black", size=4))
ggsave("plots/dilemma_smart_sum_interaction.png", plot=p, dpi=600, width=160, height=80, units="mm")

###############################################################################
# Age plots
###############################################################################

do_binned_age_plot <- function(m, d, N=10) {
	# Split sampled age range into N equal bins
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
	plot_t <- tibble(age_bracket=integer(), h_nh_ratio=numeric(), dilemma_category=numeric(), `Save nonhumans`=numeric(), Unsure=numeric(), `Save humans`=numeric())
	for(i in 1:N) {
		nd <- expand_grid(h_nh_ratio=unique(d$h_nh_ratio), dilemma_category=c(-0.5, 0.5),
		                  zage=seq(cutpoints[i], cutpoints[i+1], 1 / age_scale))
		nd <- add_missing_vars(m, nd, zage_min=cutpoints[i], zage_max=cutpoints[i+1])
		preds <- avg_predictions(m, newdata=nd, re_formula=NA,
					 by=c("dilemma_category", "h_nh_ratio")) %>%
			 as_tibble() %>%
			 mutate(response = case_when(group == 1 ~ "Save nonhumans",
				                     group == 2 ~ "Unsure",
				                     group == 3 ~ "Save humans")) %>%
			 pivot_wider(id_cols=c("dilemma_category", "h_nh_ratio"),
				     names_from=response,
				     values_from=estimate)
		preds$age_bracket <- i
		plot_t <- rbind(plot_t, preds)
	}

	# Now plot the averaged predictions
	p <- plot_t %>%
		ungroup() %>%
		prep_for_plot() %>%
		mutate(age_bracket = factor(age_bracket, labels=age_bracket_labels)) %>%
		ggplot() +
		geom_bar(aes(x=h_nh_ratio, y=prob, fill=choice), position="stack", stat="identity") +
		xlab("Human to non-human ratio") +
		ylab("Probability of choice") +
		scale_fill_manual(name="Choice", values = c("orange1", "orangered2", "royalblue2")) +
		facet_grid(dilemma_category ~ age_bracket) +
		theme_light() +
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

p <- do_binned_age_plot(m, d, N=5)
ggsave("plots/dilemma_age_5bins_interaction.png", plot=p, dpi=600, width=160, height=80, units="mm")
p <- do_binned_age_plot(m, d, N=6)
ggsave("plots/dilemma_age_6bins_interaction.png", plot=p, dpi=600, width=160, height=80, units="mm")
p <- do_binned_age_plot(m, d, N=8)
ggsave("plots/dilemma_age_8bins_interaction.png", plot=p, dpi=600, width=160, height=80, units="mm")
p <- do_binned_age_plot(m, d, 10)
ggsave("plots/dilemma_age_10bins_interaction.png", plot=p, dpi=600, width=160, height=80, units="mm")

do_individual_age_bin_plot <- function(N=10) {
	# Split sampled age range into N equal bins
	cutpoints <- quantile(unique_ages, probs=(1/N)*0:N)
	cutpoints_years <- round(cutpoints*age_scale + age_center)
	age_bracket_labels <- character()
	for(i in 1:N) {
		age_bracket_labels[i] <- paste(cutpoints_years[i], "-", cutpoints_years[i+1] - 1, " years", sep="")
	}

	preds <- predictions(m) %>%
		as_tibble() %>%
		filter(group == 3) %>%
		pull(estimate)
	nd <- m$data %>% select(id, zage, dilemma_category, h_nh_ratio, diet, smart_sum)
	nd$p <- preds
	nd$age_bracket_index <- cut(nd$zage, breaks=cutpoints, labels=1:10, include.lowest=T)
	nd$age_bracket <- age_bracket_labels[nd$age_bracket_index]
	nd$age_bracket <- factor(nd$age_bracket, age_bracket_labels)
	nd$dilemma_category <- factor(nd$dilemma_category)
	plot_t <- nd %>%
	       mutate(h_nh_ratio=factor(h_nh_ratio, labels=c("1:100", "1:10", "1:2", "1:1", "2:1", "10:1", "100:1")),
	       		dilemma_category=if_else(dilemma_category==-0.5, "Food animals", "Companion animals"),
			`Total smartness ranking` = factor(smart_sum))
	p <- plot_t %>%
		ggplot() +
		geom_hline(yintercept=0.5, linetype="dotted") +
		geom_line(aes(x=h_nh_ratio, y=p, group=id, color=`Total smartness ranking`)) +
		facet_grid(dilemma_category~age_bracket) +
		xlab("Human to non-human ratio") +
		ylab("Probability of choosing to save humans") +
		theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
	return(p)
}

p <- do_individual_age_bin_plot()
ggsave("plots/dilemma_individual_age.png", plot=p, scale=0.5)
