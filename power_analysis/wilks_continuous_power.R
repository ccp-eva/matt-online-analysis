library(tidyverse)
library(brms)

d_wilks <- read_csv("wilks_data.csv") %>%
	mutate(species = if_else(species=="pig", -0.5, 0.5),
	       Gender = case_when(Gender == "1" ~ -0.5,
				  Gender == "2" ~ 0.5,
				  Gender == "female" ~ 0.5,
				  Gender == "male" ~ -0.5,
				  Gender == "other" ~ 0))

all_participants <- unique(d_wilks$PID)

for(parts %in% c(400, 300, 200, 100, 50)) {
	for(i in 1:10) {
		sampled_parts <- sample(all_participants, parts)
		d_sub <- filter(d_wilks, PID %in% sampled_parts)
		m <- brm(choice ~ 1 + Gender +
			   gp(Years, by=species, k=3, c=5/4) +
			   gp(Years, by=log_relation, k=3, c=5/4) +
			   gp(Years, k=3, c=5/4) +
			   (1 + species + log_relation|PID),
		   prior=prior(exponential(10), class="sd"),
		  family="cumulative", data=d_sub, cores=4)
		saveRDS(m, paste("wilks_sub", as.character(parts), as.character(i), ".csv", sep="_"))
	}
}

build_plot_table <- function(nd) {
	results <- tibble(N_parts=integer(), model_id=integer(), posterior_id=integer(),
			  species="character", Gender="character", log_relation=numeric(),  Years=numeric(),
			  choice_3_prob=numeric())
	for(N_parts in c(50, 100, 200, 300, 400)) {
		for(model_id in 1:10) {
			model <- readRDS(paste(paste("wilks_sub", N_parts, model_id, sep="_"), "rds", sep="."))
			# Subsample
			x <- as_draws_df(model)
			N <- nrow(x)
			subsample <- sample(1:N, 50)
			x <- x[subsample,]
			preds <- posterior_linpred(model, newdata=nd, re_formula=NA)
			preds <- preds[subsample,]
			probs <- 1 - pnorm(x$`b_Intercept[2]`, preds)
			for(i in 1:nrow(nd)) {
				results <- add_row(results,
						   N_parts=N_parts, model_id=model_id, posterior_id=1:length(subsample),
						   species=if_else(nd$species[i] == -0.5, "pig", "dog"),
						   Gender=if_else(nd$Gender[i] == -0.5, "male", "female"),
						   log_relation=nd$log_relation[i],
						   Years=nd$Years[i],
						   choice_3_prob=probs[,i])
			}
		}
	}
	return(results)
}

nd_species <- expand_grid(species=c(-0.5, 0.5), Gender=0,
		  log_relation=-2,
		  Years=seq(0,70,5)) 
plot_species <- build_plot_table(nd_species) %>% mutate(plot_id = paste(species, posterior_id))
ggplot(plot_species) +
	geom_line(aes(x=Years, y=choice_3_prob, colour=species, group=plot_id), alpha=0.2) +
	facet_grid(N_parts ~ model_id)
ggsave("scribble_species.png", scale=0.75)

nd_gender <- expand_grid(species=0, Gender=c(-0.5, 0.5),
		  log_relation=0,
		  Years=seq(0,70,5)) 
plot_gender <- build_plot_table(nd_gender) %>% mutate(plot_id = paste(Gender, posterior_id))
ggplot(plot_gender) +
	geom_line(aes(x=Years, y=choice_3_prob, colour=Gender, group=plot_id), alpha=0.2) +
	facet_grid(N_parts ~ model_id)
ggsave("scribble_gender.png", scale=0.75)
