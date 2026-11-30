# Analyse Data from Wilks et al. (2021) with ordinal model
library(brms)
library(tidyverse)

# Data from Wilks et al. (2021) can be accessed here: https://osf.io/24ewh/overview
# Folder: Study 1; Files: Study1_adults.csv, Study1_children.csv

#### Pre-processing Data ####
# Restructuring Data (long format)
dfa <- read.csv("Study1_adults.csv",header=TRUE, stringsAsFactors=FALSE) 
dfc <- read.csv("Study1_children.csv",header=TRUE, stringsAsFactors=FALSE) 

# Children 
skimr::skim(dfc)
dfc <- dfc %>% unite (HD1, c(HD1,HD1.1), sep="", na.rm= TRUE) %>%
  unite (HD2, c(HD2,HD2.1), sep="", na.rm= TRUE) %>%
  unite (HD10, c(HD10,HD10.1), sep="", na.rm= TRUE) %>%
  unite (HD100, c(HD100,HD100.1), sep="", na.rm= TRUE) %>%   
  unite (DH2, c(DH2,DH2.1), sep="", na.rm= TRUE) %>%
  unite (DH10, c(DH10,DH10.1), sep="", na.rm= TRUE) %>%
  unite (DH100, c(DH100,DH100.1), sep="", na.rm= TRUE) %>%  
  
  unite (HP1, c(HP1,HP1.1), sep="", na.rm= TRUE) %>%
  unite (HP2, c(HP2,HP2.1), sep="", na.rm= TRUE) %>%
  unite (HP10, c(HP10,HP10.1), sep="", na.rm= TRUE) %>%
  unite (HP100, c(HP100,HP100.1), sep="", na.rm= TRUE) %>%   
  unite (PH2, c(PH2,PH2.1), sep="", na.rm= TRUE) %>%
  unite (PH10, c(PH10,PH10.1), sep="", na.rm= TRUE) %>%
  unite (PH100, c(PH100,PH100.1), sep="", na.rm= TRUE) 

dfc_long <- gather(dfc, dilemma, choice, HD1:PH100, factor_key = TRUE)
skimr::skim(dfc_long)
dfc_long_m <- select (dfc_long, PID, Years, Gender, AnimalExp, 
                      Smart_1:Emotional_3, dilemma, choice)
skimr::skim(dfc_long_m)

# Adults
skimr::skim(dfa)
dfa <- dfa %>% unite (HD1, c(HD1,HD1.1), sep="", na.rm= TRUE) %>%
  unite (HD2, c(HD2,HD2.1), sep="", na.rm= TRUE) %>%
  unite (HD10, c(HD10,HD10.1), sep="", na.rm= TRUE) %>%
  unite (HD100, c(HD100,HD100.1), sep="", na.rm= TRUE) %>%   
  unite (DH2, c(DH2,DH2.1), sep="", na.rm= TRUE) %>%
  unite (DH10, c(DH10,DH10.1), sep="", na.rm= TRUE) %>%
  unite (DH100, c(DH100,DH100.1), sep="", na.rm= TRUE) %>%  
  
  unite (HP1, c(HP1,HP1.1), sep="", na.rm= TRUE) %>%
  unite (HP2, c(HP2,HP2.1), sep="", na.rm= TRUE) %>%
  unite (HP10, c(HP10,HP10.1), sep="", na.rm= TRUE) %>%
  unite (HP100, c(HP100,HP100.1), sep="", na.rm= TRUE) %>%   
  unite (PH2, c(PH2,PH2.1), sep="", na.rm= TRUE) %>%
  unite (PH10, c(PH10,PH10.1), sep="", na.rm= TRUE) %>%
  unite (PH100, c(PH100,PH100.1), sep="", na.rm= TRUE) 

dfa_long <- gather(dfa, dilemma, choice, HD1:PH100, factor_key = TRUE)
skimr::skim(dfa_long)
dfa_long_m <- select (dfa_long, participant_id, age, gender, AnimalExp, 
                      Smart_1:Emotional_3, dilemma, choice)
skimr::skim(dfa_long_m)
dfa_long_m <- dfa_long_m%>% rename(
  PID = participant_id,  
  Gender = gender,
  Years = age
)
skimr::skim(dfa_long_m)

# Combine Data Frames
dfac <- rbind (dfc_long_m, dfa_long_m)

# transformation on both 
# Re-code choice to: 
# 1 = human, 
# 2 = can't decide, 
# 3 = animal

# original coding:
# 1 = save the boat that contains just one individual (or the boat with the human if both contain just one)
# 2 = can't decide 
# 3 = save the boat that contains multiple individuals (or the boat with the animal if both contain just one)

dfac$choice.r <- case_when(dfac$dilemma == "DH2" & dfac$choice == 1 ~ 3,
                           dfac$dilemma == "DH2" & dfac$choice == 3 ~ 1,
                           dfac$dilemma == "DH2" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "DH10" & dfac$choice == 1 ~ 3,
                           dfac$dilemma == "DH10" & dfac$choice == 3 ~ 1,
                           dfac$dilemma == "DH10" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "DH100" & dfac$choice == 1 ~ 3,
                           dfac$dilemma == "DH100" & dfac$choice == 3 ~ 1,
                           dfac$dilemma == "DH100" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "PH2" & dfac$choice == 1 ~ 3,
                           dfac$dilemma == "PH2" & dfac$choice == 3 ~ 1,
                           dfac$dilemma == "PH2" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "PH10" & dfac$choice == 1 ~ 3,
                           dfac$dilemma == "PH10" & dfac$choice == 3 ~ 1,
                           dfac$dilemma == "PH10" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "PH100" & dfac$choice == 1 ~ 3,
                           dfac$dilemma == "PH100" & dfac$choice == 3 ~ 1,
                           dfac$dilemma == "PH100" & dfac$choice == 2 ~ 2,
                           
                           dfac$dilemma == "HD1" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HD1" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HD1" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "HD2" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HD2" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HD2" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "HD10" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HD10" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HD10" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "HD100" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HD100" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HD100" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "HP1" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HP1" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HP1" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "HP2" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HP2" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HP2" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "HP10" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HP10" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HP10" & dfac$choice == 2 ~ 2,
                           dfac$dilemma == "HP100" & dfac$choice == 1 ~ 1,
                           dfac$dilemma == "HP100" & dfac$choice == 3 ~ 3,
                           dfac$dilemma == "HP100" & dfac$choice == 2 ~ 2,
)

# add species
dfac$species <- ifelse(dfac$dilemma == "HD1"| 
                         dfac$dilemma == "HD2"|
                         dfac$dilemma == "HD10"|
                         dfac$dilemma == "HD100"|
                         dfac$dilemma == "DH2"|
                         dfac$dilemma == "DH10"|
                         dfac$dilemma == "DH100", "dog", "pig")
# log human/nonhuman animal relation
dfac$log_relation <- case_when(dfac$dilemma == "HD1" | dfac$dilemma == "HP1" ~ log10(1/1),
                               dfac$dilemma == "HD2" | dfac$dilemma == "HP2" ~ log10(1/2),
                               dfac$dilemma == "HD10" | dfac$dilemma == "HP10" ~ log10(1/10),
                               dfac$dilemma == "HD100" | dfac$dilemma == "HP100" ~ log10(1/100),
                               dfac$dilemma == "DH2" | dfac$dilemma == "PH2" ~ log10(2/1),
                               dfac$dilemma == "DH10"  | dfac$dilemma == "PH10" ~ log10(10/1),
                               dfac$dilemma == "DH100" | dfac$dilemma == "PH100" ~ log10(100/1))
# age group
dfac$age_group <- ifelse(dfac$Years > 10, "adults", "children")
# sentience + intelligence
dfac$Sentient_1 <- (dfac$Emotional_1 + dfac$Physical_1)/2
dfac$Sentient_2 <- (dfac$Emotional_2 + dfac$Physical_2)/2
dfac$Sentient_3 <- (dfac$Emotional_3 + dfac$Physical_3)/2
dfac$Smart_diff <- ifelse(dfac$species == "dog", dfac$Smart_1 - dfac$Smart_2, dfac$Smart_1 - dfac$Smart_3)
dfac$Sentient_diff <- ifelse(dfac$species == "dog", dfac$Sentient_1 - dfac$Sentient_2, dfac$Sentient_1 - dfac$Sentient_3)

dfac$choice <- dfac$choice.r

rm(dfa, dfa_long, dfa_long_m, dfc, dfc_long, dfc_long_m)
dfac <- select (dfac, PID, Years, Gender, AnimalExp, age_group,
                  Smart_diff, Sentient_diff, species, dilemma, choice, log_relation)

#### Power Analysis ####
d_wilks <- dfac %>%
	mutate(species = if_else(species=="pig", -0.5, 0.5),
	       Gender = case_when(Gender == "1" ~ -0.5,
				  Gender == "2" ~ 0.5,
				  Gender == "female" ~ 0.5,
				  Gender == "male" ~ -0.5,
				  Gender == "other" ~ 0))

all_participants <- unique(d_wilks$PID)

for(parts in c(400, 300, 200, 100, 50)) {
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
		saveRDS(m, paste0("wilks_sub_", parts, "_", i, ".rds"))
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
