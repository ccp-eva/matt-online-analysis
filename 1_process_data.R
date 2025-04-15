library(tidyverse)

d_mct <- read_csv("data/moral_circle_data_odc_long.csv") %>%
	mutate(entity = case_when(mct_species == "non-human" ~ -0.5,
	                            mct_species == "human"     ~ +0.5,
				    TRUE ~ 0),
	       nh_category = case_when(mct_category == "food"      ~ -0.5,
	                         mct_category == "companion" ~ +0.5,
	                         mct_category == "human" ~      0.0,
				 TRUE ~ 0)
	) %>%
	select(id, entity, nh_category, mct_animal, mct_position_numeric)

d_dil <- read_csv("data/dilemma_data_long.csv")  %>%
	filter(dilemma_category != "control") %>%
	mutate(dilemma_category = case_when(dilemma_category == "food"      ~ -0.5,
	                                    dilemma_category == "companion"      ~ +0.5,
				            TRUE ~ 0),
	       choice = case_when(choice_species == "human" ~ 3,
	                          choice_species == "cantDecide" ~ 2,
	                          TRUE ~ 1)
	) %>%
	rename(h_nh_ratio = log_relation) %>%
	select(id, ttod_left_right, ttod_side_human, dilemma_category,
	       h_nh_ratio, choice)

d_demogs <- read_csv("data/meta_data_odc.csv") %>%
	select(id, age, gender) %>%
	filter(age > 0) %>% # TODO figure out if that -76 is an error or a demo flag
	mutate(gender = case_when(gender == "male" ~   -0.5,
				  gender == "female" ~ +0.5,
				  TRUE ~ 0),
	       zage = as.numeric(scale(age)))

d_questions <- read_csv("data/questions_odc.csv") %>%
	mutate(exposure_sum = exposure_cow + exposure_cat,
	       exposure_diff = exposure_cow - exposure_cat,
	       smart_sum = (intelligence_human - intelligence_cow) + (intelligence_human - intelligence_cat),
	       smart_diff = intelligence_cow - intelligence_cat,
	       sentient_sum = (pain_human - pain_cow) + (pain_human - pain_cat) + (feelings_human - feelings_cow) + (feelings_human - feelings_cat),
	       sentient_diff = (pain_cow + feelings_cow) - (pain_cat + feelings_cat),
	       sim_sum = similarity_cow + similarity_cat,
	       sim_diff = similarity_cow - similarity_cat,
	       diet = case_when(dietary_habit == "omnivore" ~ 1,
	                        dietary_habit == "vegetarian" ~ 2,
	                        dietary_habit == "vegan" ~ 3)
	       ) %>%
	select(id, exposure_sum, exposure_diff, smart_sum, smart_diff, sentient_sum, sentient_diff, sim_sum, sim_diff, diet) 

d_mct <- d_mct %>% mutate(id = as.character(id))
d_dil <- d_dil %>% mutate(id = as.character(id))
d_demogs <- d_demogs %>% mutate(id = as.character(id))
d_questions <- d_questions %>% mutate(id = as.character(id))

# Add demographics and question responses to MCT data
d_mct <- left_join(d_mct, d_demogs, by="id")
d_mct <- left_join(d_mct, d_questions, by="id")

# Add demographics and question responses to dilemma data
d_dil <- left_join(d_dil, d_demogs, by="id")
d_dil <- left_join(d_dil, d_questions, by="id")

# Save files
write_csv(d_mct, "data/combined_mct.csv")
write_csv(d_dil, "data/combined_dil.csv")