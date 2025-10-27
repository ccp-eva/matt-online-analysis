library(tidyverse)
library(stringr)
library(writexl)

#### DEMOGRAPHICS ####
d_demogs_full <- read_csv("data/meta_data_odc.csv") 

# ANALYSIS
d_demogs <- d_demogs_full %>%
  mutate(gender = case_when(gender == "male" ~ -0.5,
				  gender == "female" ~ +0.5,
				  TRUE ~ 0)) %>%
  select(id, age, age_group, gender, culture, origin, duration)
# OPEN RESPONSES
d_open_resp <- d_demogs_full %>%
  select(id, age, age_group, gender, culture, meaning, 
         reasoning_human_comp, reasoning_human_food,
          reasoning_comp_food, input_type) 

#### MORAL CIRCLE ####
d_mct <- read_csv("data/moral_circle_data_long.csv") 
# ANALYSIS
d_mct <- d_mct %>%
	mutate(entity = case_when(mct_species == "non-human" ~ -0.5,
	                            mct_species == "human" ~ +0.5,
				    TRUE ~ 0),
	       nh_category = case_when(mct_category == "food" ~ -0.5,
	                         mct_category == "companion" ~ +0.5,
	                         mct_category == "human" ~ 0.0,
				 TRUE ~ 0),
				 mct_position_numeric = case_when(
				   mct_position == "inner"  ~ 3,
				   mct_position == "middle" ~ 2,
				   mct_position == "outer"  ~ 1,
				   TRUE ~ NA_real_)) %>%
  select(id, mct_add_expl, total_number_animals, drop, drop_reason,  mct_animal, 
         mct_position, mct_position_numeric, mct_included, mct_species, entity, 
         mct_category, nh_category, drop, drop_reason)

# DROP-OUT INFO
d_drop_out_info <- read_csv("data/moral_circle_data_short.csv") %>%
  select(id, drop, drop_reason)
#### DILEMMA ####
d_dil_full <- read_csv("data/dilemma_data_long.csv")  
# ANALYSIS
d_dil <- d_dil_full  %>%
  filter(dilemma_category != "control") %>%
  mutate(dilemma_category = case_when(dilemma_category == "food" ~ -0.5,
	                                    dilemma_category == "companion" ~ +0.5,
				            TRUE ~ 0),
	       choice = case_when(choice_species == "human" ~ 3,
	                          choice_species == "cantDecide" ~ 2,
	                          TRUE ~ 1)) %>%
  rename(h_nh_ratio = log_relation) %>%
  select(id, ttod_left_right, ttod_side_human, dilemma_category,
         h_nh_ratio, ttod_dilemma_id, choice, choice_species)
# OPEN RESP
dil_open_resp <- d_dil_full %>%
  select(id, ttod_dilemma_id, choice_species) %>%
  filter(ttod_dilemma_id %in% c("s1Hu1Ca", "s1Hu1Co", "s1Ca1Co")) %>%
  mutate(ttod_dilemma_id = 
         case_when(ttod_dilemma_id == "s1Hu1Ca" ~ 'choice_human_comp',
                   ttod_dilemma_id == "s1Hu1Co" ~ 'choice_human_food',
                   ttod_dilemma_id == "s1Ca1Co" ~ 'choice_comp_food',
                    TRUE ~ 'NA')) %>%
  pivot_wider(
    names_from = ttod_dilemma_id,
    values_from = choice_species
  ) 

#### QUESTIONS ####
d_questions_full <- read_csv("data/questions.csv") %>%
  mutate(exposure_sum = exposure_cow + exposure_cat,
         exposure_diff = exposure_cow - exposure_cat,
         smart_sum = (intelligence_human - intelligence_cow) + 
            (intelligence_human - intelligence_cat),
         smart_diff = intelligence_cow - intelligence_cat,
         sentient_sum = (pain_human - pain_cow) + (pain_human - pain_cat) + 
           (feelings_human - feelings_cow) + (feelings_human - feelings_cat),
         sentient_diff = (pain_cow + feelings_cow) - (pain_cat + feelings_cat),
         sim_sum = similarity_cow + similarity_cat,
         sim_diff = similarity_cow - similarity_cat) %>%
  select(id, thoughts, thoughts_comp, feelings, feelings_comp, difference, 
         exposure_sum, exposure_diff, smart_sum, smart_diff, 
         sentient_sum, sentient_diff, sim_sum, sim_diff, dietary_habit, ownership)
# ANALYSIS
d_questions <- d_questions_full %>% 
  mutate(diet = case_when(dietary_habit == "omnivore" ~ 1,
                          dietary_habit == "vegetarian" ~ 2,
                          dietary_habit == "vegan" ~ 3)) %>% 
  select(id, exposure_sum, exposure_diff, smart_sum, smart_diff, 
         sentient_sum, sentient_diff, sim_sum, sim_diff, diet, ownership)
# INTERVIEW QUESTIONS
d_interview_questions <- d_questions_full %>% 
  select(id, thoughts, thoughts_comp, feelings, feelings_comp, difference)

# MERGING & ANONYMIZE IDs & EXPORT

# MORAL CIRCLE (ANALYSIS - no drop outs)
d_mct <- left_join(d_mct, d_demogs, by="id")
d_mct <- left_join(d_mct, d_questions, by="id") %>%
  filter(drop == "no_drop") %>%
  select(-drop, -drop_reason) %>%
  mutate(zage = as.numeric(scale(age)))
write_csv(d_mct, "data/combined_mct.csv")

# DILEMMA (ANALYSIS - no drop outs)
d_dil <- left_join(d_dil, d_demogs, by="id")
d_dil <- left_join(d_dil, d_questions, by="id")
d_dil <- left_join(d_dil, d_drop_out_info, by="id") %>%
  filter(drop == "no_drop") %>%
  select(-drop, -drop_reason) %>%
  mutate(zage = as.numeric(scale(age)))
write_csv(d_dil, "data/combined_dil.csv")

# OPEN RESPONSES (including drop outs but option to filter)
d_open_resp <- left_join(d_open_resp, dil_open_resp, by ="id") %>%
  select(id, culture, gender, age, input_type, meaning, 
         choice_human_comp, reasoning_human_comp, 
         choice_human_food, reasoning_human_food, 
         choice_comp_food, reasoning_comp_food) 
d_open_resp <- left_join(d_open_resp, d_drop_out_info, by ="id") 
write_csv(d_open_resp, file = "data/matt_open_resp.csv")
write_xlsx(d_open_resp, path = "data/matt_dev_open_resp.xlsx")

# INTERVIEW QUESTIONS (including drop outs but option to filter)
d_interview_questions <- left_join(d_demogs, d_interview_questions, by ="id") 
d_interview_questions <- left_join(d_interview_questions, d_drop_out_info, by ="id") 
# Export file (interview questions - validation culture selection)
write_csv(d_interview_questions, "data/d_interview_questions.csv")


rm(d_questions_full, dil_open_resp, d_demogs_full, d_demogs, d_questions, d_drop_out_info, d_dil_full)
