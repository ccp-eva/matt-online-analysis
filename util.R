UTIL_DATA <- read_csv("data/combined_dil.csv")
UTIL_AGES <- UTIL_DATA %>%
	pull(age)
UTIL_UNIQ_AGES <- UTIL_DATA %>%
	select(id, age) %>%
	unique() %>%
	pull(age)
remove(UTIL_DATA)
UTIL_MEAN_AGE <- mean(UTIL_AGES)
UTIL_AGE_SD <- sd(UTIL_AGES)

zage_to_age <- function(zage) { return(UTIL_MEAN_AGE + zage*UTIL_AGE_SD) }

age_to_zage <- function(age) { return((age - UTIL_MEAN_AGE) / UTIL_AGE_SD) }

get_age_windows <- function(N=5, source_data="data/combined_dil.csv") {
	cutpoints <- quantile(UTIL_UNIQ_AGES, probs=(1/N)*0:N)
	return(round(cutpoints))
}

get_median_predictors <- function(min_age=0, max_age=100, source_data="data/combined_dil.csv") {
	read_csv(source_data) %>%
		select(id, age, ends_with("_sum"), ends_with("_diff")) %>%
		unique() %>%
		filter(age >= min_age,
		       age < max_age) %>%
		select(-id, -age) %>%
		summarise_all(function(x) { return(round(median(x))) })
}

all(get_median_predictors() == get_median_predictors(source_data="data/combined_mct.csv"))

add_missing_vars <- function(m, nd, age_min=0, age_max=100) {
	provided_cols <- colnames(nd)
	if(!("zage" %in% provided_cols)) {
		nd$zage <- 0
	}
	if(!("gender" %in% provided_cols)) {
		nd$gender <- 0
	}
	if(!("diet" %in% provided_cols)) {
		nd$diet <- 1
	}
	age_window_median_predictors <- get_median_predictors(age_min, age_max)
	all_cols <- colnames(age_window_median_predictors)
	new_cols <- setdiff(all_cols, provided_cols)
	age_window_median_predictors <- select(age_window_median_predictors, new_cols)
	return(cross_join(nd, age_window_median_predictors))
}
