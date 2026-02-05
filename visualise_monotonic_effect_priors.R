library(tidyverse)
library(brms)

# Make a nonsense dataset of random noise which is suitable to be
# modelled by an ordinal response model (3 possible outcomes)
# with a monotonic predictor (5 predictor levels)
d <- tibble(response=sample(1:3, 100, replace=TRUE),
	    pred=sample(1:5, 100, replace=TRUE))

# Sample from a particular prior over monotonic effeccts
# (leave cumulative model thresholds ("intercepts") priors at defaults)
m <- brm(response ~ mo(pred),
	 data=d, family=cumulative,
	 prior=prior(normal(0, 1.5), class="b"),
	 sample_prior="only",
	 cores=4)

# Plot prior predictive curves
nd <- tibble(pred=1:5)
all_preds <- posterior_epred(m, newdata=nd, ndraws=100)
plot_t <- tibble(sample=integer(), pred=character(), p=double(), response=integer())
for(response in 1:3) {
	preds <- as_tibble(all_preds[,,response])
	colnames(preds) = 1:5
	preds$sample=1:nrow(preds)
	preds <- pivot_longer(preds, cols=1:5, names_to="pred", values_to="p")
	preds$response <- response
	plot_t <- add_row(plot_t, preds)
}
plot_t %>%
	ggplot() +
	geom_line(aes(x=pred, y=p, group=sample), alpha=0.1) +
	facet_wrap(~response) +
	ggtitle("Intercept ~ Default, b ~ N(0,1.5)")
ggsave("int_stud_b_1.5.png", scale=0.5)
