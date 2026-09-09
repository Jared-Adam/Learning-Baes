# packages ####
library(brms)
library(tidyverse)
library(performance)
library(bayestestR)
library(tidybayes)
library(cmdstanr)
library(modelr)

# data ####

df_m
metaCt_df


# basic lm exmaple ####
qplot(el, Ants, data = df_m)
qplot(elCenter, Ants, data = df_m)

lm_f <- lm(Ants ~ el, df_m)
layout(matrix(1:4, nrow = 2))
plot(lm_f)
summary(lm_f)
confint(lm_f)

# bayes ####

## Set up ####
df_m = df_m %>% mutate(
  elCenter = el - mean(el),
  elCenterScale = scale(el, center=TRUE, scale=TRUE),
  quadrat = paste(loc, band, sep='-')
)


## Priors ####
b_m1_priors = c(
  set_prior("normal(0, 2)", class = "b"),
  set_prior("normal(2.2, 1.5)", class = 'Intercept')
)
# look at the prior 
median(log(df_m$Ants))
curve(dnorm(x, mean = 2.2, sd = 2), from = log(0.01), to = log(max(df_m$Ants)))

b_m1 <- brm(Ants ~ elCenterScale + (1 | loc / band),
            family = negbinomial(),
            prior = b_m1_priors,
            data = df_m,
            control = list(
              adapt_delta = 0.95 # Make more careful steps to reduce divergent transitions
            ),
            backend = 'cmdstanr', # Faster backend
            chains = 6,
            cores = 6,
            iter = 2000,
            warmup = 1000
            )

# Look at output
b_m1

# Check model fit
pp_check(b_m1, ndraws=100) 
  # Model-simulated data ("yrep") should follow the distribution of the
  # observed data ("y")

plot(conditional_effects(b_m1), points=TRUE)
prior_summary(b_m1)
bayes_R2(b_m1)
r2_bayes(b_m1)

# Hypothesis "test" with Bayes factors
bf_el = bayesfactor_parameters(b_m1,
                       parameters = 'elCenterScale',
                       null=0,
                       direction='two-sided')
  # This is one way to calculate a Bayes factor for individual parameters
  # (rather than for a whole model). But I forgot that you cannot calculate
  # Bayes factors with flat priors. You need to specify priors if you want to
  # calculate Bayes factors on parameters.
bf_el
plot(bf_el)

extract_draws(b_m1)

 
# plot ####

# Shortcut to plotting
b_m1_conditional_effects = conditional_effects(b_m1, effects = 'elCenterScale')
plot(b_m1_conditional_effects, points=TRUE)

new_data_b_m1 = df_m %>%
  data_grid(elCenterScale = seq(
    min(df_m$elCenterScale),
    max(df_m$elCenterScale),
    length=100
  ))

b_m1_preds = new_data_b_m1 %>%
  add_epred_draws(b_m1, re_formula=NA) %>%
  point_interval(.epred, .width=0.95)

# Add raw elevation
b_m1_preds = b_m1_preds %>%
  mutate(
    el = elCenterScale * sd(df_m$el) + mean(df_m$el)
  )

plot1 = ggplot(aes(x=el, y=.epred), data=b_m1_preds) +
  geom_line(data = , aes(y=.epred)) +
  geom_ribbon(data = b_m1_preds, aes(ymin=.lower, ymax=.upper), alpha=.2) +
  geom_point(data=df_m, aes(y=Ants))
  
plot1

ggsave('epic effort.pdf', plot1)
