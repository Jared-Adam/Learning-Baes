# packages ####
library(brms)
library(tidyverse)
library(performance)
library(bayestestR)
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

# bayes with default prior ####

## Set up ####
df_m = df_m %>% mutate(
  elCenter = el - mean(el),
  elCenterScale = scale(el, center=TRUE, scale=TRUE),
  quadrat = paste(loc, band, sep='-')
)



b_m1 <- brm(Ants ~ elCenterScale + (1 | loc / band),
            family = negbinomial(),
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
pp_check(b_m1) 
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


# new prior ####

ant_prior <- c(prior(normal(25, 3), class = b, coef = Ants)) # idk what b means

b_m2 <- brm(el ~ Ants, data = df_m,
            prior = ant_prior)

prior_summary(b_m2)
summary(b_m2)
plot(b_m2)
