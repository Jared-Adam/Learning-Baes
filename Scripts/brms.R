# packages ####
library(brms)
library(tidyverse)
# data ####

df_m


# basic lm exmaple ####
qplot(Ants, el, data = df_m)

lm_f <- lm(el ~ Ants, df_m)
layout(matrix(1:4, nrow = 2))
plot(lm_f)
summary(lm_f)
confint(lm_f)

# bayes with standard prior ####

b_m1 <- brm(el ~ Ants, data = df_m)
summary(b_m1)
plot(conditional_effects(b_m1))
prior_summary(b_m1)


# new prior ####

ant_prior <- c(prior(normal(25, 3), class = b, coef = Ants)) # idk what b means

b_m2 <- brm(el ~ Ants, data = df_m,
            prior = ant_prior)

prior_summary(b_m2)
summary(b_m2)
plot(b_m2)
