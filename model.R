# packages ####
#library(ggResidpanel)
library(effects)
library(effectsize)
library(emmeans)
library(lme4)
library(car)

# model ####
df_m
hist(df_m$Ants)
hist(df_m$Spiders)
# 8/31/26, I need sun and shade for random effect, dont have yet
?glmer
m1 <- glmer.nb(el ~ Ants + (1 | qtag), data = df_m)
m2 <- glmer(el ~ Ants + (1 | qtag), data = df_m, family = poisson)

anova(m1, m2)
summary(m2)

hist(residuals(m2))
plot(allEffects(m2))


plot(
  allEffects(m2),
  type = 'link',
  ylab = 'estimated log differnces in ant pop',
  grid = T
)
plot(
  allEffects(m2),
  type = 'response',
  xlim = c(0, 1),
  ylab = 'estimated probability differnces in ant pop',
  grid = T
)


emmeans(m2, ~Ants, var = "el")
effectsize(m2) # for every unit increase in elevation, ants increase by 0.09ß
