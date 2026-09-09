# packages ####

# data ####
metaCt_df

# look at the relationships of dens and ants and el ####

ggplot(metaCt_df, aes(x = dens_m, y = Ants)) +
  geom_smooth(method = 'gam', formula = y ~ s(x, k = 4)) +
  geom_point() +
  theme_bw() +
  xlab("Densiometer (average of all directions)") +
  ylab("Ants") +
  labs(title = "Ants X Densiometer (all Loc)") +
  theme(
    axis.title = element_text(size = 24),
    panel.grid = element_blank(),
    plot.title = element_text(size = 24),
    axis.text = element_text(size = 24),
    legend.text = element_text(size = 18),
    axis.ticks.length = unit(.25, 'cm'),
    legend.title = element_text(size = 20),
    strip.text.x = element_text(size = 20)
  )

ggsave(
  "AntsxDensiometer.pdf",
  plot = AxD,
  height = 6,
  width = 8,
  units = "in",
  dpi = 800
)

# Modeling ####

# center and scale elevatio
# leave densiometer for now

df_m2 <- metaCt_df %>%
  mutate(
    elCenter = el - mean(el),
    elCenterScale = scale(el, center = TRUE, scale = TRUE),
    densCenterScale = scale(dens_m, center = TRUE, scale = TRUE),
    densCenter = dens_m - mean(dens_m)
  ) %>%
  print(n = 10)

b_m2_priors <- c(
  set_prior("normal(0,2)", class = "b"),
  set_prior("normal(2.2, 1.5)", class = "Intercept")
)

log(mean(df_m2$Ants))
log(median(df_m2$Ants))

curve(dnorm(x, mean = 2.2, sd = 2), from = log(0.01), to = log(max(df_m2$Ants)))

b_m2 <- brm(
  Ants ~ elCenterScale * densCenterScale + (1 | loc / band),
  family = negbinomial(),
  prior = b_m2_priors,
  data = df_m2,
  control = list(
    adapt_delta = 0.95
  ),
  backend = 'cmdstanr',
  chains = 6,
  cores = 6,
  iter = 6000,
  warmup = 3000
)
# when I lowered the jumps to 0.95, my EES dropped below 100
# why is that a thing?

b_m2


pp_check(b_m2, ndraws = 100)
plot(conditional_effects(b_m2), points = TRUE)
prior_summary(b_m2)

metaCt_df

ggplot(data = metaCt_df, aes(x = el, y = dens_m)) +
  geom_point()
cor(x = metaCt_df$el, y = metaCt_df$dens_m)
hist(metaCt_df$dens_m)
