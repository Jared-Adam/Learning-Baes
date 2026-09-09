# packages ####

# data ####
metaCt_df

# look at the relationships of dens and ants and el ####

AxD <- ggplot(metaCt_df, aes(x = dens_m, y = Ants)) +
  geom_smooth(method = 'gam', formula = y ~ s(x, k = 4)) +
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
    elCenterScale = scale(el, center = TRUE, scale = TRUE)
  ) %>%
  print(n = 10)
