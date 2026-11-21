
########################

#Conduct OLS to confirm interaction effects as reported in section 3.3. Interaction of mediator variables

#######################

###
#Interaction median age, uhc 
###

df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(median_age) + scale(uhc) + (scale(median_age)*scale(uhc)), .)} %>%   
  summary()

# interaction between median age and uhc is significant on 1% level
# beta of median_age*uhc = -15.426. 
# for each one-unit increase in uhc, the effect (slope) of median age on mortality decreases by 15 units.
# In other words, the relationship between median age and mortality becomes weaker as uhc increases,
# and the effect of uhc becomes more negative (higher negative impact) as age increases.

###
#Interaction median age, vacc
###

df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(median_age) + scale(vacc) + (scale(median_age)*scale(vacc)), .)} %>%   
  summary()


###
#Interaction age 65 and above, uhc
###

df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(age_65plus) + scale(uhc) + (scale(age_65plus)*scale(uhc)), .)} %>%   
  summary()


###
#Interaction age 65 and above, vacc
###

model_4 <- df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(age_65plus) + scale(vacc) + (scale(age_65plus)*scale(vacc)), .)}

summary(model_4)

estimate_residuals_model4 <- data.frame(
  iso_3c   = df_complete_all$iso3c,
  observed = scale(df_complete_all$excess_mort),
  estimate = fitted(model_4),
  residual = residuals(model_4)
)

# plot estimates of model 4
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

map_data_model4 <- world %>%
  left_join(estimate_residuals_model4, by = c("iso_a3" = "iso_3c")) %>%
  filter(region_un != "Antarctica")

p_model4_estimate <- ggplot(data = map_data_model4) +
  geom_sf(aes(fill = estimate), color = "white", linewidth = 0.15) +
  scale_fill_gradient2(
    low = "#2166ac", mid = "white", high = "#b2182b",
    midpoint = 0, na.value = "grey85",
    name = "Estimate\n(z-score)"
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 11),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.margin = margin(5, 5, 5, 5, "pt")
  ) 
  labs(title = "Estimated Excess Mortality (Modell 4)")

# plot observed excess mortality
  
p_observed <- ggplot(data = map_data_model4) +
    geom_sf(aes(fill = observed), color = "white", linewidth = 0.15) +
    scale_fill_gradient2(
      low = "#2166ac", mid = "white", high = "#b2182b",
      midpoint = 0, na.value = "grey85",
      name = "Observed\n(z-score)"
    ) +
    theme_void() +
    theme(
      legend.position = "right",
      legend.text = element_text(size = 11),
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
      plot.margin = margin(5, 5, 5, 5, "pt")
    ) 
  labs(title = "Observed Excess Mortality")
  p_observed
wrap_plots(p_model4_estimate, p_observed, ncol = 1) &
    theme(
      legend.position = "right",
      legend.text = element_text(size = 11),
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
      plot.margin = margin(5, 5, 5, 5, "pt")
    )
  
wrap_plots(p_model4_estimate, p_observed, nrow = 2)