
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


####################################
#Interaction age 65 and above, vacc
####################################

#run OLS
model_4 <- df_complete_all %>%
  {lm(scale(excess_mort) ~ scale(age_65plus) + scale(vacc) + (scale(age_65plus)*scale(vacc)), .)}
summary(model_4)

#put together observed, estimates and residuals per country
estimate_residuals_model4 <- data.frame(
  iso_3c   = df_complete_all$iso3c,
  observed = scale(df_complete_all$excess_mort),
  estimate = fitted(model_4),
  residual = residuals(model_4)
)

# plot estimates of model 4
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
world <- world %>%
  mutate(iso_a3 = case_when(
    iso_a2_eh == "FR" ~ "FRA",
    iso_a2_eh == "NO" ~ "NOR",
    TRUE ~ iso_a3
  ))

map_data_model4 <- world %>%
  left_join(estimate_residuals_model4, by = c("iso_a3" = "iso_3c")) %>%
  filter(region_un != "Antarctica")

p_model4_estimate <- ggplot(data = map_data_model4) +
  geom_sf(aes(fill = estimate), color = "grey45", linewidth = 0.15) +
  scale_fill_gradient2(
    low = "#2166ac", mid = "#ebf5fb", high = "#b2182b",
    midpoint = 0, na.value = "white",
    name = "Estimate\n(z-score)"
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 11),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.margin = margin(5, 5, 5, 5, "pt")
  )

# plot observed excess mortality
  
p_observed <- ggplot(data = map_data_model4) +
    geom_sf(aes(fill = observed), color = "grey45", linewidth = 0.15) +
    scale_fill_gradient2(
      low = "#2166ac", mid = "#ebf5fb", high = "#b2182b",
      midpoint = 0, na.value = "white",
      name = "Observed\n(z-score)"
    ) +
    theme_void() +
    theme(
      legend.position = "right",
      legend.text = element_text(size = 11),
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
      plot.margin = margin(5, 5, 5, 5, "pt")
    ) 

p_residual <- ggplot(data = map_data_model4) +
  geom_sf(aes(fill = residual), color = "grey45", linewidth = 0.15) +
  scale_fill_gradient2(
    low = "#2166ac", mid = "#ebf5fb", high = "#b2182b",
    midpoint = 0, na.value = "white",
    name = "Residual\n(z-score)",
    breaks = c(-1, 0, 1),
    labels = c("-1 (Overestimate)", "0", "1 (Underestimate)")
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 11),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
    plot.margin = margin(5, 5, 5, 5, "pt")
  )


wrap_plots(p_model4_estimate, p_observed, p_residual, ncol = 1) &
    theme(
      legend.position = "right",
      legend.text = element_text(size = 11),
      plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
      plot.margin = margin(5, 5, 5, 5, "pt")
    )

#write results of OLS to output folder
readr::write_csv(estimate_residuals_model4, "outputs/estimate_residuals_model4.csv")

#Alternative Spearman Correlation
cor_spearman_model4 <- cor.test(
  estimate_residuals_model4$estimate,
  estimate_residuals_model4$observed,
  method = "spearman",
  exact = FALSE
)
print(cor_spearman_model4)