library(tidyverse)
library(gganimate)
library(gifski)
library(modelr)
library(easystats)

# Question: Is higher monthly PM2.5 associated with more asthma ER visits?
# Data: 4 counties (Davis, Salt Lake, Utah, Weber) x 12 months x 2004-2014 = 528 rows

df <- read_csv("./asthma_er_county_clean.csv", show_col_types = FALSE)
View(df)
glimpse(df)

# ---- 1. Check the data ----------------------------------------------------
glimpse(df)
# TODO: confirm every county has 132 rows (12 x 11 years) -> count()
# TODO: any NAs in avgpm25 or asthma_ed_visits? -> summarise(across(..., ~ sum(is.na(.x))))
# TODO: look at n_obs -- are some monthly PM2.5 averages based on very few days?
#       Decide whether to drop months under some cutoff, and say why in the writeup.

# ---- 2. Prep variables ----------------------------------------------------
df <- df %>%
  mutate(
    county = factor(county),
    month  = factor(month)   # month as a category, not a number (Jan isn't "less than" Dec)
    # TODO: optional season column -> case_when(month %in% c(12, 1, 2) ~ "Winter", ...)
    #       (do this before month becomes a factor, or compare against "12", "1", ...)
  )

# ---- 3. Descriptive stats -------------------------------------------------
desc <- df %>%
  group_by(county) %>%
  summarise(
    # TODO: mean, sd, min, max for avgpm25 and asthma_ed_visits
    .groups = "drop"
  )
print(desc)
# Note: Salt Lake will have far more visits just because it has more people.
#       That's why county needs to be in the models below.

# ---- 4. Main scatter plot -------------------------------------------------
pm_plot <- ggplot(df, aes(
  x = avgpm25,
  y = asthma_ed_visits,
  color = county)) +
  geom_point(alpha = 0.6) +
  # TODO: add a trend line per county -> geom_smooth(method = ...)
  facet_wrap(~county, scales = "free_y") +
  labs(x = "Average PM2.5 (µg/m³)", y = "Asthma ER Visits",
       title = "Monthly PM2.5 vs. Asthma ER Visits (2004-2014)")
print(pm_plot)

# ---- 5. Correlation within each county ------------------------------------
cor_by_county <- df %>%
  group_by(county) %>%
  summarise(
    # TODO: r = cor(...), and p-value from cor.test(...)$p.value
    .groups = "drop"
  )
print(cor_by_county)
# Hint: if PM2.5 is skewed, consider method = "spearman" -- see ?cor.test

# ---- 6. Models (build up one predictor at a time) -------------------------
# m1: PM2.5 only            -> the naive answer
# m2: PM2.5 + county        -> accounts for population differences
# m3: PM2.5 + county + month -> does PM2.5 still matter after seasonality?
#
# Visits are counts, so use Poisson: glm(formula, data = df, family = poisson)

m1 <- NULL  # TODO
m2 <- NULL  # TODO
m3 <- NULL  # TODO

# TODO: summary(m3) -- the avgpm25 coefficient is the main result
# TODO: exp() the avgpm25 coefficient -> multiplicative change in visits per 1 µg/m³
#       (exp(coef * 10) gives the change per 10 µg/m³, often easier to explain)

# ---- 7. Check the models --------------------------------------------------
# TODO: check_overdispersion(m3)
#       If overdispersed: refit with family = quasipoisson, or MASS::glm.nb()
# TODO: compare_performance(m1, m2, m3) -- which fits best? (AIC, R2)
# TODO: check_model(m3) -- diagnostic plots for the writeup

# ---- 8. Optional extras ---------------------------------------------------
# - Interaction: does the PM2.5 effect differ by county? -> avgpm25 * county
# - Lag: do ER visits respond to LAST month's PM2.5? -> group_by(county) + lag()
#   (arrange by year and month first)

# ---- 9. Save figures ------------------------------------------------------
ggsave("./pm_vs_visits.png", plot = pm_plot,
       width = 10, height = 6, dpi = 300)
