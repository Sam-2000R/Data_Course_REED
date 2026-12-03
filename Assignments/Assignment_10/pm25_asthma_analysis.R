library(tidyverse)
library(easystats)

# Question: Is higher PM2.5 associated with more asthma ER visits?

df <- read_csv("./asthma_er_county_clean.csv")
glimpse(df)
df %>% count(county)   # 132 months per county

# month as a category
df <- df %>%
  mutate(county = factor(county),
         month = factor(month))

# ---- Descriptive stats ----
df %>%
  group_by(county) %>%
  summarise(mean_pm25 = mean(avgpm25),
            sd_pm25 = sd(avgpm25),
            mean_visits = mean(asthma_ed_visits),
            sd_visits = sd(asthma_ed_visits))

# ---- Scatter plot ----
scatter_plot <- ggplot(df, aes(
  x = avgpm25,
  y = asthma_ed_visits,
  color = county)) +
  geom_point() +
  geom_smooth(method = "lm", color = "black") +
  facet_wrap(~county, scales = "free_y") +
  labs(x = "Average PM2.5", y = "ER Visits", title = "PM2.5 Vs. ER Visits by Month")
print(scatter_plot)

# ---- Correlation by county ----
df %>%
  group_by(county) %>%
  summarise(r = cor(avgpm25, asthma_ed_visits),
            p = cor.test(avgpm25, asthma_ed_visits)$p.value)
# weak and mixed, so add the other variables in a model

# ---- Models ----
# ER visits are counts, so use poisson
m1 <- glm(asthma_ed_visits ~ avgpm25, data = df, family = poisson)
m2 <- glm(asthma_ed_visits ~ avgpm25 + county, data = df, family = poisson)
m3 <- glm(asthma_ed_visits ~ avgpm25 + county + month, data = df, family = poisson)
m4 <- glm(asthma_ed_visits ~ avgpm25 + county + month + year, data = df, family = poisson)

compare_performance(m1, m2, m3, m4)

# poisson assumes variance = mean, check that
check_overdispersion(m4)

# overdispersed, so refit with negative binomial
final <- MASS::glm.nb(asthma_ed_visits ~ avgpm25 + county + month + year, data = df)
summary(final)

# change in ER visits per 10 ug/m3 of PM2.5 (1.05 = 5% more visits)
exp(coef(final)["avgpm25"] * 10)
exp(confint.default(final)["avgpm25", ] * 10)   # 95% CI

ggsave("./pm_vs_visits.png", plot = scatter_plot, width = 10, height = 6, dpi = 300)
