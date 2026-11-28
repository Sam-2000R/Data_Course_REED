library(tidyverse)
library(modelr)
library(easystats)

#importing the data
grad <- read_csv("../../Data/GradSchool_Admissions.csv")
View(grad)

#Change rank to a factor
glimpse(grad)
summary(grad)

grad <- grad %>%
  mutate(rank = factor(rank))
glimpse(grad)

#Explore the data with figures
grad %>%
  ggplot(aes(x = factor(admit), y = gre)) +
  geom_boxplot()
# Higher gre appears associated with higher admission

grad %>%
  ggplot(aes(x = factor(admit), y = gpa)) +
  geom_boxplot()
#higher gpa appears associated with higher admission

grad %>%
  ggplot(aes(x = rank, fill = factor(admit))) +
  geom_bar(position = "fill")
#Higher ranked schools more likely to have higher admissions

#models
mod1 <- glm(data = grad,
            formula = admit~ gre,
            family = binomial)
mod2 <- glm(data = grad,
            formula = admit~ gre + gpa,
            family = binomial)
mod3 <- glm(data = grad,
            formula = admit~ gre + rank,
            family = binomial)
mod4 <- glm(data = grad,
            formula = admit~ gre * gpa + rank,
            family = binomial)
mod5 <- glm(data = grad,
            formula = admit~ gre + gpa + rank,
            family = binomial)

comps <- compare_performance(mod1, mod2, mod3, mod4, mod5, rank = TRUE)
model_parameters(mod5)
comps %>% plot()
comps # mod5 and 3, have good BIC, AIC, TJUR r2. I'll test these two.

#Test models on held out data
set.seed(123)
training_rows <- sample(1:nrow(grad), size = round(0.8 * nrow(grad)))
train_data <- grad[training_rows, ]
test_data  <- grad[-training_rows, ]

# refit top models on held data
mod3_train <- glm(data = train_data,
                  formula = admit ~ gre + rank,
                  family = binomial)

mod5_train <- glm(data = train_data,
                  formula = admit~ gre + gpa + rank,
                  family = binomial)

# predict test_data and see how they do

test_preds <- gather_predictions(test_data, mod3_train, mod5_train, type = "response")
test_preds
test_preds %>%
  ggplot(aes(x = factor(admit), y = pred, fill = model)) +
  geom_boxplot() +
  theme_minimal() +
  labs(
    fill = "Model")
#model 3 and 5 appear to be about equivlelent
model_parameters(mod5) # model 5 has a low p value

## Conclusions
model_parameters(mod5, exponentiate = TRUE)
# admission is significantly associated with school rank and gre score, but gpa doesn't seem to matter much.
# Model 5 is my best model choice because even though model 3 is simpler, model 5 has good predicitons and a more signifcant p-value.
# rank 2 has a 1 in 2 chance of admission to grad school, based on the odds ratio.