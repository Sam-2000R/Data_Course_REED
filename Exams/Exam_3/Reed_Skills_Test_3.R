library(tidyverse)
library(broom)

df <- read_csv("FacultySalaries_1995.csv")
View(df)

names(df)

#tidy for the graph
df_tidy <- df %>%
  select(!c(NumInstructors, NumFacultyAll, contains("ProfSalaryAll"), contains("ProfCompAll"))) %>%
  rename_with(\(x) str_replace(x, "^Num(Full|Assoc|Assist)Profs$", "Avg\\1ProfNum")) %>%
  pivot_longer(
    cols = matches("Full|Assoc|Assist"),
    names_to = c("Rank", ".value"),
    names_pattern = "Avg(Full|Assoc|Assist)Prof(Salary|Comp|Num)"
  )

View(df_tidy)

#need to select for what is in the graph
df_tidy <- df %>%
  select(FedID, UnivName, State, Tier,
         AvgFullProfSalary, AvgAssocProfSalary, AvgAssistProfSalary) %>%
  pivot_longer(cols = c(AvgFullProfSalary, AvgAssocProfSalary, AvgAssistProfSalary),
               names_to = "Rank",
               values_to = "Salary")

df_tidy$Rank <- str_remove(df_tidy$Rank, "Avg")
df_tidy$Rank <- str_remove(df_tidy$Rank, "ProfSalary")

unique(df_tidy$Rank)
View(df_tidy)

#remake the graph
df_tidy %>%
  filter(Tier != "VIIB") %>%
  ggplot(aes(x = Rank, y = Salary, fill = Rank)) +
  geom_boxplot() +
  facet_wrap(~Tier) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))

#anova
anova_data <- df_tidy %>%
  filter(Tier != "VIIB")

model <- aov(Salary ~ State + Tier + Rank, data = anova_data)
summary(model)
#exam doesn't say to evaluate anova so I'm not going to

#now must tidy the juniper oils data

oils <- read_csv("Juniper_Oils.csv")
View(oils)
#q4 wants chemicals named under ChemicalID, so I'll tidy that way. not as easy to find patterns to sort in this one so 
#has to be specific

chemicals <- c("alpha-pinene","para-cymene","alpha-terpineol","cedr-9-ene","alpha-cedrene",
               "beta-cedrene","cis-thujopsene","alpha-himachalene","beta-chamigrene","cuparene",
               "compound 1","alpha-chamigrene","widdrol","cedrol","beta-acorenol","alpha-acorenol",
               "gamma-eudesmol","beta-eudesmol","alpha-eudesmol","cedr-8-en-13-ol",
               "cedr-8-en-15-ol","compound 2","thujopsenal")

oils_tidy <- oils %>%
  pivot_longer(cols = all_of(chemicals),
               names_to = "ChemicalID",
               values_to = "Concentration")
View(oils_tidy)


#now to create the graph based on q4, it's faceted, minimal theme as usual

oils_facet <- ggplot(oils_tidy, aes(
  x = YearsSinceBurn,
  y = Concentration)) +
  geom_smooth() +
  facet_wrap(~ChemicalID, scales = "free_y") +
  theme_minimal()
print(oils_facet)

#have to make a model with glm looks like it wants to compare all the chemicals can compare with concentration
oil_model <- glm(Concentration ~ ChemicalID * YearsSinceBurn, data = oils_tidy)
glimpse(oil_model)

#Its messy! I have to use the tidy function from the broom r package

tidy(oil_model) %>%
  filter(p.value < 0.05, term != "(Intercept)") %>%
  mutate(term = str_remove(term, "ChemicalID"))
#exam does not say to analyze it, just wants the data frame
