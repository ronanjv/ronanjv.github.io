library(tidyverse)
library(emmeans)
library(ggeffects)
library(patchwork)
library(lme4)
source("plotInfluence.R")
source("plotResiduals.R")

dat = read_csv("Lei26.csv")

dat <- dat |>
  dplyr::select(resp, SID, Condition, Age, HHIncome, Race, Gender, Location, t_race) |>
  rename(Placement = resp,
         ID = SID,
         SubRace = Race,
         SubGender = Gender,
         TargetRace = t_race) |>
  mutate(Condition = if_else(Condition=="1", "3-House", "2-House"), #0 is primed (2 houses)
         Placement = snakecase::to_title_case(Placement),
         SubGender = case_when(SubGender==1 ~ "Girl", 
                               SubGender==0 ~ "Boy",
                               TRUE ~ "Not Reported"),
         SubRace = case_when(SubRace=="1" ~ "Black",
                          SubRace=="2" ~ "White", 
                          SubRace=="3" ~ "Asian", 
                          SubRace=="4" ~ "LatinX",
                          SubRace=="5" ~ "Other",
                          SubRace==""  ~ "Not Reported",
                          grepl(x=SubRace, pattern = ",") ~ "Multiple",
                          TRUE         ~ NA),
          HHIncome = as.numeric(stringr::str_replace(HHIncome, pattern = ",", ""))) |>
  mutate(Condition = factor(Condition,levels=c("3-House","2-House")),
         Placement = factor(Placement, levels = c("Poor","Middle","Rich")),
         TargetRace = factor(TargetRace, levels=c("White","Black","LatinX","Asian")))

newdat = dat |> 
  group_by(ID, Condition, Age, Location, SubRace, TargetRace) |>
  dplyr::summarize(n_trials   = n(),
            Poor  = mean(Placement == "Poor"),
            Middle = mean(Placement == "Middle"),
            Rich  = mean(Placement == "Rich"),
            .groups = "drop") |>
              dplyr::select(-Middle) |>
  pivot_longer(c(Poor, Rich),
               values_to = "Proportion",
               names_to = "Placement") |>
  mutate(Placement = factor(Placement, levels = c("Poor", "Rich")))

p1 = ggplot(data = newdat |> filter(Condition == "3-House", Placement == "Poor")) +
  stat_summary(fun = "mean", geom = "col", position = "stack", aes(x = TargetRace, y = Proportion, fill = "Poor"))+
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = 0.2, aes(x = TargetRace, y = Proportion)) +
  labs(x = "Race", y = "Proportions", title = "3-House Poor") +
  theme_minimal()
p2 = ggplot(data = newdat |> filter(Condition == "2-House", Placement == "Poor")) +
  stat_summary(fun = "mean", geom = "col", position = "stack", aes(x = TargetRace, y = Proportion, fill = "Poor"))+
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = 0.2, aes(x = TargetRace, y = Proportion)) +
  labs(x = "Race", y = "Proportions", title = "2-House Poor") +
  theme_minimal()
p3 = ggplot(data = newdat |> filter(Condition == "3-House", Placement == "Rich")) +
  stat_summary(fun = "mean", geom = "col", position = "stack", aes(x = TargetRace, y = Proportion, fill = "Rich"))+
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = 0.2, aes(x = TargetRace, y = Proportion)) +
  labs(x = "Race", y = "Proportions", title = "3-House Rich") +
  theme_minimal() 
p4 = ggplot(data = newdat |> filter(Condition == "2-House", Placement == "Rich")) +
  stat_summary(fun = "mean", geom = "col", position = "stack", aes(x = TargetRace, y = Proportion, fill = "Rich"))+
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = 0.2, aes(x = TargetRace, y = Proportion)) +
  labs(x = "Race", y = "Proportions", title = "2-House Rich") +
  theme_minimal()

all_levels <- c("Poor", "Rich") 


((p1 +p2) / (p3 + p4) ) & theme(legend.position = "none") & scale_y_continuous(limits = c(0, 1)) & scale_fill_discrete(limits = all_levels)



mod = glmer(Proportion ~  (1 | ID) + Placement * Condition * TargetRace + Age + Location + SubRace, data = newdat, family = 'binomial', weights = n_trials)
avg = ggaverage(mod, terms = c("Placement", "Condition", "TargetRace"))

results = tibble(Condition = avg$group, Race = avg$facet, Pick = avg$x, Prediction = avg$predicted, StdError = avg$std.error) |> arrange(Condition)

(ggplot(data = results |> filter(Condition == "3-House", Pick == "Poor")) +
  geom_col(aes(x = Race, y = Prediction, fill = "Poor")) +
  geom_errorbar(aes(x = Race, ymin = Prediction - 2*StdError, ymax = Prediction + 2*StdError), width = 0.2) +
  labs(title = "3-House Poor") +
ggplot(data = results |> filter(Condition == "2-House", Pick == "Poor")) +
  geom_col(aes(x = Race, y = Prediction, fill = "Poor")) +
  geom_errorbar(aes(x = Race, ymin = Prediction - 2*StdError, ymax = Prediction + 2*StdError), width = 0.2) +
  labs(title = "2-House Poor")) / 
(ggplot(data = results |> filter(Condition == "3-House", Pick == "Rich")) +
  geom_col(aes(x = Race, y = Prediction, fill = "Rich")) +
  geom_errorbar(aes(x = Race, ymin = Prediction - 2*StdError, ymax = Prediction + 2*StdError), width = 0.2) +
  labs(title = "3-House Rich") +
ggplot(data = results |> filter(Condition == "2-House", Pick == "Rich")) +
  geom_col(aes(x = Race, y = Prediction, fill = "Rich")) +
  geom_errorbar(aes(x = Race, ymin = Prediction - 2*StdError, ymax = Prediction + 2*StdError), width = 0.2) +
  labs(title = "2-House Rich")) & scale_fill_discrete(limits = all_levels) & scale_y_continuous(limits = c(0,1)) & theme_minimal() & theme(legend.position = "none")

sum = summary(mod)
coef = sum$coefficients


avg2 = ggaverage(mod, terms = c("Placement", "Condition"))

emm <- emmeans(mod, ~ Condition | TargetRace * Placement)

emm.prob <- regrid(emm, transform = "response")

emm.pairs = pairs(emm_prob, infer = TRUE)
pair.sum = summary(emm.pairs, adjust = "holm")
sig.pairs = pair.sum[which(pair.sum$p.value <= 0.05), c(2:5, 10)]

plotResiduals(mod)
