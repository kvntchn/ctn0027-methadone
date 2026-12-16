#| purpose: exploratory analyses
#| date: October 6, 2026

library(tidyverse)
library(ggnewscale)
library(data.table)

source('scripts/02-cleaning.R')

# Proportion of persons/person-weeks who increase dose within 7 days of use
weekly_data_long[, .(
  P = sum(opioid_use & d_met_dose > 0) / sum(opioid_use),
  opioid_use_ever = unique(opioid_use_ever)
), who][,.(
  Individuals = .N
), .(
  P = cut(
    P,
    c(-Inf, 0, 0.2, 0.4, 1)
  )
)] -> p_increase_by_individual
p_increase_by_individual[is.na(P), P := "Never used"]
p_increase_by_individual[, P := factor(P, c(levels(P), "No use"))]
p_increase_by_individual[,p_individuals := Individuals / sum(Individuals)]
p_increase_by_individual <- p_increase_by_individual[order(P)]


weekly_data_long[, .(
  `Person-weeks` = .N
),.(
  P = cut(
    p_dose_increased_after_use,
    c(-Inf, 0, 0.2, 0.4, 1)
  )
)] -> p_increase_by_person_week
p_increase_by_person_week[is.na(P), P := "No use"]
p_increase_by_person_week[, P := factor(P, c(levels(P), "Never used"))]
p_increase_by_person_week[,p_person_weeks := `Person-weeks` / sum(`Person-weeks`)]
p_increase_by_person_week <- p_increase_by_person_week[order(P)]
ggplot(
  weekly_data_long,
  aes(x = p_dose_increased_after_use)) +
  geom_histogram(bins = 20) +
  theme_bw() 

increase_dose_after_use_tab <- merge(
  p_increase_by_individual,
  p_increase_by_person_week,
  by = "P",
  all = T)
increase_dose_after_use_tab[,.(
  `Frequency dose increased within 7 days of use` = factor(
    P, labels = c("0%",
                  ">0% to 20%",
                  ">20% to 40%",
                  ">40% to 100%",
                  "Never used",
                  "No use")),
  `Persons (%)` = fcase(
    is.na(Individuals), as.character(NA),
    !is.na(Individuals), paste0(
      Individuals,
      " (", sprintf("%.1f", p_individuals * 100), "%)"
    )),
  `Person-weeks (%)` = fcase(
    is.na(`Person-weeks`), as.character(NA),
    !is.na(`Person-weeks`), paste0(
      `Person-weeks`,
      " (", sprintf("%.1f", p_person_weeks * 100), "%)"
    ))
)]

# By week?
weekly_data_long[, .(
  `Persons who used that week` = sum(opioid_use),
  `Persons with increased dose` = sum(d_met_dose > 0),
  `Persons with increased dose and use` = sum(d_met_dose > 0 & opioid_use),
  P = sum(opioid_use & d_met_dose > 0) / sum(opioid_use)
), week]

# Plot ####
## Proportion of persons/person-weeks who increase dose within 7 days of use ####
rbindlist(list(
  weekly_data_long[past_opioid_use == T, .(
    level = "Overall by person",
    p = p_dose_increased_after_use[.N]
  ), who][,-"who"],
  weekly_data_long[past_opioid_use == T, .(
    level = "By person-period",
    p = p_dose_increased_after_use
  )])) %>%
  ggplot(aes(x = p)) +
  geom_histogram(bins = 30) +
  facet_wrap(. ~ level, scales = "free_y") +
  theme_bw() +
  theme(panel.grid = element_blank()) +
  labs(x = "Proportion of weeks when dose was increased after use",
       y = "Count")

## Dose trajectory ####
## Plot dose trajectory for random individuals ####
set.seed(100)
who_random <- sample(unique(daily_data[, who]), 10)
plot_dose_trajectory(who_random)

## Those without dose reductions (n = 222) ####
plot_dose_trajectory(
  weekly_data_long[,.(no_reductions = all(d_met_dose >= 0)), who][
    no_reductions == T, who
  ],
  plot_daily = F,
  plot_smoothed = F,
  alpha_weekly = 0.4
) + theme(legend.position = "none")

## No dose increases (n = 21) ####
plot_dose_trajectory(
  weekly_data_long[,.(no_increases = all(d_met_dose <= 0)), who][
    no_increases == T, who
  ],
  plot_daily = F,
  plot_smoothed = F,
  alpha_weekly = 0.6
) + theme(legend.position = "none")

## Dose increase within 7 days of use but not always increase (n = 156) ####
plot_dose_trajectory(
  weekly_data_long[opioid_use == T & d_met_dose > 0 & !(
    who %in% weekly_data_long[,.(
      no_reductions = all(d_met_dose >= 0)), who][
        no_reductions == T, who]
  ), unique(who)],
  plot_daily = F,
  plot_smoothed = F,
  alpha_weekly = 0.4
)  + theme(legend.position = "none")

## Selected individuals for review ####
plot_dose_trajectory(
  id = "0401-03-1033",
  plot_smoothed = F,
  no_rug = T)
plot_dose_trajectory("0502-01-1032")
plot_dose_trajectory("0502-01-1089")
plot_dose_trajectory("0401-03-1017")
plot_dose_trajectory("0102-15-1230")
plot_dose_trajectory("0201-03-1139")
plot_dose_trajectory("0401-04-1270")
plot_dose_trajectory("0102-15-1056")
plot_dose_trajectory("0502-01-1057")
plot_dose_trajectory("0605-06-2012")

