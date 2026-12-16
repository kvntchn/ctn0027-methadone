#| purpose: importing data and preliminary data cleaning
#| date: September 24, 2026
library(tidyverse)
library(data.table)
library(here)

source('scripts/00-helpers.R')
path_to_data <- "../Shortcuts/CTNtrials/ctn27_met/"

# Daily data
daily_data <- readRDS(paste0(
  path_to_data,
  "ctn27_met_day_long.rds"
))
setDT(daily_data)
setorder(daily_data, who, day_of_intervention)

# Re-level variables
daily_data[,`:=`(
  age0 = age^2,
  age27 = (age > 27) * (age - 27)^2,
  age36 = (age > 36) * (age - 36)^2,
  age46 = (age > 46) * (age - 46)^2,
  sex = factor(
    sex,
    c("male", "female"),
    c("Male", "Female")),
  xrace = factor(
    xrace,
    1:4,
    c("Non-Hispanic white",
      "Non-Hispanic African American",
      "Hispanic", "Other")),
  hwithdraw = factor(
    hwithdraw,
    1:4,
    c("Minimal to mild (0-12)",
      "Minimal to mild (0-12)",
      "Moderate to severe (13-48)",
      "Moderate to severe (13-48)"
    )
  )
)]
setorder(daily_data, who, day_of_intervention)

daily_data[,`:=`(
  d_met_dose = c(met_dose[1], diff(met_dose))
), who]
# daily_data[,`:=`(
#   n_use = sapply(
#     1:.N,
#     function (i) {
#       sum(use_today[max(1, i - 6):i], na.rm = T)
#     }),
#   n_dose_changes = sapply(
#     1:.N,
#     function (i) {
#       sum((d_met_dose[max(1, i - 6):i] != 0) >=
#             use_today[max(1, i - 6):i]
#           , na.rm = T)
#     }),
#   n_dose_increases = sapply(
#     1:.N,
#     function (i) {
#       sum((d_met_dose[max(1, i - 6):i] > 0) >=
#             use_today[max(1, i - 6):i]
#           , na.rm = T)
#     })
# ), .(who)]

# Loss to FU?
daily_data[, `:=`(
  observed = as.integer(
    max(relapse, na.rm = T) > 0 |
      day_of_intervention < max(day_of_intervention) |
      max(day_of_intervention) == 24 * 7)
), who]

# Weekly data
weekly_data <- readRDS(paste0(
  path_to_data,
  "ctn27_met_week_sf36_useb4dose.rds"
))
setDT(weekly_data)

# Re-level variables
weekly_data[,`:=`(
  age0 = age^2,
  age27 = (age > 27) * (age - 27)^2,
  age36 = (age > 36) * (age - 36)^2,
  age46 = (age > 46) * (age - 46)^2,
  sex = factor(
    sex,
    c("male", "female"),
    c("Male", "Female")),
  xrace = factor(
    xrace,
    1:4,
    c("Non-Hispanic white",
      "Non-Hispanic African American",
      "Hispanic", "Other")),
  hwithdraw = factor(
    hwithdraw,
    1:4,
    c("Minimal to mild (0-12)",
      "Minimal to mild (0-12)",
      "Moderate to severe (13-48)",
      "Moderate to severe (13-48)"
    )
  )
)]

weekly_met_dose <- make_long("dose_this_week", "met_dose")
weekly_opioid_use <- make_long("use_this_week", "opioid_use")
weekly_responsive_increase <- make_long("dose_increase_this_week", "dose_increase")
weekly_any_use <- make_long("any_use_7d", "any_use")
weekly_relapse <- make_long("relapse_this_week", "relapse")
weekly_data_long <- weekly_data[
  ,
  names(weekly_data)[!grepl("wk", names(weekly_data))],
  with = F][
    weekly_met_dose, on = .(who)
  ][
    weekly_opioid_use, on = .(who, week)
  ][
    weekly_responsive_increase, on = .(who, week)
  ][
    weekly_any_use, on = .(who, week)
  ][
    weekly_relapse, on = .(who, week)
  ]
weekly_data_long[,`:=`(
  day_of_intervention = week * 7
)]
setorder(weekly_data_long, who, week)

weekly_data_long[,`:=`(
  d_met_dose = c(met_dose[1], diff(met_dose))
), who]

weekly_data_long[, `:=`(
  observed = as.integer(
    max(relapse, na.rm = T) > 0 |
      week < max(week) | max(week) == 24)
), who]

# Get time-varying variables from daily data
weekly_data_long <- merge(
  weekly_data_long,
  daily_data[,.(
    n_use = sum(use_today, na.rm = T),
    n_dose_changes = sum(d_met_dose != 0, na.rm = T),
    n_dose_increases = sum(d_met_dose > 0, na.rm = T),
    n_responsive_dose_changes = sum(
      cumsum(use_today) > 0 & d_met_dose != 0, na.rm = T),
    n_responsive_dose_increases = sum(
      cumsum(use_today) > 0 & d_met_dose > 0, na.rm = T)
  ), .(who, week = week_of_intervention)],
  all.x = T, all.y = F,
  by = c("who", "week")
)

# First day dose
weekly_data_long <- merge(
  weekly_data_long[,!grepl(
    "day_1_dose",
    names(weekly_data_long)),
    with = F],
  daily_data[,.(
    day_1_dose = met_dose[!is.na(met_dose)][1]), who],
  by = "who"
)