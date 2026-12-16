#| purpose :  data cleaning, variable engineering, and exploration
#| date :  October 5, 2026

library(tidyverse)
library(ggnewscale)
library(data.table)

source('scripts/01-get-data.R')

# Phases in dosing  ####
# Any re-starters?
daily_data[, `:=`(low_dose = {
  low_dose <- rep(F, .N)
  first_change_when <- which(c(0, diff(met_dose)) > 0)
  if (length(first_change_when) > 0) {
    low_dose[-(1:min(first_change_when))] <-
      met_dose[-(1:min(first_change_when))] <= met_dose[1]
  }
  low_dose
}), who]
daily_data[, `:=`(another_low_dose = c(1, diff(low_dose)) == 1), who]
daily_data[, `:=`(cycle = {
  cycle <- rep(1, .N)
  if (.N > 1) {
    for (i in 2:.N) {
      cycle[i] <- cycle[i - 1] + another_low_dose[i] * (
        shift(met_dose, 1)[i] != shift(
          met_dose, -1, fill = met_dose[.N])[i])
    }
  }
  cycle
}), who]

# First, make smoothed dose curve by removing blips that may have
# been the result of missed doses
daily_data[, (
  c(
    "acute_reduction",
    "days_to_return",
    "return_to_previous",
    "days_since_reduction",
    "smoothed_met_dose"
  )
) := {
  # Initialize vectors
  smoothed_met_dose <- met_dose
  acute_reduction <- return_to_previous <- rep(F, .N)
  days_since_reduction <- days_to_return  <- rep(as.numeric(NA), .N)
  
  # When were there any reductions in dose?
  reduction <- met_dose < shift(met_dose, 1, fill = -Inf)
  # How many days (up to 5) until returning to previous dose or higher?
  days_to_return[which(reduction)] <- sapply(
    which(reduction), function(i) {
      if (i < .N) {
        returned_logical <- met_dose[(i + 1):min(.N, i + 5)] >= 
          met_dose[i - 1]
        if (sum(returned_logical) > 0) {
          return(min(which(returned_logical)))
        } else {
          return(as.numeric(NA))
        }
      } else {
        return(as.numeric(NA))
      }
    })
  
  # Mark dose reduction as acute if original dose recovered
  # And if reduction only on one day
  acute_reduction <- reduction & days_to_return <= 5
  acute_reduction <- c(F, diff(acute_reduction) == 1) &
    acute_reduction != shift(acute_reduction, 1, fill = F)
  acute_reduction[is.na(acute_reduction)] <- F
  
  # Days since dose reduction
  if (sum(acute_reduction) > 0) {
    for (i in which(acute_reduction)) {
      days_since_reduction[(i + 1):(length(days_since_reduction))] <- 
        seq(length.out = length(days_since_reduction) - i)
    }
  }
  
  # Indicate days during which dose was increased to original dose
  if (sum(!is.na(days_to_return)) > 0 &
      sum(acute_reduction, na.rm = T) > 0) {
    return_to_previous_list <- lapply(
      1:length(which(acute_reduction)), function(i) {
        which(acute_reduction)[i] + 
          c(1:(days_to_return[which(acute_reduction)][i]))
      })
    return_to_previous[unlist(return_to_previous_list)] <- T
  }
  
  # Assign smoothed dose
  smoothed_met_dose[which(acute_reduction)] <- 
    shift(met_dose, 1)[which(acute_reduction)]
  
  if (any(days_to_return > 1, na.rm = T) &
      sum(acute_reduction, na.rm = T) > 0) {
    smooth_which_list <- lapply(return_to_previous_list, function(x) {
      x[-length(x)]
    })
    smooth_which_list <- smooth_which_list[sapply(
      smooth_which_list, length) > 0]
    smoothed_met_dose[unlist(smooth_which_list)] <- unlist(
      lapply(smooth_which_list, function(i) {
        rep(smoothed_met_dose[min(i) - 1], length(i))
      }))
  }
  
  list(
    acute_reduction,
    days_to_return,
    return_to_previous,
    days_since_reduction,
    smoothed_met_dose
  )
}, .(who, cycle)]

# Cycle start
daily_data[, `:=`(new_cycle = !duplicated(cycle)), who]

# dose periods demarcated by increases
daily_data[, `:=`(dose_period = {
  runs <- rle(c(0, diff(smoothed_met_dose)) > 0)
  unlist(sapply(1:length(runs$lengths), function(i) {
    rep(cumsum(runs$values)[i] + 1, runs$lengths[i])
  }))
}), who]

# Escalation
daily_data[, `:=`(escalation = c(F, diff(smoothed_met_dose) > 0)), 
           .(who, cycle)]

# Stable?
daily_data[, `:=`(stable = c(F, diff(smoothed_met_dose) == 0)), 
           .(who, cycle)]

# De-escalation
daily_data[, `:=`(reduction = c(F, diff(smoothed_met_dose) < 0)),
           .(who, cycle)]

# # Check for mutual exclusivity
# daily_data[new_cycle == 1 & escalation == 1]
# daily_data[new_cycle == 1 & stable == 1]
# daily_data[new_cycle == 1 & reduction == 1]
# daily_data[escalation == 1 & stable == 1]
# daily_data[escalation == 1 & reduction == 1]
# daily_data[reduction == 1 & stable == 1]

# If not escalating, stable, or reducing, then in transition
nrow(daily_data[escalation + stable + reduction + new_cycle == 0, ]) /
  nrow(daily_data)
daily_data[(escalation + stable + reduction + new_cycle) == 0,
           transition := T]
daily_data[is.na(transition), transition := F]

# Add dose reduction counts to weekly data
weekly_data_long <- merge(
  weekly_data_long,
  daily_data[, .(
  n_acute_reductions = sum(acute_reduction)
  ), .(who, week = week_of_intervention)],
  all.x = T, all.y = F,
  by = c("who", "week")
)