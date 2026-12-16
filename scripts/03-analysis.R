#| purpose: final data shaping, analysis, and results cleanup
#| date: November 30, 2026

source('scripts/02-cleaning.R')

library(gtsummary)
library(lmtp)
library(SuperLearner)

SL.tweaked_glmnet <- create.Learner(
  "SL.glmnet",
  params = list(nfold = 40)
)

learners <- c(
  "SL.mean",
  SL.tweaked_glmnet$names,
  "SL.glm",
  "SL.gam",
  "SL.xgboost",
  "SL.earth",
  "SL.ranger",
  NULL
)

# Define theme for plots
mytheme <- theme_bw() +
  theme(panel.grid = element_blank(),
        text = element_text(size = 10),
        strip.text = element_text(margin = margin(2, 2, 2, 2)),
        legend.box.margin = margin(0, 2, 2, 2),
        legend.margin = margin(0, 2, 2, 2),
        legend.key.size = unit(1, "line")
  )

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Final data cleaning ####
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Harmonize last week of follow-up across weekly and daily data
weekly_data_long[,`:=`(
  week_first_relapse = if (sum(relapse) == 0) {
    Inf
  } else {week[min(which(relapse == 1))]}
), who]
weekly_data_long[,`:=`(
  last_week = pmin(unique(week_first_relapse), max(week), na.rm = T)
), who]
weekly_data_long <- merge(
  weekly_data_long,
  daily_data[,.(
    last_week2 = max(week_of_intervention)
  ), who],
  by = "who",
  all.x = T, all.y = F)
weekly_data_long[,last_week := pmin(last_week, last_week2)]
weekly_data_long <- weekly_data_long[week <= last_week]

# Censoring indicator
weekly_data_long[,`:=`(
  observed = (week < last_week) | (last_week  == 24) | (max(relapse) > 0)
), who]

# Re-level race
weekly_data_long[,`:=`(
  xrace = factor(xrace, c(
    "Non-Hispanic white",
    "Non-Hispanic African American",
    "Hispanic",
    "Other"),
    c("Non-Hispanic white", 
      "Not non-Hispanic white",
      "Not non-Hispanic white",
      "Not non-Hispanic white"))
)]

# # Anybody censored?
# weekly_data_long[observed == F, unique(who)]
# weekly_data_long[who %in% weekly_data_long[observed == F, who], .(
#   who, week, observed, relapse, last_week
# )]

# Last week of follow-up
K <- max(weekly_data_long$week, na.rm = T)

# Order weekly data
setorder(weekly_data_long, who, week)

# Long data with time-varying variables
weekly_data_long[never_initiated == F,.(
  week = 1:K,
  
  opioid_use            = as.integer(opioid_use)[1:K],
  n_use                 = n_use[1:K],
  n_use_binary1         = as.integer(n_use >= 1)[1:K],
  n_use_binary2         = as.integer(n_use >= 2)[1:K],
  n_use_binary3         = as.integer(n_use >= 3)[1:K],
  n_use_binary4         = as.integer(n_use >= 4)[1:K],
  
  met_dose              = met_dose[1:K],
  d_met_dose            = d_met_dose[1:K],
  
  n_dose_increases           = n_dose_increases[1:K], 
  n_dose_increases_binary1   = as.integer(n_dose_increases >= 1)[1:K],
  n_dose_increases_binary2   = as.integer(n_dose_increases >= 2)[1:K],
  n_dose_increases_binary3   = as.integer(n_dose_increases >= 3)[1:K],
  n_dose_increases_binary4   = as.integer(n_dose_increases >= 4)[1:K],
  
  n_dose_changes         = n_dose_changes[1:K],
  n_dose_changes_binary1 = as.integer(n_dose_changes >= 1)[1:K],
  n_dose_changes_binary2 = as.integer(n_dose_changes >= 2)[1:K],
  n_dose_changes_binary3 = as.integer(n_dose_changes >= 3)[1:K],
  n_dose_changes_binary4 = as.integer(n_dose_changes >= 4)[1:K],
  
  n_responsive_dose_increases           = n_responsive_dose_increases[1:K], 
  n_responsive_dose_increases_binary1   = as.integer(n_responsive_dose_increases >= 1)[1:K],
  n_responsive_dose_increases_binary2   = as.integer(n_responsive_dose_increases >= 2)[1:K],
  n_responsive_dose_increases_binary3   = as.integer(n_responsive_dose_increases >= 3)[1:K],
  n_responsive_dose_increases_binary4   = as.integer(n_responsive_dose_increases >= 4)[1:K],
  
  n_responsive_dose_changes         = n_responsive_dose_changes[1:K],
  n_responsive_dose_changes_binary1 = as.integer(n_responsive_dose_changes >= 1)[1:K],
  n_responsive_dose_changes_binary2 = as.integer(n_responsive_dose_changes >= 2)[1:K],
  n_responsive_dose_changes_binary3 = as.integer(n_responsive_dose_changes >= 3)[1:K],
  n_responsive_dose_changes_binary4 = as.integer(n_responsive_dose_changes >= 4)[1:K],
  
  observed = c(observed[1:(K - 1)], min(observed, na.rm = T)),
  relapse = zoo::na.locf(c(relapse[1:(K - 1)], max(relapse, na.rm = T)))
), .(who)] -> data_long

# Baseline covariates
W_nodes <- c("sex", 
             "age",
             "xrace",
             "hwithdraw",
             # "hasBrainDamage",
             # "hasEpilepsy",
             # "hasSchiz",
             "hasBipolar", "hasAnxPan", "hasMajorDep",
             "alcdisorder",
             "bamphetamine30_base", 
             "bcannabis30_base",
             "bbenzo30_base", "ivdrug",
             # "falcohol", "fdrug",
             NULL
)

# Label covariates at baseline
labels_list <- list(
  sex = "Sex",
  age = "Age in years, median (Q1, Q3)",
  xrace = "Race/ethnicity",
  hwithdraw = "Highest COWS",
  hasEpilepsy = "Epilepsy",
  hasSchiz = "Schizophrenia",
  hasBrainDamage = "Brain damage",
  hasBipolar = "Bipolar disorder",
  hasAnxPan = "Anxiety or pain disorder",
  hasMajorDep = "Major depression",
  alcdisorder = "History of alcohol use disorder",
  bamphetamine30_base = "Amphetamine use",
  bcannabis30_base = "Cannabis use",
  bbenzo30_base = "Benzodiazepine use",
  ivdrug = "Intravenous drug use",
  A_cat = "First day methadone dose (mg)",
  relapse = "Relapse by 24 weeks",
  relapse_free = "Relapse by 24 weeks"
)

save(W_nodes,
     labels_list,
     file = "docs/resources/W.rdata")

W <- weekly_data_long[
  week == 1 & never_initiated == F,
  c("who", W_nodes), with = F]

# Re-level binary variables
W[,W_nodes[!W_nodes %in% c("sex", "age", "xrace", "hwithdraw")] := lapply(
  W_nodes[!W_nodes %in% c("sex", "age", "xrace", "hwithdraw")], function(x) {
    factor(as.character(get(x)), 0:1, c("No", "Yes"))})]

# Long data with time-varying and baseline variables
data_long <- merge(
  data_long,
  W,
  by = "who")

for (col_name in names(labels_list)) {
  if (col_name %in% names(data_long)) {
    attr(data_long[[col_name]], "label") <- labels_list[[col_name]]
  }
}
save(data_long, file = "docs/data_long.rdata")

# Summary of population characteristics
tbl_summary(merge(data_long[week == 1, -"relapse", with = F],
                  data_long[,.(relapse = max(relapse, na.rm = T)), who],
                  by = "who"), include = all_of(c(
                    W_nodes[!grepl("age[0-9]", W_nodes)], "relapse"))) |>
  # add_overall() |>
  modify_footnote(all_stat_cols() ~ NA)

# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Analysis: Dose changes in weeks 1-3 ####
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Shape data for lmtp
dat_d_met_dose <- make_data(
  L = lapply(1:K, function(i) {paste0("n_use_", i)}),
  A = list(paste0("d_met_dose_", 1:K)),
  C = paste0("observed_", 1:K),
  Y = paste0("relapse_", 1:K),
  time_varying = c("n_use", "d_met_dose", "observed", "relapse")
)

# Discretize dose changes in first 3 weeks
dat_d_met_dose[, `:=`(
  d_met_dose_1 = cut(
    d_met_dose_1, c(5, 40, 50, 60, max(d_met_dose_1, na.rm = T)), 
    include.lowest = T, right = F),
  d_met_dose_2 = cut(
    d_met_dose_2, c(-40, 0, 10, 20, max(d_met_dose_2, na.rm = T)),
    include.lowest = T, right = F),
  d_met_dose_3 = cut(
    d_met_dose_3, c(-50, 0, 10, 20, max(d_met_dose_3, na.rm = T)), 
    include.lowest = T, right = F)
)]

## Shift function for level number `a` ####
f <- function(a, data, A) {
  function(data, A) {
    A_levels <- levels(data[[A]])
    A <- as.numeric(data[[A]])
    A <- ifelse(A < a, a, A)
    factor(A, 1:length(A_levels), A_levels)
  }
}

# Combinations of thresholds for weeks 1-3
a <- expand.grid(c(0, 2:4), c(0, 2:4), c(0, 2:3))
# Limit to combinations where changes in week 2 == changes in week 3
a <- a[a[,2] == a[,3],]
names(a) <- c("a_1", "a_2", "a_3")
rownames(a) <- paste("a", a[,1], a[,2], a[,3], sep = "_")
a_list <- apply(a, 1, c, simplify = F)
a_levels_list <- apply(a, 1, function(x) {
  out <- gsub("\\[|,.*",
              "",
              c(levels(dat_d_met_dose$d_met_dose_1)[pmax(1, x[1])],
                levels(dat_d_met_dose$d_met_dose_2)[pmax(1, x[2])],
                levels(dat_d_met_dose$d_met_dose_3)[pmax(1, x[3])])
  )
  out <- ifelse(x == 0, "None", out)
  out
}, simplify = F)

## Followers ####
get_n_followers <- function(
    d,
    data = copy(dat_d_met_dose),
    A = paste0("d_met_dose_", 1:3)
) {
  followed_tab <- apply(
    (
      data[,A, with = F] == as.data.table(
        lapply(1:length(A), function(i) {
          d[[i]](data, A[i])
        }))
    ),
    1,
    function(x) {cumsum(x) == 1:length(A)})
  followed_tab <- t(followed_tab)
  followed_tab[is.na(followed_tab)] <- F
  
  intervened <- (
    data[,A, with = F] != as.data.table(
      lapply(1:length(A), function(i) {
        d[[i]](data, A[i])
      }))
  )
  intervened[is.na(intervened)] <- F
  
  data.table(
    Week = gsub(".*\\_", "", colnames(followed_tab)),
    Followed_Count = as.integer(colSums(followed_tab)),
    Followed_Proportion = colMeans(followed_tab),
    Intervened_Count = as.integer(colSums(t(apply(intervened, 1, cumsum)) > 0)),
    Intervened_Proportion = colMeans(t(apply(intervened, 1, cumsum)) > 0)
  )
}

# # Run lmtp ####
# results_d_met_dose <- lapply(a_list, function(a_vec = a_list[[1]]) {
#   out <- lmtp_tmle(
#     data = as.data.frame(dat_d_met_dose),
#     trt = paste0("d_met_dose_", 1:K),
#     outcome = paste0("relapse_", 1:K),
#     baseline = W_nodes,
#     time_vary = lapply(1:K, function(i) {paste0("n_use_", i)}),
#     cens = paste0("observed_", 1:K),
#     shift = function(data, a) {
#       if (a == "d_met_dose_1") {return(f(a_vec[1])(data, a))
#       } else if (a == "d_met_dose_2") {return(f(a_vec[2])(data, a))
#       } else if (a == "d_met_dose_3") {return(f(a_vec[3])(data, a))
#       } else {return(data[[a]])}
#     },
#     mtp = any(a_vec > 0),
#     outcome_type = "survival",
#     folds = 30,
#     learners_outcome = learners,
#     learners_trt = learners,
#     control = lmtp_control(.trim = 0.99)
#   )
#   return(out)
# })
# 
# saveRDS(results_d_met_dose, file = "docs/resources/results_week1-3.rds")

# Inspect and clean up results
results_d_met_dose <- readRDS(file = "docs/resources/results_week1-3.rds")
estimates_d_met_dose <- rbindlist(
  lapply(2:length(results_d_met_dose), function(i) {
    out <- data.table(
      Reference = "No intervention in all weeks",
      Regime = i,
      lmtp_contrast(
        results_d_met_dose[[i]], ref = results_d_met_dose[[1]])$estimates
    )
    if (i >= 9) {
      out <- rbind(
        out,
        data.table(
          Reference = "No intervention in weeks 2-3",
          Regime = i,
          lmtp_contrast(
            results_d_met_dose[[i]], ref = results_d_met_dose[[i - 8]])$estimates)
      )
    }
    return(out)
  }))
estimates_d_met_dose <- rbindlist(list(
  data.table(Regime = 1,
             Reference = "None",
             shift = results_d_met_dose[[1]]$estimate@x),
  estimates_d_met_dose),
  fill = T, use.names = T
)

a_tab <- as.data.table(do.call("rbind", a_levels_list))
names(a_tab) <- paste("Week", 1:3)
a_tab[, Regime := 1:.N]
save(a_tab, file = "docs/a_tab.rdata")

estimates_d_met_dose <- merge(
  a_tab,
  estimates_d_met_dose,
  by = "Regime",
  all = T)

estimates_d_met_dose[,.(
  Reference,
  Regime,
  Risk = sprintf("%.2f", 1 - shift),
  `RD` = ifelse(!is.na(estimate), sprintf("%.2f", - estimate), NA),
  `(95\\% CI)` = ifelse(
    !is.na(conf.high),
    paste0(
      "(",
      sprintf("%.2f", - conf.high),
      ", ",
      sprintf("%.2f", - conf.low),
      ")"
    ), 
    NA),
  ` ` = ifelse(
    (-conf.low) < 0,
    paste0("$\\cdot$"), 
    NA),
  point = - estimate,
  lb = - conf.high,
  ub = - conf.low
)] -> estimates_d_met_dose_tab
save(estimates_d_met_dose_tab, file = "docs/estimates_d_met_dose_tab.rdata")

rbindlist(lapply(a_list, function(a = a_list[[7]]) {
  data.table(
    `Week 1` = ifelse(a[1] < 1, "None", paste(a[1])),
    `Week 2` = ifelse(a[2] < 1, "None", paste(a[2])),
    `Week 3` = ifelse(a[3] < 1, "None", paste(a[3])),
    get_n_followers(
      d = list(f(a[1]), f(a[2]), f(a[3])),
      A = paste0("d_met_dose_", 1:3)
    )[3, paste0(c("Followed", "Intervened"), "_Count"), with = F]
  )
}), fill = T) -> thresholds_tab
thresholds_tab[,Regime:= 1:.N]
save(thresholds_tab, file = "docs/thresholds_tab.rdata")

# Density ratios
dr_d_met_dose <- rbindlist(
  lapply(1:length(results_d_met_dose), function(i) {
    ratios <- results_d_met_dose[[i]]$density_ratios[
      (dat_d_met_dose[,paste0("observed_", 1:K), with = F] == 1
      ) & cbind(
        dat_d_met_dose[,paste0("relapse_", 1:(K - 1)), with = F] == 0,
        T
      )
    ]
    ratios <- ratios[!is.na(ratios)]
    
    data.frame(ratios = ratios)
  }),
  idcol = "Regime")
save(dr_d_met_dose, file = "docs/dr_d_met_dose.rdata")


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Analysis: Number of dose changes per week ####
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Shape data for lmtp
dat_changes <- make_data(
  L = lapply(1:K, function(i) {
    c(paste0("n_use", "_", i),
      paste0("met_dose", "_", i))}),
  A = lapply(1:K, function(i) {
    c(paste0("n_dose_increases_binary1", "_", i),
      paste0("n_dose_increases_binary2", "_", i),
      paste0("n_dose_increases_binary3", "_", i),
      paste0("n_dose_increases_binary4", "_", i)
    )}),
  C = paste0("observed", "_", 1:K),
  Y = paste0("relapse", "_", 1:K),
  time_varying = c(
    "n_use",
    "met_dose",
    "n_dose_increases_binary1",
    "n_dose_increases_binary2",
    "n_dose_increases_binary3",
    "n_dose_increases_binary4",
    "observed", "relapse")
)

dat_responsive_changes <- make_data(
  L = lapply(1:K, function(i) {
    c(paste0("n_use", "_", i),
      paste0("met_dose", "_", i))}),
  A = lapply(1:K, function(i) {
    c(paste0("n_responsive_dose_increases_binary1", "_", i),
      paste0("n_responsive_dose_increases_binary2", "_", i),
      paste0("n_responsive_dose_increases_binary3", "_", i),
      paste0("n_responsive_dose_increases_binary4", "_", i)
    )}),
  C = paste0("observed", "_", 1:K),
  Y = paste0("relapse", "_", 1:K),
  time_varying = c(
    "n_use",
    "met_dose",
    "n_responsive_dose_increases_binary1",
    "n_responsive_dose_increases_binary2",
    "n_responsive_dose_increases_binary3",
    "n_responsive_dose_increases_binary4",
    "observed", "relapse")
)

# Proportion of times dose changes occur 1, 2, 3, 4 times or more
p_observed <- data.table(
  Week = 5:24,
  `1` = colMeans(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary1_", 5:24),
                with = F],
    na.rm = T) * 100,
  `2` = colMeans(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary2_", 5:24),
                with = F],
    na.rm = T) * 100,
  `3` = colMeans(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary3_", 5:24),
                with = F],
    na.rm = T) * 100,
  `4` = colMeans(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary4_", 5:24),
                with = F],
    na.rm = T) * 100
)
saveRDS(p_observed, file = "docs/resources/p_observed.rds")

n_observed <- data.table(
  Week = 5:24,
  `1` = colSums(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary1_", 5:24),
                with = F],
    na.rm = T),
  `2` = colSums(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary2_", 5:24),
                with = F],
    na.rm = T),
  `3` = colSums(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary3_", 5:24),
                with = F],
    na.rm = T),
  `4` = colSums(
    dat_changes[observed_4 == 1 & relapse_4 == 0,
                paste0("n_dose_increases_binary4_", 5:24),
                with = F],
    na.rm = T)
)
saveRDS(n_observed, file = "docs/resources/n_observed.rds")

# Idealized proportions
p_limits <- data.table(
  week = 5:24,
  n_dose_increases_binary1 = (\(x) {
    (x^2 - 35 * x + 500) / 1000
  })(5:24),
  n_dose_increases_binary2 = (\(x) {
    (0.5 * x^2 - 14 * x + 139) / 1000
  })(5:24),
  n_dose_increases_binary3 = (\(x) {
    (0.3 * x^2 - 7.5 * x + 60) / 1000
  })(5:24),
  n_dose_increases_binary4 = (\(x) {
    (0.05 * x^2 - 1 * x + 10) / 1000
  })(5:24)
)
save(p_limits, file = "docs/resources/p_limits.rdata")
melt(p_limits,
     id.vars = "week") %>%
  ggplot(aes(x = week, y = value, col = variable)) +
  geom_point() +
  mytheme +
  theme(legend.position = "bottom")

## Shift functions ####
d_stochastic <- function(delta = 1, limits = copy(p_limits)) {
  if (delta < 1) {warning("Use delta >= 1")}
  function(data, A_name) {
    k <- as.integer(gsub(".*_", "", A_name))
    A_root <- gsub("_[0-9]*$", "", A_name)
    if (k <= 12 & delta >= 1) {
      p_A <- limits[[A_root]][limits$week == k]
      return(rbinom(nrow(data), 1, (delta - 1 + p_A) / delta))
    } else {
      return(data[[A_name]])
    }
  }}

d_dynamic <- function(l, delta, ipsi = T) {function(data, A_name) {
  k <- as.integer(gsub(".*_", "", A_name))
  if (k <= 12) {
    L_root <- "n_use_"
    L <- as.numeric(data[[paste0(L_root, k)]])
    A <- data[[A_name]]
    if (ipsi) {
      return(ifelse(L >= l, ipsi(delta)(data, A_name), A))
    } else {
      return(ifelse(L >= l, 1, A))
    }
  } else {
    return(data[[A_name]])
  }
}}
# table(dat_changes$n_dose_increases_binary1_2)
# table(d_dynamic(2)(data = copy(dat_changes), A_name = "n_dose_increases_binary1_2"))

## Followers of deterministic intervention ####
followed_tab <- rbindlist(lapply(1:2, function(n_use) {
  nodes <- paste0("n_dose_increases_binary", n_use, "_", 5:K)
  
  contrasts_matrix <- apply(
    dat_changes[, nodes, with = F] == as.data.table(lapply(
      nodes, function(A) {
        d_dynamic(n_use, ipsi = F)(data = dat_changes, A)
      })),
    1,
    function(x) {cumsum(x) == 1:length(x)})
  
  n_followed <- rowSums(contrasts_matrix, na.rm = T)
  p_followed <- rowMeans(contrasts_matrix, na.rm = T)
  
  data.table(
    Intervention = "Dynamic",
    `Number of uses/week` = n_use,
    Week = as.integer(gsub(paste0(".*binary", n_use, "_"), "", names(n_followed))),
    `Followed (Count)` = n_followed,
    `Followed (%)` = p_followed * 100
  )
}))
saveRDS(followed_tab, file = "docs/followed_tab_dose_increases.rds")

rbindlist(list(
  data.table(merge(melt(
    p_observed[,1:3, with = F],
    id.vars = "Week",
    variable.name = "Number of uses/week", 
    value.name = "Followed (%)"),
    melt(
      n_observed[,1:3, with = F],
      id.vars = "Week",
      variable.name = "Number of uses/week", 
      value.name = "Followed (Count)"),
    by = c("Week", "Number of uses/week")
  ), Intervention = "Static"),
  followed_tab
), use.names = T) %>% melt(
  id.vars = c("Week", "Number of uses/week", "Intervention"),
  measure.vars = c(
    "Followed (Count)", "Followed (%)")) %>%
  ggplot(aes(x = Week, y = value, color = factor(`Number of uses/week`))) +
  geom_step() +
  facet_grid(variable ~ Intervention, scales = "free") +
  mytheme +
  theme(axis.title.y = element_blank(),
        legend.position = "bottom",
        legend.title = element_blank())

# Run lmtp ####
results_ref <- lapply(
  1:2,
  function(changes = 2) {
    lmtp_tmle(
      data = as.data.frame(dat_changes[observed_4 == 1 & relapse_4 == 0]),
      time_vary = lapply(5:K, function(i) {
        c(paste0("n_use", "_", i),
          paste0("met_dose", "_", i))}),
      trt = paste0("n_dose_increases_binary", changes, "_", 5:K),
      cens = paste0("observed", "_", 5:K),
      outcome = paste0("relapse", "_", 5:K),
      baseline = c(
        W_nodes,
        paste0("n_use_", 1:4),
        paste0("met_dose_", 1:4)),
      shift = NULL,
      mtp = F,
      outcome_type = "survival",
      folds = 30,
      learners_outcome = learners,
      learners_trt = learners,
      control = lmtp_control(.trim = 0.99)
    )
  })
saveRDS(results_ref, file = "docs/resources/results_ref.rds")

results_responsive_ref <- lapply(
  1:2,
  function(changes) {
    lmtp_tmle(
      data = as.data.frame(dat_responsive_changes[observed_4 == 1 & relapse_4 == 0]),
      time_vary = lapply(5:K, function(i) {
        c(paste0("n_use", "_", i),
          paste0("met_dose", "_", i))}),
      trt = paste0("n_responsive_dose_increases_binary", changes, "_", 5:K),
      cens = paste0("observed", "_", 5:K),
      outcome = paste0("relapse", "_", 5:K),
      baseline = c(
        W_nodes,
        paste0("n_use_", 1:4),
        paste0("met_dose_", 1:4)),
      shift = NULL,
      mtp = F,
      outcome_type = "survival",
      folds = 30,
      learners_outcome = learners,
      learners_trt = learners,
      control = lmtp_control(.trim = 0.99)
    )
  })
saveRDS(results_responsive_ref, file = "docs/resources/results_responsive_ref.rds")

results_stochastic_ref <- lapply(
  1:2,
  function(changes) {
    lmtp_tmle(
      data = as.data.frame(dat_changes[observed_4 == 1 & relapse_4 == 0]),
      time_vary = lapply(5:K, function(i) {
        c(paste0("n_use", "_", i),
          paste0("met_dose", "_", i))}),
      trt = paste0("n_dose_increases_binary", changes, "_", 5:K),
      cens = paste0("observed", "_", 5:K),
      outcome = paste0("relapse", "_", 5:K),
      baseline = c(
        W_nodes,
        paste0("n_use_", 1:4),
        paste0("met_dose_", 1:4)),
      shift = d_stochastic(delta = 1),
      mtp = T,
      outcome_type = "survival",
      folds = 30,
      learners_outcome = learners,
      learners_trt = learners,
      control = lmtp_control(.trim = 0.99)
    )
  })
saveRDS(results_stochastic_ref,
        file = "docs/resources/results_stochastic_ref.rds")

results_stochastic <- lapply(
  1:2,
  function(changes) {
    lmtp_tmle(
      data = as.data.frame(dat_changes[observed_4 == 1 & relapse_4 == 0]),
      time_vary = lapply(5:K, function(i) {
        c(paste0("n_use", "_", i),
          paste0("met_dose", "_", i))}),
      trt = paste0("n_dose_increases_binary", changes, "_", 5:K),
      cens = paste0("observed", "_", 5:K),
      outcome = paste0("relapse", "_", 5:K),
      baseline = c(
        W_nodes,
        paste0("n_use_", 1:4),
        paste0("met_dose_", 1:4)),
      shift = d_stochastic(delta = 2),
      mtp = T,
      outcome_type = "survival",
      folds = 30,
      learners_outcome = learners,
      learners_trt = learners,
      control = lmtp_control(.trim = 0.99)
    )
  })
saveRDS(results_stochastic, file = "docs/resources/results_stochastic.rds")

results_ipsi <- lapply(
  1:2,
  function(changes) {
    lmtp_tmle(
      data = as.data.frame(dat_changes[observed_4 == 1 & relapse_4 == 0]),
      time_vary = lapply(5:K, function(i) {
        c(paste0("n_use", "_", i),
          paste0("met_dose", "_", i))}),
      trt = paste0("n_dose_increases_binary", changes, "_", 5:K),
      cens = paste0("observed", "_", 5:K),
      outcome = paste0("relapse", "_", 5:K),
      baseline = c(
        W_nodes,
        paste0("n_use_", 1:4),
        paste0("met_dose_", 1:4)),
      shift = function(data, A_name) {
        k <- as.integer(gsub(".*_", "", A_name))
        if (k <= 12) {
          ipsi(2)(data, A_name)
        } else {
          return(data[[A_name]])
        }
      },
      mtp = T,
      outcome_type = "survival",
      folds = 30,
      learners_outcome = learners,
      learners_trt = learners,
      control = lmtp_control(.trim = 0.99)
    )
  })
saveRDS(results_ipsi, file = "docs/resources/results_ipsi.rds")

results_dynamic_ipsi <- lapply(
  1:2,
  function(changes) {
    lmtp_tmle(
      data = as.data.frame(dat_responsive_changes[observed_4 == 1 & relapse_4 == 0]),
      time_vary = lapply(5:K, function(i) {
        c(paste0("n_use", "_", i),
          paste0("met_dose", "_", i))}),
      trt = paste0("n_responsive_dose_increases_binary", changes, "_", 5:K),
      cens = paste0("observed", "_", 5:K),
      outcome = paste0("relapse", "_", 5:K),
      baseline = c(
        W_nodes,
        paste0("n_use_", 1:4),
        paste0("met_dose_", 1:4)),
      shift = d_dynamic(changes, delta = 2),
      mtp = T,
      outcome_type = "survival",
      folds = 30,
      learners_outcome = learners,
      learners_trt = learners,
      control = lmtp_control(.trim = 0.99)
    )
  })
saveRDS(results_dynamic_ipsi, file = "docs/resources/results_dynamic_ipsi.rds")

results_dynamic_stochastic <- lapply(
  1:2,
  function(changes) {
    lmtp_tmle(
      data = as.data.frame(dat_responsive_changes[observed_4 == 1 & relapse_4 == 0]),
      time_vary = lapply(5:K, function(i) {
        c(paste0("n_use", "_", i),
          paste0("met_dose", "_", i))}),
      trt = paste0("n_responsive_dose_increases_binary", changes, "_", 5:K),
      cens = paste0("observed", "_", 5:K),
      outcome = paste0("relapse", "_", 5:K),
      baseline = c(
        W_nodes,
        paste0("n_use_", 1:4),
        paste0("met_dose_", 1:4)),
      shift = d_dynamic(changes, delta = 2, ipsi = F),
      mtp = T,
      outcome_type = "survival",
      folds = 30,
      learners_outcome = learners,
      learners_trt = learners,
      control = lmtp_control(.trim = 0.99)
    )
  })
saveRDS(results_dynamic_stochastic,
        file = "docs/resources/results_dynamic_stochastic.rds")

## Density ratios #####
results_ref <- readRDS(file = "docs/resources/results_ref.rds")
results_responsive_ref <- readRDS(file = "docs/resources/results_responsive_ref.rds")
results_stochastic_ref <- readRDS(file = "docs/resources/results_stochastic_ref.rds")
results_stochastic <- readRDS(file = "docs/resources/results_stochastic.rds")
results_ipsi <- readRDS(file = "docs/resources/results_ipsi.rds")
results_dynamic_ipsi <- readRDS(file = "docs/resources/results_dynamic_ipsi.rds")
results_dynamic_stochastic <- readRDS(
  file = "docs/resources/results_dynamic_stochastic.rds")

at_risk <- (
  (dat_changes[observed_4 == 1 & relapse_4 == 0][
    , paste0("observed_", 5:K), with = F] == 1
  ) & cbind(
    dat_changes[observed_4 == 1 & relapse_4 == 0][
      , paste0("relapse_", 5:(K - 1)), with = F] == 0,
    T)
)
at_risk[is.na(at_risk)] <- F

dr_dose_increases <- rbindlist(
  lapply(1:2, function(i) {
    rbindlist(list(
      # data.table(
      #   Intervention = "Natural",
      #   `Density ratio` = c(results_ref[[i]]$density_ratios[at_risk])
      # ),
      # data.table(
      #   Intervention = "Stochastic (reference)",
      #   `Density ratio` = c(results_stochastic_ref[[i]]$density_ratios[at_risk])
      # ),
      # data.table(
      #   Intervention = "Dynamic (reference)",
      #   `Density ratio` = c(results_stochastic_ref[[i]]$density_ratios[at_risk])
      # ),
      data.table(
        Intervention = "Stochastic",
        `Density ratio` = c(results_stochastic[[i]]$density_ratios[at_risk])
      ),
      data.table(
        Intervention = "IPSI",
        `Density ratio` = c(results_ipsi[[i]]$density_ratios[at_risk])
      ),
      data.table(
        Intervention = "Dynamic IPSI",
        `Density ratio` = c(results_dynamic_ipsi[[i]]$density_ratios[at_risk])
      ),
      data.table(
        Intervention = "Dynamic stochastic",
        `Density ratio` = c(
          results_dynamic_stochastic[[i]]$density_ratios[at_risk])
      )
    )
    )}
  ),
  idcol = "Increases")

dr_dose_increases[,`:=`(
  Increases = factor(Increases, 1:2, 1:2),
  Intervention = factor(Intervention, unique(Intervention))
)]
saveRDS(dr_dose_increases, file = "docs/dr_dose_increases.rds")

dr_dose_increases %>%
  ggplot(aes(x = `Density ratio`)) +
  geom_histogram(bins = 30) +
  facet_grid(Intervention ~ Increases, scales = "free") +
  labs(x = "Density ratio", y = "Count") +
  mytheme

# Propensity scores with SL ####
dat_changes[observed_4 == 1 & relapse_4 == 0]
L_names <- lapply(5:K, function(i) {
  c(paste0("n_use", "_", i),
    paste0("met_dose", "_", i))})
A_names <- paste0("n_responsive_dose_increases_binary", changes, "_", 5:K)
C_names <- paste0("observed", "_", 5:K)
Y_names <- paste0("relapse", "_", 5:K)
W_names <- c(
  W_nodes,
  paste0("n_use_", 1:4),
  paste0("met_dose_", 1:4))

task <- sl3_Task$new(
  data = cpp,
  covariates = covars,
  outcome = "haz"
)

# set up screeners and learners via built-in functions and pipelines
slscreener <- Lrnr_pkg_SuperLearner_screener$new("screen.glmnet")
glm_learner <- Lrnr_glm$new()
screen_and_glm <- Pipeline$new(slscreener, glm_learner)
SL.glmnet_learner <- Lrnr_pkg_SuperLearner$new(SL_wrapper = "SL.glmnet")

# stack learners into a model (including screeners and pipelines)
learner_stack <- Stack$new(SL.glmnet_learner, glm_learner, screen_and_glm)
stack_fit <- learner_stack$train(task)
preds <- stack_fit$predict()
head(preds)