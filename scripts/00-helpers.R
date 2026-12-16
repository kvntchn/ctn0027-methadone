# Make weekly long
make_long <- function(
    suffix = "use_this_week",
    value_name = "met_dose",
    dat = copy(weekly_data), 
    var_name = "week") {
  out <- melt(
    dat,
    id.vars = "who",
    measure.vars = paste0("wk", 1:24, ".", suffix),
    variable.name = var_name,
    value.name = value_name)
  out[,`:=`(
    week = as.numeric(
      gsub("^wk|\\..*", 
           "",
           week)
    )
  )]
  if (length(unique(out$who)) != nrow(dat)) {
    message("Check N")
  }
  return(out)
}

# Make analytic (wide) data
make_data <- function(
    data = copy(data_long),
    W = W_nodes,
    L,
    A,
    C,
    Y,
    time_varying) {
  
  out <- data[week == 1, c("who", W), with = F][
    dcast(data,
          who ~ week,
          value.var = time_varying),
    on = .(who)][,c(
      "who", W,
      c(rbind(
        do.call("cbind", L),
        do.call(ifelse(length(A) == 1, "rbind", "cbind"), A), 
        C, Y))
    ), with = F]
  
  out[complete.cases(out[, W, with = F])]
}

# Plot dose trajectory
plot_dose_trajectory <- function(
    id,
    daily = copy(daily_data),
    weekly = copy(weekly_data_long),
    alpha_weekly = 1,
    plot_daily = T,
    plot_smoothed = T,
    plot_weekly = T,
    plot_escalation = F,
    plot_stable = F,
    plot_reduction = F,
    plot_missed = T,
    plot_use_today = T,
    plot_new_cycle = T,
    no_rug = F) {
  
  col_levels <- c(
    "Daily", "Smoothed", "Weekly",
    "Escalation", "Stable", "Reduction",
    "Missed", "New cycle", "Use")
  
  color_scale <- scale_color_manual(
    breaks = col_levels,
    values = c(
      "Daily" = "salmon",
      "Smoothed" = "grey",
      "Weekly" = "dodgerblue",
      "Escalation" = "forestgreen",
      "Stable" = "grey",
      "Reduction" = "chocolate2",
      "Missed" = "purple",
      "New cycle" = "black",
      "Use" = "pink")
  ) 
  
  p1 <- ggplot(
    daily[who %in% id,],
    aes(x = day_of_intervention, y = met_dose, group = who))
  if (plot_daily) {
    p1 <- p1 +
      geom_line(
        aes(col = factor("Daily", col_levels)),
        lty = 1,
        alpha = 0.6)
  }
  if (plot_smoothed) {
    p1 <- p1 +
      geom_line(
        aes(
          y = smoothed_met_dose, 
          col = factor("Smoothed", col_levels)),
        lty = 2)
  }
  if (plot_weekly) {
    p1 <- p1 +
      geom_line(
        data = weekly[who %in% id],
        aes(col = factor("Weekly", col_levels)),
        alpha = alpha_weekly
      )
  }
  
  p1 <- p1 + labs(color = "Line")
  
  if (length(id) <= 1 & !no_rug)  {
    
    # Add new color scale
    p1 <- p1 + new_scale_color()
    
    if (plot_escalation) {
      p1 <- p1 +
        geom_rug(
          data = \(dt) dt[escalation == T], 
          aes(
            y = NULL,
            col = factor("Escalation", col_levels)), 
          alpha = 0.8)
    }
    if (plot_stable) {
      p1 <- p1 +
        geom_rug(
          data = \(dt) dt[stable == T],
          aes(
            y = NULL,
            col = factor("Stable", col_levels)), 
          alpha = 0.2)}
    if (plot_reduction) {
      p1 <- p1 +
        geom_rug(
          data = \(dt) dt[reduction == T],
          aes(
            y = NULL, 
            col = factor("Reduction", col_levels)), 
          alpha = 0.7)
    }
    if (plot_missed) {
      p1 <- p1 +
        geom_rug(
          data = \(dt) dt[acute_reduction == T], 
          aes(
            y = NULL, 
            col = factor("Missed", col_levels)))
    }
    if (plot_new_cycle) {
      p1 <- p1 +
        geom_rug(
          data = \(dt) dt[new_cycle == T], 
          aes(
            y = NULL, 
            col = factor("New cycle", col_levels)))
    }
    
    p1 <- p1 + labs(color = "Rug")
    
    if (plot_use_today & 
        sum(daily[who %in% id, use_today]) > 0) {
      p1 <- p1 + new_scale_color() +
        geom_vline(
          data = \(dt) dt[use_today == T], 
          aes(
            xintercept = day_of_intervention,
            col = factor("Use", col_levels)), 
          alpha = 0.2) +
        labs(color = "Vertical")
    }
  }
  
  return(
    p1 +
      theme_bw() +
      theme(
        legend.position = "right") +
      scale_x_continuous(minor_breaks = seq(0, 7 * 200, 7),
                         breaks = seq(0, 7 * 200, 7 * 4)) +
      color_scale +
      labs(y = "Methadone dose (mg)",
           x = "Day")
  )
}