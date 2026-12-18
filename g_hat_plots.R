library(ggplot2)

prep_state_density <- function(rdata_file, state_code) {
  env <- new.env()
  load(file.path("data", rdata_file), envir = env)
  plots_p70 <- env$plots_p70
  
  changes <- plots_p70$VOLCFNET_plot_change[
    plots_p70$PLOT_STATUS_CD == 1 & !is.na(plots_p70$VOLCFNET_plot_change)
  ]
  
  m_val   <- mean(changes)
  med_val <- median(changes)
  n_obs   <- length(changes)
  
  list(
    empirical = data.frame(state = state_code, change = changes),
    summary   = data.frame(
      state     = state_code,
      emp_mean  = m_val,
      emp_med   = med_val,
      n_obs     = n_obs,
      mean_sign = ifelse(m_val < 0, "Negative", "Positive"),
      med_sign  = ifelse(med_val < 0, "Negative", "Positive"),
      mean_txt  = sprintf("Mean: %+.1f", m_val),
      med_txt   = sprintf("Median: %+.1f", med_val)
    )
  )
}

me_dat <- prep_state_density("plots_p70_me.Rdata", "ME")
al_dat <- prep_state_density("plots_p70_al.Rdata", "AL")
mt_dat <- prep_state_density("plots_p70_mt.Rdata", "MT")

emp_df <- rbind(me_dat$empirical, al_dat$empirical, mt_dat$empirical)
sum_df <- rbind(me_dat$summary, al_dat$summary, mt_dat$summary)

state_levels <- c("ME", "AL", "MT")
emp_df$state <- factor(emp_df$state, levels = state_levels)
sum_df$state <- factor(sum_df$state, levels = state_levels)

# Format facet labels to include sample size (n) directly below each state header
base_titles <- c("ME" = "ME (5 yr)", "AL" = "AL (7 yr)", "MT" = "MT (10 yr)")
state_labels <- setNames(
  sprintf("%s\n(n = %s)", base_titles[sum_df$state], format(sum_df$n_obs, big.mark = ",")),
  sum_df$state
)

p <- ggplot() +
  # Subtle shading for negative volume change region
  annotate(
    "rect",
    xmin = -Inf, xmax = 0, ymin = -Inf, ymax = Inf,
    fill = "gray92", alpha = 0.5
  ) +
  # Zero reference line
  geom_vline(xintercept = 0, linetype = "dotted", color = "gray35", linewidth = 0.6) +
  # Empirical density curve
  geom_density(
    data = emp_df,
    aes(x = change, linetype = "Empirical"),
    color = "black",
    linewidth = 0.75
  ) +
  # Sign-coded empirical mean lines mapped to a single "Mean" linetype
  geom_vline(
    data = sum_df,
    aes(xintercept = emp_mean, color = mean_sign, linetype = "Mean"),
    linewidth = 0.85
  ) +
  # Mean label anchored cleanly to top-left corner of each panel
  geom_text(
    data = sum_df,
    aes(x = -Inf, y = Inf, label = mean_txt, color = mean_sign),
    hjust = -0.10,
    vjust = 1.6,
    size = 3.2,
    fontface = "bold",
    show.legend = FALSE
  ) +
  # Median label stacked directly below Mean with matching sign color
  geom_text(
    data = sum_df,
    aes(x = -Inf, y = Inf, label = med_txt, color = med_sign),
    hjust = -0.08,
    vjust = 3.1,
    size = 3.2,
    fontface = "bold",
    show.legend = FALSE
  ) +
  facet_wrap(
    ~ state,
    nrow = 1,
    scales = "free_x",
    labeller = as_labeller(state_labels)
  ) +
  # Keep sign colors in the panels while hiding the color legend
  scale_color_manual(
    values = c(
      "Positive" = "#0072B2",
      "Negative" = "#D55E00"
    ),
    guide = "none"
  ) +
  # Single legend driven by linetype, with legend colors overridden to black and gray
  scale_linetype_manual(
    name = NULL,
    breaks = c("Empirical", "Mean"),
    values = c(
      "Empirical" = "solid",
      "Mean"      = "dashed"
    )
  ) +
  guides(
    linetype = guide_legend(
      override.aes = list(color = c("black", "gray45"))
    )
  ) +
  scale_x_continuous(expand = expansion(mult = c(0.08, 0.05))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.18))) +
  labs(
    x = "Annualized Plot-Level Net Volume Change",
    y = "Density"
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = "gray95")
  )

print(p)

ggsave(
  filename = "images/volume_change_densities.png",
  plot = p,
  width = 10,
  height = 4,
  dpi = 640
)

