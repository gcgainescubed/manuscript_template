plot_manuscript_fig <- function(all_states, baseline_dots, panel_colors, legend_title, legend_labels = NULL, out_file) {
  
  state_labels <- c(
    "ME" = "ME (5 yr)",
    "AL" = "AL (7 yr)",
    "MT" = "MT (10 yr)"
  )
  
  # Place "Realized Total Estimate" LAST in the color palette and legend
  full_colors <- c(panel_colors, "Realized Total Estimate" = "#000000")
  full_labels <- if (is.null(legend_labels)) {
    names(full_colors)
  } else {
    c(legend_labels, "Realized Total Estimate" = "Realized Total Estimate")
  }
  
  # Keep simulation points semi-transparent (0.6) and the baseline dot solid (1)
  alpha_vals <- c(rep(0.6, length(panel_colors)), 1)
  
  p <- ggplot(all_states, aes(x = pct_change, y = se_pct)) +
    geom_point(aes(color = group_fac), alpha = 0.6, size = 2.5, stroke = 0) +
    geom_point(
      data = baseline_dots, 
      aes(x = pct_change, y = se_pct, color = "Realized Total Estimate"), 
      fill = "#000000",
      size = 3,
      shape = 21,
      stroke = 0.8,
      inherit.aes = FALSE
    ) +
    facet_wrap(~ state_fac, nrow = 1, labeller = as_labeller(state_labels)) +
    labs(
      x = "Deviation of Simulated Total Estimate from Realized Total Estimate (%)", 
      y = "Standard Error (% of Total Estimate)",
      color = legend_title
    ) +
    scale_color_manual(
      values = full_colors,
      breaks = names(full_colors),
      labels = full_labels
    ) +
    guides(color = guide_legend(override.aes = list(
      alpha = alpha_vals,
      size = c(rep(2.5, length(panel_colors)), 3),
      shape = c(rep(16, length(panel_colors)), 21),
      fill = c(rep(NA, length(panel_colors)), "#000000")
    ))) +
    theme_minimal(base_size = 12, base_family = "sans") +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#f0f0f0", linewidth = 0.5),
      strip.background = element_rect(fill = "#f8f9fa", color = NA),
      strip.text = element_text(face = "bold", size = 11, color = "#212529", margin = margin(6, 6, 6, 6)),
      panel.spacing = unit(1.2, "lines"),
      axis.title.x = element_text(margin = margin(t = 10), color = "#495057", face = "bold", size = 10),
      axis.title.y = element_text(margin = margin(r = 10), color = "#495057", face = "bold", size = 10),
      axis.text = element_text(color = "#6c757d", size = 9),
      legend.position = "top",
      legend.justification = "left",
      legend.margin = margin(b = 5),
      legend.title = element_text(face = "bold", size = 10, color = "#495057"),
      legend.text = element_text(size = 10, color = "#495057")
    )
  
  png(file.path("images", out_file), width = 10, height = 4, res = 640, units = "in")
  print(p)
  dev.off()
}