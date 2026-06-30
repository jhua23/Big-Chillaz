gg_sem <- function(fit, digits = 2) {
  
  paths <- standardizedSolution(fit) |>
    dplyr::filter(op %in% c("~", "~~")) |>
    dplyr::filter(lhs != rhs) |> 
    filter(pvalue < 0.05)
  
  # two-row layout
  layout_df <- tibble::tibble(
    node = c(
      "High_var", "NaCl", "day_since_start",
      "mean_mass", "ending_density",
      "periphyton_mass_mg", "Chl_ug.l"
    ),
    x = c(
      1, 2, 3,
      0.5, 1.5, 2.5, 3.5
    ),
    y = c(
      2, 2, 2,
      1, 1, 1, 1
    )
  )
  
  edge_df <- paths |>
    dplyr::left_join(layout_df, by = c("rhs" = "node")) |>
    dplyr::rename(x = x, y = y) |>
    dplyr::left_join(layout_df |> dplyr::rename(xend = x, yend = y), by = c("lhs" = "node")) 
    
  
  edge_df <- edge_df |>
    dplyr::mutate(
      xm = (x + xend) / 2,
      ym = (y + yend) / 2,
      label = round(est.std, digits)
    )
  edge_df <- edge_df |>
    dplyr::mutate(
      xm = (x + xend) / 2,
      ym = (y + yend) / 2,
      label = round(est.std, digits),
      sign = est.std
    )
  
  # Straight vs curves
  bottom_edge <- edge_df |> 
    filter(row_number() %in% c(7,8))
  
  edge_straight <- edge_df |>
    filter(!row_number() %in% c(7,8))
  
  # Plot!
  ggplot() +
    # straight edges (everything except bottom one)
    geom_segment(
      data = dplyr::filter(edge_straight, op == "~"),
      aes(x = x, y = y, xend = xend, yend = yend, color = sign),
      arrow = arrow(length = unit(0.18, "cm")),
      linewidth = 0.8
    ) +
    
    # curved bottom edge
    geom_curve(
      data = bottom_edge,
      aes(x = x, y = y, xend = xend, yend = yend, color = sign),
      curvature = 0.2,   # positive bends downward; try -0.2 to -0.6
      arrow = arrow(length = unit(0.18, "cm")),
      linewidth = 0.9
    ) +
    scale_color_gradient2(
      low = "#3D8BBF",   # blue (negative)
      mid = "grey85",
      high = "#C13639",  # red (positive)
      midpoint = 0
    ) +
    
    # coefficients
    # geom_label(
    #   data = edge_df,
    #   aes(x = xm, y = ym, label = label),
    #   fill = "white",
    #   size = 3
    # ) +
    ggrepel::geom_label_repel(
      data = edge_straight,
      aes(x = xm, y = ym, label = label,color = sign),
      size = 2, 
      box.padding = 0.1,
      point.padding = 0.2,
      segment.color = "grey60",
      max.overlaps = Inf
    ) +
    # ggrepel::geom_label_repel(
    #   data = bottom_edge,
    #   aes(x = xm-0.2, y = ym-0.3, label = label,color = sign),
    #   size = 2, 
    #   box.padding = 0.2,
    #   point.padding = 0.2,
    #   segment.color = "grey60",
    #   max.overlaps = Inf
    # ) +
    geom_label(
      data = bottom_edge,
      aes(x = xm-0.2, y = ym-0.25, label = label, color = sign),
      fill = "white",
      size = 2
    ) +
    # nodes
    geom_label(
      data = layout_df,
      aes(x = x, y = y, label = node),
      fontface = "bold",
      size = 2.5,
      fill = "white",
      label.padding = unit(0.2, "lines")
    ) +
    
    xlim(0, 4) +
    ylim(0.5, 2.5) +
    theme_void(base_size = 9)
}

p.sem = gg_sem(fit) +
  theme(legend.position = 'none')

plot_grid(
  top,
  p.sem,
  ncol = 1,
  labels = c("", "(e)"),
  rel_heights = c(4,1),
  label_size = 8
)

ggsave('figures/Fig3_littlechillaz_SD.png', width = 6.5, height = 7, dpi = 500,
       bg = 'white')
