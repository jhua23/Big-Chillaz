# Plot a fitted lavaan SEM as a two-row path diagram.
# Only significant (p < 0.05) regression paths are drawn. Each path is labelled
# with its standardized coefficient ± the half-width of its 95% CI.
# All paths are solid (dashes conventionally imply non-significance). Sign is
# encoded by colour with a large lightness gap (dark red = positive, light
# blue = negative) so it survives grayscale, plus the sign in each label.
gg_sem <- function(fit, digits = 2) {
  
  paths <- standardizedSolution(fit, ci = TRUE, level = 0.95) |>
    dplyr::filter(op == "~") |>
    dplyr::filter(pvalue < 0.05)
  
  # two-row layout
  layout_df <- tibble::tibble(
    node = c(
      "High_var", "NaCl", "day_since_start",
      "mean_mass_mg", "ending_density",
      "periphyton_mass_mg", "Chl_ug.l"
    ),
    node_label = c(
      "Temp Var.", "Salinity", "Time",
      "Mass", "Survival",
      "Periphyton", "Chl-a"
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
    dplyr::left_join(layout_df |> dplyr::rename(xend = x, yend = y),
                     by = c("lhs" = "node"))
  
  # Position of each coefficient label along its path (fraction from the
  # predictor end), keyed by the lavaan parameter labels in SEM_Analysis.R.
  # Chosen by hand so labels don't overlap; unknown paths default to midpoint.
  pos <- c(a1 = .54, a3 = .785,
           b1 = .40, b2 = .285, b3 = .60,
           c2 = .46, c4 = .34,
           d2 = .685, d3 = .43)
  
  fmt <- paste0("%.", digits, "f \u00b1 %.", digits, "f")
  
  edge_straight <- edge_df |>
    dplyr::mutate(
      f = dplyr::coalesce(unname(pos[label]), 0.5),
      xm = x + f * (xend - x),
      ym = y + f * (yend - y),
      
      # Shorten paths so arrowheads aren't hidden under the node boxes
      trim = dplyr::if_else(y == yend, .27, .05),
      xend = xend - trim * (xend - x),
      yend = yend - trim * (yend - y),
      
      # Standardized estimate ± 95% CI half-width
      ci_half = (ci.upper - ci.lower) / 2,
      coef_label = sprintf(fmt, est.std, ci_half),
      positive = est.std > 0
    )
  
  ggplot() +
    geom_segment(
      data = edge_straight,
      aes(x = x, y = y, xend = xend, yend = yend,
          color = positive),
      arrow = arrow(length = unit(.18, "cm"), type = "closed"),
      linewidth = .8
    ) +
    scale_color_manual(values = c("TRUE" = "#7F2704", "FALSE" = "#6BAED6")) +
    
    # coefficients ± 95% CI
    geom_label(
      data = edge_straight,
      aes(x = xm, y = ym, label = coef_label),
      fill = "white",
      size = 2.25,
      label.padding = unit(.12, "lines"),
      linewidth = .2
    ) +
    
    # nodes
    geom_label(
      data = layout_df,
      aes(x = x, y = y, label = node_label),
      fontface = "bold",
      size = 2.5,
      fill = "white",
      label.padding = unit(.2, "lines")
    ) +
    
    coord_cartesian(xlim = c(.14, 3.86), ylim = c(.76, 2.20), expand = FALSE) +
    theme_void(base_size = 9) +
    theme(legend.position = "none")
}
