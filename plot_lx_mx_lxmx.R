# Standalone plot: age-specific survival (lx), fecundity (mx), and lxmx
# Reads the life-table CSV produced by two-sexlifetable.r.
# Does not edit or rerun the main analysis script.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

input_file <- "Tuta_absoluta_Results_revised_life_table.csv"
output_file <- "Tuta_absoluta_Results_revised_lx_mx_lxmx.png"

if (!file.exists(input_file)) {
  stop(
    "Could not find ", input_file, ". Run two-sexlifetable.r first, ",
    "or set input_file to the full path of the exported life-table CSV."
  )
}

life_table <- read.csv(input_file, check.names = FALSE, stringsAsFactors = FALSE)

required_cols <- c("Age", "lx", "mx", "lxmx", "Strain")
missing_cols <- setdiff(required_cols, names(life_table))
if (length(missing_cols) > 0) {
  stop("Missing columns in life-table CSV: ", paste(missing_cols, collapse = ", "))
}

genotype_order <- c("JDR1-Sus", "GVT-Aba", "F1", "F1'")
observed <- unique(life_table$Strain)
genotype_order <- c(
  genotype_order[genotype_order %in% observed],
  setdiff(observed, genotype_order)
)

life_table <- life_table |>
  mutate(
    Strain = factor(Strain, levels = genotype_order),
    Age = as.numeric(Age),
    lx = as.numeric(lx),
    mx = as.numeric(mx),
    lxmx = as.numeric(lxmx)
  ) |>
  filter(is.finite(Age), is.finite(lx), is.finite(mx), is.finite(lxmx))

# Use one common linear transformation in all panels so genotypes remain
# directly comparable and the right-hand axis is mathematically consistent.
right_max <- max(c(life_table$mx, life_table$lxmx), na.rm = TRUE)
if (!is.finite(right_max) || right_max <= 0) {
  stop("mx and lxmx do not contain positive finite values.")
}
left_max <- 1
scale_factor <- left_max / right_max

plot_data <- life_table |>
  select(Age, Strain, lx, mx, lxmx) |>
  pivot_longer(
    cols = c(lx, mx, lxmx),
    names_to = "Parameter",
    values_to = "Value"
  ) |>
  mutate(
    PlotValue = ifelse(Parameter == "lx", Value, Value * scale_factor),
    Parameter = factor(Parameter, levels = c("lx", "mx", "lxmx"))
  )

plots <- lapply(genotype_order, function(genotype) {
  panel_data <- plot_data |>
    filter(as.character(Strain) == genotype)

  ggplot(
    panel_data,
    aes(x = Age, y = PlotValue, color = Parameter, group = Parameter)
  ) +
    geom_line(linewidth = 0.65, na.rm = TRUE) +
    geom_point(size = 1.25, na.rm = TRUE) +
    labs(
      title = genotype,
      x = "Age (days)",
      y = expression(paste("Age-specific survival (", l[x], ")")),
      color = NULL
    ) +
    scale_color_manual(
      values = c(lx = "#202020", mx = "#2468D8", lxmx = "#D62728"),
      breaks = c("lx", "mx", "lxmx"),
      labels = list(expression(l[x]), expression(m[x]), expression(l[x] * m[x])),
      drop = FALSE
    ) +
    scale_x_continuous(
      breaks = scales::breaks_pretty(n = 6),
      expand = expansion(mult = c(0.015, 0.04))
    ) +
    scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2),
      expand = expansion(mult = c(0, 0.02)),
      sec.axis = sec_axis(
        ~ . / scale_factor,
        name = expression(paste("Fecundity (", m[x], ") / contribution (", l[x], m[x], ")")),
        breaks = scales::breaks_pretty(n = 5)
      )
    ) +
    guides(
      color = guide_legend(
        override.aes = list(linewidth = 0.8, size = 2)
      )
    ) +
    theme_classic(base_size = 10) +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 12, face = "bold", color = "black"),
      axis.title.y.left = element_text(angle = 90),
      axis.title.y.right = element_text(angle = 90),
      axis.text = element_text(size = 10, face = "bold", color = "black"),
      legend.position = "right",
      legend.text = element_text(size = 9, color = "black"),
      legend.key.width = grid::unit(0.55, "cm"),
      plot.margin = margin(8, 10, 8, 8)
    )
})

# Draw four independent ggplots in a 2 x 2 layout. Each one retains its
# own x/y axis labels and its own legend while sharing the same scales.
grDevices::png(
  filename = output_file,
  width = 16,
  height = 9.12,
  units = "in",
  res = 400,
  bg = "white"
)
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow = 2, ncol = 2)))
for (i in seq_along(plots)) {
  row <- if (i <= 2) 1 else 2
  col <- if (i %% 2 == 1) 1 else 2
  print(
    plots[[i]],
    vp = grid::viewport(layout.pos.row = row, layout.pos.col = col)
  )
}
grDevices::dev.off()
message("Figure saved to: ", normalizePath(output_file, winslash = "/", mustWork = TRUE))
