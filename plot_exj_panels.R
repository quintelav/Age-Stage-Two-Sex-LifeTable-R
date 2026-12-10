# Recreate only the stage-specific life-expectancy (exj) figure.
# Reads the life-table output and leaves all other figures untouched.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
})

input_file <- "Tuta_absoluta_Results_revised_exj_approx.csv"
output_file <- "Tuta_absoluta_Results_revised_exj_approx.png"

if (!file.exists(input_file)) {
  stop("Cannot find ", input_file, ". Run the main life-table analysis first.")
}

exj_data <- read.csv(input_file, stringsAsFactors = FALSE) |>
  mutate(
    Age = as.numeric(Age),
    exj_approx = as.numeric(exj_approx),
    Stage = factor(
      tolower(stage),
      levels = c("egg", "l1", "l2", "l3", "l4", "pupa", "adult"),
      labels = c("Egg", "L1", "L2", "L3", "L4", "Pupa", "Adult")
    )
  ) |>
  filter(!is.na(Stage), is.finite(Age), is.finite(exj_approx))

genotype_order <- c("JDR1-Sus", "GVT-Aba", "F1", "F1'")
genotype_order <- c(
  genotype_order[genotype_order %in% unique(exj_data$Strain)],
  setdiff(unique(exj_data$Strain), genotype_order)
)

stage_order <- c("Egg", "L1", "L2", "L3", "L4", "Pupa", "Adult")
stage_shapes <- c(Egg = 16, L1 = 17, L2 = 15, L3 = 25, L4 = 18, Pupa = 23, Adult = 21)
stage_linetypes <- c(
  Egg = "solid",
  L1 = "dashed",
  L2 = "dotted",
  L3 = "dotdash",
  L4 = "longdash",
  Pupa = "twodash",
  Adult = "1234"
)

plots <- lapply(genotype_order, function(genotype) {
  panel_data <- exj_data |>
    filter(Strain == genotype) |>
    mutate(Stage = factor(Stage, levels = stage_order))

  ggplot(panel_data, aes(x = Age, y = exj_approx, group = Stage)) +
    geom_segment(
      aes(xend = Age, y = 0, yend = exj_approx, linetype = Stage),
      color = "#46515B",
      linewidth = 0.35,
      alpha = 0.65
    ) +
    geom_line(
      aes(linetype = Stage),
      color = "#46515B",
      linewidth = 0.55
    ) +
    geom_point(
      aes(shape = Stage),
      color = "#46515B",
      fill = "white",
      size = 2.1,
      stroke = 0.65
    ) +
    scale_linetype_manual(name = "Stage", values = stage_linetypes, breaks = stage_order) +
    scale_shape_manual(name = "Stage", values = stage_shapes, breaks = stage_order) +
    scale_x_continuous(
      name = "Age (days)",
      breaks = seq(0, 50, 10),
      limits = c(0, 50)
    ) +
    scale_y_continuous(
      name = expression("Life expectancy" ~ (e[xj])),
      breaks = seq(0, 30, 5),
      limits = c(0, 30)
    ) +
    labs(title = genotype) +
    theme_classic(base_size = 10) +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5, color = "black"),
      axis.title = element_text(size = 12, face = "bold", color = "black"),
      axis.text = element_text(size = 10, face = "bold", color = "black"),
      legend.position = "right",
      legend.title = element_text(size = 9, color = "black"),
      legend.text = element_text(size = 8, color = "black"),
      legend.key.width = grid::unit(0.55, "cm"),
      legend.key.height = grid::unit(0.38, "cm"),
      plot.margin = margin(8, 8, 8, 8)
    )
})

grDevices::png(
  filename = output_file,
  width = 16,
  height = 11,
  units = "in",
  res = 400,
  bg = "white"
)
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow = 2, ncol = 2)))
for (i in seq_along(plots)) {
  grid::pushViewport(grid::viewport(
    layout.pos.row = ceiling(i / 2),
    layout.pos.col = ((i - 1) %% 2) + 1
  ))
  print(plots[[i]], newpage = FALSE)
  grid::popViewport()
}
grid::popViewport()
grDevices::dev.off()

message("Figure saved to: ", normalizePath(output_file, winslash = "/", mustWork = TRUE))