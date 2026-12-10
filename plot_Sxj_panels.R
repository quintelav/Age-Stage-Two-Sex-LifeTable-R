# Recreate only the stage-specific survival (Sxj) figure.
# This script does not run or modify the main life-table analysis.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
})

input_file <- "Tuta_absoluta_Results_revised_Sxj.csv"
output_file <- "Tuta_absoluta_Results_revised_Sxj_panels.png"

if (!file.exists(input_file)) {
  stop("Cannot find ", input_file, ". Run the main life-table analysis first.")
}

sxj_data <- read.csv(input_file, stringsAsFactors = FALSE) |>
  mutate(
    Age = as.numeric(Age),
    Sxj = as.numeric(Sxj),
    Stage = factor(
      tolower(stage),
      levels = c("egg", "l1", "l2", "l3", "l4", "pupa", "adult"),
      labels = c("Egg", "L1", "L2", "L3", "L4", "Pupa", "Adult")
    )
  ) |>
  filter(!is.na(Stage), is.finite(Age), is.finite(Sxj))

genotype_order <- c("JDR1-Sus", "GVT-Aba", "F1", "F1'")
genotype_order <- c(
  genotype_order[genotype_order %in% unique(sxj_data$Strain)],
  setdiff(unique(sxj_data$Strain), genotype_order)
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
  panel_data <- sxj_data |>
    filter(Strain == genotype) |>
    mutate(Stage = factor(Stage, levels = stage_order))

  ggplot(
    panel_data,
    aes(x = Age, y = Sxj, group = Stage)
  ) +
    geom_line(aes(linetype = Stage), color = "#46515B", linewidth = 0.55) +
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
      limits = c(0, 55),
      expand = expansion(mult = c(0.015, 0.02))
    ) +
    scale_y_continuous(
      name = expression("Survival" ~ (S[xj])),
      breaks = seq(0, 1, 0.25),
      limits = c(0, 1)
    ) +
    labs(title = genotype) +


    theme_classic(base_size = 10) +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 12, face = "bold", color = "black"),
      axis.text = element_text(size = 10, face = "bold", color = "black"),
      legend.position = "right",
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8),
      legend.key.width = grid::unit(0.55, "cm"),
      plot.margin = margin(8, 8, 8, 8)
    )
})

grDevices::png(
  filename = output_file,
  width = 16,
  height = 10,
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