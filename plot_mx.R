# Standalone plot: age-specific fecundity (mx) by genotype.
# Reads the life-table CSV produced by two-sexlifetable.r.

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
})

input_file <- "Tuta_absoluta_Results_revised_life_table.csv"
output_file <- "Tuta_absoluta_Results_revised_mx.png"

if (!file.exists(input_file)) {
  stop("Could not find ", input_file, ". Run two-sexlifetable.r first.")
}

mx_data <- read.csv(input_file, check.names = FALSE, stringsAsFactors = FALSE)
required_cols <- c("Age", "mx", "Strain")
missing_cols <- setdiff(required_cols, names(mx_data))
if (length(missing_cols) > 0) {
  stop("Missing columns in life-table CSV: ", paste(missing_cols, collapse = ", "))
}

genotype_order <- c("JDR1-Sus", "GVT-Aba", "F1", "F1'")
observed <- unique(mx_data$Strain)
genotype_order <- c(
  genotype_order[genotype_order %in% observed],
  setdiff(observed, genotype_order)
)

mx_data <- mx_data |>
  mutate(
    Age = as.numeric(Age),
    mx = as.numeric(mx),
    Strain = factor(Strain, levels = genotype_order)
  ) |>
  filter(is.finite(Age), is.finite(mx), !is.na(Strain))

line_types <- c("solid", "dashed", "dotdash", "longdash")
genotype_linetypes <- stats::setNames(line_types[seq_along(genotype_order)], genotype_order)

p_mx <- ggplot(mx_data, aes(x = Age, y = mx, linetype = Strain, group = Strain)) +
  geom_line(color = "#303943", linewidth = 0.8, na.rm = TRUE) +
  labs(
    x = "Age (days)",
    y = expression(m[x] ~ "(eggs/female/day)"),
    linetype = "Genotype"
  ) +
  scale_linetype_manual(
    values = genotype_linetypes,
    breaks = genotype_order,
    drop = TRUE
  ) +
  scale_x_continuous(
    breaks = seq(0, 50, 5),
    limits = c(0, 50),
    expand = expansion(mult = c(0.015, 0.04))
  ) +
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 6),
    expand = expansion(mult = c(0.02, 0.04))
  ) +
  theme_classic(base_size = 10) +
  theme(
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text = element_text(size = 10, face = "bold", color = "black"),
    legend.position = "right",
    legend.title = element_text(size = 10, face = "bold", color = "black"),
    legend.text = element_text(size = 9, color = "black"),
    legend.key.width = grid::unit(0.8, "cm"),
    plot.margin = margin(8, 8, 8, 8)
  )

ggsave(
  filename = output_file,
  plot = p_mx,
  dpi = 400,
  width = 10,
  height = 6,
  units = "in",
  bg = "white"
)
message("Figure saved to: ", normalizePath(output_file, winslash = "/", mustWork = TRUE))