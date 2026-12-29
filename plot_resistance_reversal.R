# Standalone theoretical resistance-reversal figure.
# Frequency declines under selection against the resistant phenotype.

suppressPackageStartupMessages(library(ggplot2))

# Always save outputs beside this script, including when it is sourced from R/VS Code.
get_script_dir <- function() {
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]), mustWork = TRUE)))
  }

  ofile <- tryCatch(sys.frames()[[1]]$ofile, error = function(e) NULL)
  if (!is.null(ofile) && nzchar(ofile)) {
    return(dirname(normalizePath(ofile, mustWork = TRUE)))
  }

  getwd()
}

output_dir <- "C:/Users/quint/OneDrive/DOUTOR~1/Tese/CAP4~1/ANLISE~1/Age-Stage-Two-Sex-LifeTable-R-06112026"

# Read life-table estimates exported by two-sexlifetable.r.
results_file <- file.path(
  output_dir,
  "Tuta_absoluta_Results_revised_confidence_intervals_by_genotype.csv"
)
if (!file.exists(results_file)) {
  stop("Life-table results file not found: ", results_file,
       "\nRun two-sexlifetable.r first to create the genotype estimates.")
}

life_table_results <- read.csv(results_file, stringsAsFactors = FALSE)
get_life_value <- function(metric, genotype) {
  value <- life_table_results$Point[
    life_table_results$Metric == metric & life_table_results$Genotype == genotype
  ]
  if (length(value) != 1L || !is.finite(value)) {
    stop("Could not retrieve one valid ", metric, " estimate for ", genotype, ".")
  }
  value
}

genotypes <- c("JDR1-Sus", "GVT-Aba", "F1", "F1'")
R0_values <- stats::setNames(
  vapply(genotypes, function(g) get_life_value("R0", g), numeric(1)),
  genotypes
)
rm_values <- stats::setNames(
  vapply(genotypes, function(g) get_life_value("rm", g), numeric(1)),
  genotypes
)
lambda_daily <- exp(rm_values)
reference_generation_days <- get_life_value("T", "JDR1-Sus")

# Calculation 1: relative net reproduction per generation (R0).
relative_fitness_R0 <- R0_values / R0_values[["JDR1-Sus"]]
fitness_cost_R0 <- 1 - relative_fitness_R0
selection_coefficient_R0 <- fitness_cost_R0

# Calculation 2: relative daily growth from rm, then expressed over one
# JDR1-Sus reference generation for direct comparison with the R0 model.
relative_fitness_rm_daily <- lambda_daily / lambda_daily[["JDR1-Sus"]]
fitness_cost_rm_daily <- 1 - relative_fitness_rm_daily
relative_fitness_rm_generation <- exp(
  (rm_values - rm_values[["JDR1-Sus"]]) * reference_generation_days
)
fitness_cost_rm_generation <- 1 - relative_fitness_rm_generation
selection_coefficient_rm_generation <- fitness_cost_rm_generation

classify_dominance <- function(h) {
  if (h < 0) return("Overdominance: fitness above susceptible parent")
  if (h > 1) return("Underdominance: fitness below resistant parent")
  reference_h <- c(0, 0.5, 1)
  reference_labels <- c(
    "Recessive-like (h = 0)",
    "Intermediate/additive-like (h = 0.5)",
    "Dominant-like (h = 1)"
  )
  reference_labels[which.min(abs(h - reference_h))]
}

# Dominance coefficients are calculated separately for each fitness scale.
h_R0_F1 <- (R0_values[["F1"]] - R0_values[["JDR1-Sus"]]) /
  (R0_values[["GVT-Aba"]] - R0_values[["JDR1-Sus"]])
h_R0_F1p <- (R0_values[["F1'"]] - R0_values[["JDR1-Sus"]]) /
  (R0_values[["GVT-Aba"]] - R0_values[["JDR1-Sus"]])
h_rm_F1 <- (relative_fitness_rm_generation[["F1"]] - 1) /
  (relative_fitness_rm_generation[["GVT-Aba"]] - 1)
h_rm_F1p <- (relative_fitness_rm_generation[["F1'"]] - 1) /
  (relative_fitness_rm_generation[["GVT-Aba"]] - 1)

fitness_summary <- data.frame(
  Genotype = genotypes,
  R0 = unname(R0_values),
  Relative_fitness_R0 = unname(relative_fitness_R0),
  Fitness_cost_R0 = unname(fitness_cost_R0),
  Selection_coefficient_R0 = unname(selection_coefficient_R0),
  Rm_per_day = unname(rm_values),
  Lambda_per_day = unname(lambda_daily),
  Relative_fitness_rm_daily = unname(relative_fitness_rm_daily),
  Fitness_cost_rm_daily = unname(fitness_cost_rm_daily),
  Relative_fitness_rm_per_JDR1_generation = unname(relative_fitness_rm_generation),
  Fitness_cost_rm_per_JDR1_generation = unname(fitness_cost_rm_generation),
  Selection_coefficient_rm_per_JDR1_generation = unname(selection_coefficient_rm_generation),
  Reference_generation_days = rep(reference_generation_days, length(genotypes)),
  Dominance_h_R0 = c(NA_real_, NA_real_, h_R0_F1, h_R0_F1p),
  Dominance_class_R0 = c(
    "Susceptible reference", "Resistant reference",
    classify_dominance(h_R0_F1), classify_dominance(h_R0_F1p)
  ),
  Dominance_h_rm = c(NA_real_, NA_real_, h_rm_F1, h_rm_F1p),
  Dominance_class_rm = c(
    "Susceptible reference", "Resistant reference",
    classify_dominance(h_rm_F1), classify_dominance(h_rm_F1p)
  )
)
print(fitness_summary, row.names = FALSE, digits = 4)
fitness_output_file <- file.path(output_dir, "relative_fitness_results.csv")
write.csv(fitness_summary, fitness_output_file, row.names = FALSE)
message("Relative fitness results saved in: ", normalizePath(fitness_output_file, winslash = "/"))

initial_frequency <- 0.95
generations <- seq(0, 10, by = 0.1)
starting_generation <- 36
generation_number <- starting_generation + generations
elapsed_days <- generations * reference_generation_days

# Closed-form frequency trajectories equivalent to the same selection
# recurrence, one using R0 per generation and one using rm over reference days.
relative_growth_R0 <- relative_fitness_R0[["GVT-Aba"]]^generations
frequency_R0 <- initial_frequency * relative_growth_R0 /
  (1 - initial_frequency + initial_frequency * relative_growth_R0)
relative_growth_rm <- exp(
  (rm_values[["GVT-Aba"]] - rm_values[["JDR1-Sus"]]) * elapsed_days
)
frequency_rm <- initial_frequency * relative_growth_rm /
  (1 - initial_frequency + initial_frequency * relative_growth_rm)

reversal_data <- data.frame(
  Generation_since_removal = generations,
  Generation = generation_number,
  Elapsed_days = elapsed_days,
  Resistant_frequency_R0 = frequency_R0,
  Resistant_frequency_rm = frequency_rm
)
write.csv(
  reversal_data,
  file.path(output_dir, "theoretical_resistance_reversal_values.csv"),
  row.names = FALSE
)
message(sprintf(
  "R0 relative fitness = %.4f; R0 cost/selection coefficient = %.4f",
  relative_fitness_R0[["GVT-Aba"]], selection_coefficient_R0[["GVT-Aba"]]
))
message(sprintf(
  "rm daily relative fitness = %.4f; rm daily cost = %.4f; rm relative fitness per reference generation = %.4f; reference generation = %.2f days",
  relative_fitness_rm_daily[["GVT-Aba"]], fitness_cost_rm_daily[["GVT-Aba"]],
  relative_fitness_rm_generation[["GVT-Aba"]], reference_generation_days
))

reversal_plot_data <- rbind(
  data.frame(Generation = generation_number, Frequency = frequency_R0, Metric = "R0"),
  data.frame(Generation = generation_number, Frequency = frequency_rm, Metric = "rm")
)
integer_generation_points <- subset(
  reversal_plot_data,
  abs(Generation - round(Generation)) < 1e-8
)
p_reversal <- ggplot(
  reversal_plot_data,
  aes(x = Generation, y = Frequency * 50, color = Metric, linetype = Metric)
) +
  geom_line(linewidth = 0.9) +
  geom_point(
    data = integer_generation_points,
    aes(x = Generation, y = Frequency * 50, color = Metric),
    inherit.aes = FALSE,
    size = 1.8
  ) +
  scale_color_manual(values = c("R0" = "#222222", "rm" = "#8C55A2"), name = "Projection") +
  scale_linetype_manual(values = c("R0" = "solid", "rm" = "dashed"), name = "Projection") +
  scale_shape_manual(name = "GVT-Aba", values = c("LC50 (95% CI)" = 16)) +
  scale_x_continuous(breaks = seq(36, 46, by = 2), minor_breaks = seq(36, 46, by = 1), guide = guide_axis(minor.ticks = TRUE),
                     labels = paste0("F", seq(36, 46, by = 2)), limits = c(36, 46),
                     expand = expansion(mult = c(0.015, 0.02))) +
  scale_y_continuous(
    name = expression(LC[50]~mg~L^{-1}),
    breaks = seq(0, 50, by = 5), minor_breaks = seq(0, 50, by = 1), guide = guide_axis(minor.ticks = TRUE), limits = c(0, 50),
    sec.axis = sec_axis(~ . / 50, name = "Frequency",
                        breaks = seq(0, 1, by = 0.2), guide = guide_axis(minor.ticks = TRUE)),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = NULL, subtitle = NULL,
    x = "Generation"
  ) +
  theme_classic(base_size = 13) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    axis.title = element_text(size = 15, face = "plain", color = "black"),
    axis.text = element_text(size = 12, face = "plain", color = "black"),
    axis.title.y.right = element_text(angle = 90, vjust = 0.5),
    legend.position = "right",
    legend.title = element_text(size = 15, face = "plain", color = "black"),
    legend.text = element_text(size = 13, color = "black"),
    plot.margin = margin(8, 8, 8, 8)
  )
# Empirical LD50 estimates for GVT-Aba at generations F36, F38, F40, and F42.
ld50_data <- data.frame(
  Generation = c(36, 38, 40, 42),
  Curve = paste0("F", c(36, 38, 40, 42)),
  LD50 = c(23.538, 14.733, 5.928, 4.547),
  LCL95 = c(12.712, 4.494, 2.753, 1.661),
  UCL95 = c(41.040, 28.243, 9.503, 7.843),
  Genotype = "GVT-Aba"
)
write.csv(
  ld50_data,
  file.path(output_dir, "GVT_Aba_LD50_estimates.csv"),
  row.names = FALSE
)

# Observed mortality and Probit expected response from the four PoloPlus outputs.
# The second output is labeled F38 here, as specified for this analysis.
dose_response_data <- data.frame(
  Generation = rep(c("F36", "F38", "F40", "F42"), c(8, 7, 7, 7)),
  Dose_mg_L = c(
    1.520, 3.125, 6.250, 12.500, 25, 50, 100, 200,
    3.125, 6.250, 12.500, 25, 50, 100, 200,
    3.125, 6.250, 12.500, 25, 50, 100, 200,
    3.125, 6.250, 12.500, 25, 50, 100, 200
  ),
  Tested = rep(20, 29),
  Responded = c(
    2, 4, 6, 8, 11, 14, 16, 16,
    7, 9, 11, 13, 15, 17, 20,
    9, 11, 11, 14, 17, 20, 20,
    10, 12, 14, 16, 18, 20, 20
  ),
  Probit_expected = c(
    0.131, 0.199, 0.291, 0.406, 0.533, 0.659, 0.770, 0.858,
    0.320, 0.424, 0.550, 0.680, 0.796, 0.884, 0.942,
    0.361, 0.512, 0.660, 0.787, 0.881, 0.941, 0.974,
    0.444, 0.596, 0.738, 0.849, 0.924, 0.967, 0.987
  )
)
dose_response_data$Observed <- dose_response_data$Responded / dose_response_data$Tested
dose_response_data$Generation <- factor(
  dose_response_data$Generation, levels = c("F36", "F38", "F40", "F42")
)
write.csv(
  dose_response_data,
  file.path(output_dir, "GVT_Aba_dose_response_by_generation.csv"),
  row.names = FALSE
)

p_dose_response <- ggplot(
  dose_response_data,
  aes(x = Dose_mg_L, color = Generation, linetype = Generation)
) +
  geom_line(aes(y = Probit_expected, group = Generation), linewidth = 0.85) +
  geom_point(aes(y = Observed), size = 1.8) +
  scale_x_log10(breaks = c(1, 3.125, 6.25, 12.5, 25, 50, 100, 200)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  scale_color_manual(values = c(
    "F36" = "#303943", "F38" = "#666666", "F40" = "#999999", "F42" = "#BDBDBD"
  ), name = "Generation") +
  scale_linetype_manual(values = c(
    "F36" = "solid", "F38" = "dashed", "F40" = "dotted", "F42" = "dotdash"
  ), name = "Generation") +
  labs(
    x = "Abamectin concentration (mg/L; log scale)",
    y = "Response proportion"
  ) +
  theme_classic(base_size = 13) +
  theme(
    axis.title = element_text(size = 11, face = "bold", color = "black"),
    axis.text = element_text(color = "black"),
    legend.title = element_text(size = 15, face = "plain", color = "black"),
    legend.text = element_text(color = "black")
  )
ggsave(
  file.path(output_dir, "GVT_Aba_dose_response_curves.png"),
  plot = p_dose_response, dpi = 400, width = 8, height = 5, bg = "white"
)

# Add LD50 estimates and 95% confidence intervals on the left-axis scale.
ld50_data$Curve <- factor(ld50_data$Curve, levels = paste0("F", c(36, 38, 40, 42)))
p_reversal <- p_reversal +
  geom_segment(
    data = ld50_data,
    aes(x = Generation, xend = Generation, y = LCL95, yend = UCL95),
    inherit.aes = FALSE, color = "#A9C9EE", alpha = 0.8, linewidth = 1.2, lineend = "round"
  ) +
  geom_point(
    data = ld50_data,
    aes(x = Generation, y = LD50, shape = "LC50 (95% CI)"),
    inherit.aes = FALSE, color = "#2878D0", size = 2.4
  )

# Save the theoretical frequency trajectories and empirical LD50 estimates together.
figure_file <- file.path(output_dir, "theoretical_resistance_reversal.png")
ggsave(figure_file, plot = p_reversal, dpi = 400,
       width = 10, height = 5.45, units = "in", bg = "white")
write.csv(reversal_data, file.path(output_dir, "theoretical_resistance_reversal_values.csv"), row.names = FALSE)
message("Figure and values saved in: ", normalizePath(output_dir, winslash = "/"))
