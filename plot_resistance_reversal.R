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

selection_cost <- 0.6880
initial_frequency <- 0.95
generations <- 0:10

frequency <- numeric(length(generations))
frequency[1] <- initial_frequency
if (length(generations) > 1) {
  for (i in 2:length(generations)) {
    previous <- frequency[i - 1]
    frequency[i] <- previous * (1 - selection_cost) /
      (1 - selection_cost * previous)
  }
}

reversal_data <- data.frame(
  Generation = generations,
  Resistant_frequency = frequency
)

p_reversal <- ggplot(
  reversal_data,
  aes(x = Generation, y = Resistant_frequency)
) +
  geom_line(color = "#303943", linewidth = 0.9) +
  geom_point(color = "#303943", size = 2.6) +
  scale_x_continuous(breaks = generations, limits = c(0, 10),
                     expand = expansion(mult = c(0.015, 0.02))) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.25), limits = c(0, 1.05),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(title = NULL, subtitle = NULL,
    x = "Generations without insecticide",
    y = "Frequency of the resistant phenotype"
  ) +
  theme_classic(base_size = 10) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    axis.title = element_text(size = 12, face = "bold", color = "black"),
    axis.text = element_text(size = 10, face = "bold", color = "black"),
    plot.margin = margin(8, 8, 8, 8)
  )

ggsave(
  filename = file.path(output_dir, "theoretical_resistance_reversal.png"),
  plot = p_reversal,
  dpi = 400,
  width = 10,
  height = 6,
  units = "in",
  bg = "white"
)
write.csv(reversal_data, file.path(output_dir, "theoretical_resistance_reversal_values.csv"), row.names = FALSE)
message("Figure and values saved in: ", normalizePath(output_dir, winslash = "/"))