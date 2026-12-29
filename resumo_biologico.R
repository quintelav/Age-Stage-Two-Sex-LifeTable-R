# Biological summary table for the four genotypes.
# Reads the same workbook and sheet names used by two-sexlifetable.r.
# Set LIFETABLE_XLSX to override the workbook path.

options(stringsAsFactors = FALSE)
invisible(Sys.setlocale("LC_CTYPE", "Portuguese_Brazil.1252"))

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
script_path <- if (length(script_arg)) sub("^--file=", "", script_arg[[1]]) else "resumo_biologico.R"
script_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = FALSE))

required_packages <- c("readxl", "openxlsx")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                               quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing_packages)) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_packages, library, character.only = TRUE))

updated_workbook <- file.path(
  "C:/Users/quint/OneDrive/Documentos/ChatGPT/Two-sex life table/outputs/",
  "01a260ef-315b-7f20-8eee-d833d6093115/data_limpa27122026_corrigida.xlsx"
)
input_override <- Sys.getenv("LIFETABLE_XLSX", unset = "")
input_candidates <- c(
  input_override,
  file.path(script_dir, "data_limpa.xlsx"),
  updated_workbook,
  file.path(script_dir, "data.xlsx")
)
input_candidates <- input_candidates[nzchar(input_candidates)]
existing_inputs <- input_candidates[file.exists(input_candidates)]
if (!length(existing_inputs)) {
  stop("Workbook not found. Set LIFETABLE_XLSX or place data_limpa.xlsx next to this script.")
}
input_file <- existing_inputs[[1]]

sheet_map <- c("JDR1-Sus" = "JDR1-Sus", "GVT-Aba" = "GVT-Aba",
               "F1" = "F1", "F1'" = "F1I")
genotype_order <- names(sheet_map)

normalise_sex <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x %in% c("", "na", "n/a", "null")] <- NA_character_
  x[x %in% c("f", "female", "femea")] <- "f"
  x[x %in% c("m", "male", "macho")] <- "m"
  x
}

normalise_stage <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]", "", x)
  out <- rep(NA_character_, length(x))
  out[grepl("^(egg|ovo|ovos)$", x)] <- "egg"
  for (stage in c("l1", "l2", "l3", "l4")) {
    out[grepl(paste0("^", stage, "($|larva|instar)"), x) |
          grepl(paste0("^(larva|instar)", substr(stage, 2, 2), "$"), x)] <- stage
  }
  out[grepl("pupa", x)] <- "pupa"
  out[grepl("adult", x)] <- "adult"
  out
}

read_genotype <- function(genotype, sheet) {
  x <- as.data.frame(readxl::read_excel(input_file, sheet = sheet),
                     stringsAsFactors = FALSE)
  names(x) <- tolower(trimws(names(x)))
  required <- c("id", "alive", "egg", "sex", "stage")
  absent <- setdiff(required, names(x))
  if (length(absent)) {
    stop("Missing columns in sheet '", sheet, "': ", paste(absent, collapse = ", "))
  }
  x$id <- trimws(as.character(x$id))
  x$id[x$id %in% c("", "NA", "N/A", "null")] <- NA_character_
  x$alive <- suppressWarnings(as.numeric(x$alive))
  x$egg <- suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x$egg)))))
  x$egg[is.na(x$egg)] <- 0
  x$sex <- normalise_sex(x$sex)
  x$stage_norm <- normalise_stage(x$stage)
  x$genotype <- genotype
  x
}

format_count <- function(x) {
  if (is.na(x)) return("")
  format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
}
format_decimal <- function(x, digits = 2) {
  if (is.na(x) || !is.finite(x)) return("")
  formatC(x, format = "f", digits = digits, decimal.mark = ",", big.mark = ".")
}
format_mean_se <- function(mean, se, digits = 2) {
  if (is.na(mean)) return("")
  paste0(format_decimal(mean, digits), " \u00b1 ", format_decimal(se, digits))
}

summary_one <- function(x) {
  ids <- unique(x$id[!is.na(x$id)])
  sex_by_id <- lapply(ids, function(id) {
    values <- x$sex[x$id == id & !is.na(x$sex)]
    if (length(values)) values[[1]] else NA_character_
  })
  sex_by_id <- setNames(unlist(sex_by_id, use.names = FALSE), ids)
  known <- !is.na(sex_by_id) & sex_by_id %in% c("m", "f")
  n_males <- sum(sex_by_id == "m", na.rm = TRUE)
  n_females <- sum(sex_by_id == "f", na.rm = TRUE)
  n_sexed <- sum(known)
  p_male <- if (n_sexed) n_males / n_sexed else NA_real_
  p_female <- if (n_sexed) n_females / n_sexed else NA_real_
  se_prop <- function(p, n) if (n > 0 && !is.na(p)) sqrt(p * (1 - p) / n) * 100 else NA_real_

  egg_by_id <- setNames(rep(0, length(ids)), ids)
  for (id in ids) egg_by_id[[id]] <- sum(x$egg[x$id == id], na.rm = TRUE)
  female_ids <- names(sex_by_id)[!is.na(sex_by_id) & sex_by_id == "f"]
  female_eggs <- egg_by_id[female_ids]
  egg_mean <- if (length(female_eggs)) mean(female_eggs) else NA_real_
  egg_se <- if (length(female_eggs) > 1) stats::sd(female_eggs) / sqrt(length(female_eggs)) else NA_real_

  alive_stage_n <- function(stage) {
    stage_ids <- unique(x$id[x$stage_norm == stage & x$alive == 1 & !is.na(x$id)])
    length(stage_ids)
  }
  adult_ids <- unique(x$id[x$stage_norm == "adult" & x$alive == 1 & !is.na(x$id)])
  adult_sex <- sex_by_id[adult_ids]

  list(
    n_initial = length(ids), n_sexed = n_sexed,
    males = n_males, male_pct = p_male * 100, male_pct_se = se_prop(p_male, n_sexed),
    females = n_females, female_pct = p_female * 100, female_pct_se = se_prop(p_female, n_sexed),
    sex_ratio = if (n_females > 0) n_males / n_females else NA_real_,
    eggs_total = sum(x$egg, na.rm = TRUE), egg_mean = egg_mean, egg_se = egg_se,
    egg_alive = alive_stage_n("egg"), l1_alive = alive_stage_n("l1"),
    l2_alive = alive_stage_n("l2"), l3_alive = alive_stage_n("l3"),
    l4_alive = alive_stage_n("l4"), pupae_alive = alive_stage_n("pupa"),
    adults_alive = length(adult_ids),
    adult_males = sum(adult_sex == "m", na.rm = TRUE),
    adult_females = sum(adult_sex == "f", na.rm = TRUE)
  )
}

raw <- Map(read_genotype, genotype_order, unname(sheet_map))
names(raw) <- genotype_order
stats <- lapply(raw, summary_one)

row_specs <- list(
  c("Indiv\u00edduos iniciais (n)", "n_initial", "count"),
  c("Sexo conhecido (n)", "n_sexed", "count"),
  c("Machos (n)", "males", "count"),
  c("Machos (%)", "male_pct", "male_pct_se", "mean_se"),
  c("F\u00eameas (n)", "females", "count"),
  c("F\u00eameas (%)", "female_pct", "female_pct_se", "mean_se"),
  c("Raz\u00e3o macho:f\u00eamea", "sex_ratio", "decimal"),
  c("Ovos totais (n)", "eggs_total", "count"),
  c("Ovos por f\u00eamea (m\u00e9dia \u00b1 EP)", "egg_mean", "egg_se", "mean_se"),
  c("Ovos vivos (n)", "egg_alive", "count"),
  c("L1 vivas (n)", "l1_alive", "count"),
  c("L2 vivas (n)", "l2_alive", "count"),
  c("L3 vivas (n)", "l3_alive", "count"),
  c("L4 vivas (n)", "l4_alive", "count"),
  c("Pupas vivas (n)", "pupae_alive", "count"),
  c("Adultos vivos (n)", "adults_alive", "count"),
  c("Machos adultos vivos (n)", "adult_males", "count"),
  c("F\u00eameas adultas vivas (n)", "adult_females", "count")
)

table <- data.frame(Parametro = vapply(row_specs, `[[`, character(1), 1),
                    check.names = FALSE)
names(table)[1] <- "Par\u00e2metro"
for (genotype in genotype_order) {
  table[[genotype]] <- vapply(row_specs, function(spec) {
    if (spec[2] == "male_pct") {
      format_mean_se(stats[[genotype]]$male_pct, stats[[genotype]]$male_pct_se)
    } else if (spec[2] == "female_pct") {
      format_mean_se(stats[[genotype]]$female_pct, stats[[genotype]]$female_pct_se)
    } else if (spec[2] == "egg_mean") {
      format_mean_se(stats[[genotype]]$egg_mean, stats[[genotype]]$egg_se)
    } else if (spec[3] == "count") {
      format_count(stats[[genotype]][[spec[2]]])
    } else {
      format_decimal(stats[[genotype]][[spec[2]]])
    }
  }, character(1))
}

csv_file <- "resumo_biologico.csv"
xlsx_file <- "resumo_biologico.xlsx"
utils::write.csv(table, csv_file, row.names = FALSE, fileEncoding = "UTF-8", na = "")

wb <- openxlsx::createWorkbook()
sheet_name <- "Resumo biol\u00f3gico"
openxlsx::addWorksheet(wb, sheet_name)
openxlsx::writeData(wb, sheet_name, table, withFilter = FALSE)
openxlsx::freezePane(wb, sheet_name, firstRow = TRUE, firstCol = TRUE)
openxlsx::setColWidths(wb, sheet_name, cols = 1, widths = 34)
openxlsx::setColWidths(wb, sheet_name, cols = 2:5, widths = 18)
openxlsx::addStyle(
  wb, sheet_name,
  style = openxlsx::createStyle(textDecoration = "bold", halign = "center",
                                valign = "center", fgFill = "#D9E2F3",
                                border = "Bottom"),
  rows = 1, cols = 1:5, gridExpand = TRUE
)
openxlsx::addStyle(
  wb, sheet_name,
  style = openxlsx::createStyle(halign = "center", valign = "center"),
  rows = 2:(nrow(table) + 1), cols = 2:5, gridExpand = TRUE, stack = TRUE
)
openxlsx::addStyle(
  wb, sheet_name,
  style = openxlsx::createStyle(halign = "left", valign = "center"),
  rows = 2:(nrow(table) + 1), cols = 1, gridExpand = TRUE, stack = TRUE
)
openxlsx::saveWorkbook(wb, xlsx_file, overwrite = TRUE)

cat("Resumo biol\u00f3gico salvo em:\n", normalizePath(xlsx_file, winslash = "/"),
    "\n", normalizePath(csv_file, winslash = "/"), "\n", sep = "")
