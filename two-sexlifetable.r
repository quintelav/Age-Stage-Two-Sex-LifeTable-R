# If you use or adapt this script, please cite the repository:
# Quintela, V. (2026). Age-Stage, Two-Sex Life Table Analysis in R: A pipeline for demographic evaluation and fitness cost estimation in Phthorimaea absoluta. GitHub repository.
# https://github.com/quintelav/Age-Stage-Two-Sex-LifeTable-R
# See CITATION.cff for citation metadata.

# ==============================================================================
# Age-Stage, Two-Sex Life Table Analysis
# Revised version 
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Packages and General Settings
# ------------------------------------------------------------------------------
# Adiciona a biblioteca do usuário ao caminho do R
user_lib <- path.expand("~/.R/library")
if (!dir.exists(user_lib)) dir.create(user_lib, recursive = TRUE)
.libPaths(c(user_lib, .libPaths()))

# Instala o readxl na biblioteca de usuário se necessário
if (!requireNamespace("readxl", quietly = TRUE)) {
  install.packages("readxl", lib = user_lib, repos = "https://cloud.r-project.org")
}

library(readxl)

pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2", "boot", "purrr")
options(timeout = 1800)

for (p in pkgs) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}

invisible(lapply(pkgs, library, character.only = TRUE))

cat("[INFO] Working directory (outputs are saved here):", normalizePath(getwd()), "\n")

# Set LIFETABLE_XLSX to another workbook path if needed; by default use the
# cleaned and updated workbook in the project folder.
updated_workbook <- "C:/Users/quint/OneDrive/Documentos/ChatGPT/Two-sex life table/outputs/01a260ef-315b-7f20-8eee-d833d6093115/data_limpa27122026_corrigida.xlsx"
file_path <- Sys.getenv("LIFETABLE_XLSX", unset = updated_workbook)
if (!file.exists(file_path)) {
  stop("Excel workbook not found: ", file_path,
       "\nSet LIFETABLE_XLSX or place data_limpa.xlsx in the current project folder.")
}
out_prefix <- "Tuta_absoluta_Results_revised"

B_reps    <- 100
B_perm    <- 100
seed_main <- 123

casais_GVT <- 21
casais_JDR <- 25
casais_F1 <- 15
casais_F1p <- 15

set.seed(seed_main)

# ------------------------------------------------------------------------------
# 2. Data Cleaning and Validation
# ------------------------------------------------------------------------------

clean_data <- function(df) {
  expected_cols <- c("id", "age", "alive", "egg", "sex", "stage")

  df_lower <- dplyr::rename_all(df, tolower)

  missing_cols <- setdiff(expected_cols, names(df_lower))
  if (length(missing_cols) > 0) {
    stop("Missing columns in the spreadsheet: ", paste(missing_cols, collapse = ", "))
  }

  df_clean <- df_lower %>%
    mutate(
      id    = as.character(id),
      age   = as.numeric(age),
      alive = as.numeric(alive),
      egg   = as.numeric(gsub(",", ".", trimws(as.character(egg)))),
      egg   = replace_na(egg, 0),
      sex   = tolower(trimws(as.character(sex))),
      stage = tolower(trimws(as.character(stage)))
    ) %>%
    filter(!is.na(age), !is.na(id))

  if (any(df_clean$egg < 0, na.rm = TRUE)) {
    warning("Negative egg counts detected. Please check the raw data.")
  }

  invalid_sex <- setdiff(unique(df_clean$sex), c("f", "m", "", NA))
  if (length(invalid_sex) > 0) {
    warning("Unexpected sex labels detected: ", paste(invalid_sex, collapse = ", "))
  }

  df_clean
}

# Audit the workbook as imported, before clean_data filters or converts rows.
# Findings are reported only; this function does not alter the analysis data.
audit_original_data <- function(df, genotype) {
  expected_cols <- c("id", "age", "alive", "egg", "sex", "stage")
  df_lower <- dplyr::rename_all(df, tolower)
  missing_cols <- setdiff(expected_cols, names(df_lower))
  if (length(missing_cols) > 0) {
    stop("Missing columns in the ", genotype, " spreadsheet: ",
         paste(missing_cols, collapse = ", "))
  }

  raw_sex <- tolower(trimws(as.character(df_lower$sex)))
  sex_norm <- raw_sex
  sex_norm[is.na(sex_norm) | sex_norm %in% c("", "na", "n/a", "null")] <- NA_character_

  rows <- tibble::tibble(
    ExcelRow = seq_len(nrow(df_lower)) + 1L,
    ID = trimws(as.character(df_lower$id)),
    Age = suppressWarnings(as.numeric(df_lower$age)),
    Alive = suppressWarnings(as.numeric(df_lower$alive)),
    Egg = suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(df_lower$egg))))),
    SexRaw = raw_sex,
    Sex = sex_norm,
    Stage = tolower(trimws(as.character(df_lower$stage)))
  )

  empty_audit <- tibble::tibble(
    Genotype = character(), ExcelRow = character(), ID = character(),
    Age = numeric(), Issue = character(), Details = character()
  )

  issue_rows <- function(mask, issue, details) {
    mask[is.na(mask)] <- FALSE
    idx <- which(mask)
    if (length(idx) == 0) return(empty_audit)
    detail_values <- if (length(details) == nrow(rows)) {
      details[idx]
    } else {
      rep_len(details, length(idx))
    }
    tibble::tibble(
      Genotype = genotype,
      ExcelRow = as.character(rows$ExcelRow[idx]),
      ID = rows$ID[idx],
      Age = rows$Age[idx],
      Issue = issue,
      Details = detail_values
    )
  }

  audit_parts <- list(
    issue_rows(is.na(rows$ID) | rows$ID == "", "missing_id", "ID vazio ou ausente"),
    issue_rows(is.na(rows$Age), "invalid_age", "Idade ausente ou não numérica"),
    issue_rows(!is.na(rows$Age) & rows$Age < 0, "negative_age", "Idade negativa"),
    issue_rows(is.na(rows$Alive) | !rows$Alive %in% c(0, 1),
               "invalid_alive", "alive ausente ou diferente de 0/1"),
    issue_rows(is.na(rows$Sex), "missing_sex", "Sexo ausente ou marcado como NA"),
    issue_rows(!is.na(rows$Sex) & !rows$Sex %in% c("f", "m"),
               "invalid_sex", paste0("Rótulo original: ", rows$SexRaw)),
    issue_rows(!is.na(rows$Egg) & rows$Egg < 0, "negative_egg_count",
               "Contagem de ovos negativa"),
    issue_rows(is.na(rows$Stage) | rows$Stage == "", "missing_stage",
               "Estágio ausente")
  )

  valid_id <- !is.na(rows$ID) & rows$ID != "" & !is.na(rows$Age)
  valid_sex <- !is.na(rows$Sex) & rows$Sex %in% c("f", "m")

  duplicate_groups <- rows %>%
    filter(valid_id) %>%
    group_by(ID, Age) %>%
    summarise(
      n_rows = n(),
      n_stages = n_distinct(Stage, na.rm = TRUE),
      n_alive_values = n_distinct(Alive, na.rm = TRUE),
      ExcelRows = paste(ExcelRow, collapse = ","),
      .groups = "drop"
    ) %>%
    filter(n_rows > 1) %>%
    mutate(
      Issue = "repeated_id_age",
      Details = paste0(
        n_rows, " linhas; ", n_stages, " estágios distintos; ",
        n_alive_values, " valores distintos de alive"
      ),
      Genotype = genotype,
      Age = as.numeric(Age),
      ExcelRow = ExcelRows
    ) %>%
    select(Genotype, ExcelRow, ID, Age, Issue, Details)
  audit_parts[[length(audit_parts) + 1L]] <- duplicate_groups

  sex_changes <- rows %>%
    filter(!is.na(ID), ID != "", valid_sex) %>%
    distinct(ID, Sex) %>%
    group_by(ID) %>%
    summarise(
      n_sexes = n(),
      sexes = paste(sort(unique(Sex)), collapse = "/"),
      .groups = "drop"
    ) %>%
    filter(n_sexes > 1) %>%
    transmute(
      Genotype = genotype, ExcelRow = NA_character_, ID,
      Age = NA_real_, Issue = "sex_changes_within_id",
      Details = paste0("Rótulos encontrados: ", sexes)
    )
  audit_parts[[length(audit_parts) + 1L]] <- sex_changes

  first_observation <- rows %>%
    filter(!is.na(ID), ID != "", valid_sex, !is.na(Age)) %>%
    group_by(ID, Sex) %>%
    summarise(
      first_age = min(Age),
      has_age_zero = any(Age == 0),
      .groups = "drop"
    ) %>%
    filter(!has_age_zero) %>%
    transmute(
      Genotype = genotype, ExcelRow = NA_character_, ID,
      Age = first_age, Issue = "no_age_zero_record",
      Details = "Primeiro registro fora da idade 0; conferir origem da idade/coorte"
    )
  audit_parts[[length(audit_parts) + 1L]] <- first_observation

  alive_by_age <- rows %>%
    filter(!is.na(ID), ID != "", valid_sex, !is.na(Age)) %>%
    group_by(ID, Sex, Age) %>%
    summarise(
      alive_id = case_when(
        any(Alive == 1, na.rm = TRUE) ~ 1L,
        any(Alive == 0, na.rm = TRUE) ~ 0L,
        TRUE ~ NA_integer_
      ),
      ExcelRows = paste(ExcelRow, collapse = ","),
      .groups = "drop"
    ) %>%
    arrange(ID, Sex, Age) %>%
    group_by(ID, Sex) %>%
    mutate(previous_alive = dplyr::lag(alive_id)) %>%
    ungroup() %>%
    filter(alive_id == 1L, previous_alive == 0L) %>%
    transmute(
      Genotype = genotype, ExcelRow = ExcelRows, ID, Age,
      Issue = "alive_returns_after_zero",
      Details = "ID aparece vivo após registro alive=0 em idade anterior"
    )
  audit_parts[[length(audit_parts) + 1L]] <- alive_by_age

  age_gaps <- rows %>%
    filter(!is.na(ID), ID != "", valid_sex, !is.na(Age)) %>%
    distinct(ID, Sex, Age, ExcelRow) %>%
    arrange(ID, Sex, Age) %>%
    group_by(ID, Sex) %>%
    mutate(gap = Age - dplyr::lag(Age)) %>%
    ungroup() %>%
    filter(!is.na(gap), gap > 1) %>%
    transmute(
      Genotype = genotype, ExcelRow = as.character(ExcelRow), ID, Age,
      Issue = "age_gap_over_one_day",
      Details = paste0("Intervalo de ", gap, " dias entre registros consecutivos")
    )
  audit_parts[[length(audit_parts) + 1L]] <- age_gaps

  dplyr::bind_rows(audit_parts) %>%
    arrange(Genotype, Issue, ID, Age)
}

strain_order <- c("JDR1-Sus", "GVT-Aba", "F1", "F1'")

sheet_names <- c(
  "JDR1-Sus" = "JDR1-Sus", "GVT-Aba" = "GVT-Aba",
  "F1" = "F1", "F1'" = "F1I"
)
raw_pop <- purrr::map(sheet_names, ~read_excel(file_path, sheet = .x))
data_audit <- purrr::imap_dfr(raw_pop, audit_original_data)
audit_file <- paste0(out_prefix, "_data_audit.csv")
write.csv(data_audit, audit_file, row.names = FALSE, na = "")
cat("\n[INFO] Original-data audit saved to:", audit_file, "\n")

if (nrow(data_audit) == 0) {
  cat("[INFO] No audited inconsistencies found in the original workbook.\n")
} else {
  cat("[INFO] Audit findings by genotype and issue type:\n")
  print(data_audit %>% count(Genotype, Issue, name = "Records"), n = Inf)
  warning(
    "The original workbook audit found potential data issues. Review ",
    audit_file, " before interpreting survival curves."
  )
}

dat_pop <- purrr::map(raw_pop, clean_data)
names(dat_pop) <- names(sheet_names)

# Initial sex composition by genotype (individuals are counted once, using
# their first recorded sex label). Sex ratio is reported as males:females.
sex_summary <- purrr::imap_dfr(dat_pop, function(df, genotype) {
  individuals <- df %>%
    group_by(id) %>%
    summarise(sex = dplyr::first(na.omit(sex)), .groups = "drop")
  n_males <- sum(individuals$sex == "m", na.rm = TRUE)
  n_females <- sum(individuals$sex == "f", na.rm = TRUE)
  data.frame(
    Genotype = factor(genotype, levels = strain_order),
    N = nrow(individuals),
    Males = n_males,
    Females = n_females,
    Mean_males_per_individual = n_males / nrow(individuals),
    Mean_females_per_individual = n_females / nrow(individuals),
    Sex_ratio_male_female = ifelse(n_females > 0, n_males / n_females, NA_real_)
  )
})
cat("\n[INFO] Initial sex composition and sex ratio (M:F) by genotype:\n")
print(sex_summary)

dat_GVT <- dat_pop[["GVT-Aba"]]
dat_JDR <- dat_pop[["JDR1-Sus"]]
dat_F1 <- dat_pop[["F1"]]
dat_F1p <- dat_pop[["F1'"]]

n0_GVT <- length(unique(dat_GVT$id))
n0_JDR <- length(unique(dat_JDR$id))
n0_F1 <- length(unique(dat_F1$id))
n0_F1p <- length(unique(dat_F1p$id))

cat("\n[INFO] Initial N0 GVT:", n0_GVT, "| Monitored pairs:", casais_GVT)
cat("\n[INFO] Initial N0 JDR:", n0_JDR, "| Monitored pairs:", casais_JDR, "\n")
cat("[INFO] Initial N0 F1:", n0_F1, "| Monitored pairs:", casais_F1,
    "| Initial N0 F1':", n0_F1p, "| Monitored pairs:", casais_F1p, "\n")

# ------------------------------------------------------------------------------
# 3. Life Table Functions
# ------------------------------------------------------------------------------

build_lifetable <- function(df, n0_real) {
  df_age_id <- df %>%
    group_by(age, id) %>%
    summarise(
      alive_id = max(alive > 0, na.rm = TRUE),
      sex_id   = dplyr::first(na.omit(sex)),
      egg_id   = sum(egg, na.rm = TRUE),
      .groups  = "drop"
    )

  lt <- df_age_id %>%
    group_by(age) %>%
    summarise(
      alive_total   = sum(alive_id, na.rm = TRUE),
      females_alive = sum(alive_id & sex_id == "f", na.rm = TRUE),
      males_alive   = sum(alive_id & sex_id == "m", na.rm = TRUE),
      eggs_total    = sum(egg_id, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      lx   = alive_total / n0_real,
      pf_x = ifelse(alive_total > 0, females_alive / alive_total, NA_real_),

      # mx remains fecundity per living female, useful for plotting.
      mx = ifelse(females_alive > 0, eggs_total / females_alive, 0),

      # Correct contribution to the Euler-Lotka equation:
      # lxmx must be total offspring at age x divided by the initial cohort size.
      # This avoids multiplying total survival by female-specific fecundity.
      lxmx = eggs_total / n0_real
    )

  lt
}

calc_params <- function(lt) {
  R0 <- sum(lt$lxmx, na.rm = TRUE)

  if (is.na(R0) || R0 <= 0) {
    return(data.frame(R0 = R0, rm = NA_real_, lambda = NA_real_,
                      T = NA_real_, DT = NA_real_))
  }

  r_root <- function(r) {
    sum(exp(-r * lt$age) * lt$lxmx, na.rm = TRUE) - 1
  }

  rm_val <- tryCatch(
    uniroot(r_root, interval = c(-1, 2), extendInt = "yes")$root,
    error = function(e) NA_real_
  )

  data.frame(
    R0     = R0,
    rm     = rm_val,
    lambda = ifelse(is.na(rm_val), NA_real_, exp(rm_val)),
    T      = ifelse(is.na(rm_val) || rm_val == 0 || R0 <= 0,
                    NA_real_, log(R0) / rm_val),
    DT     = ifelse(is.na(rm_val) || rm_val <= 0,
                    NA_real_, log(2) / rm_val)
  )
}

calc_vx <- function(lt, rm_val) {
  ages <- lt$age

  if (is.na(rm_val)) {
    return(data.frame(Age = ages, Vx = NA_real_))
  }

  term_v <- exp(-rm_val * ages) * lt$lxmx
  cum_term <- rev(cumsum(rev(term_v)))

  Vx <- ifelse(
    is.na(lt$lx) | lt$lx <= 0,
    NA_real_,
    (exp(rm_val * ages) / lt$lx) * cum_term
  )

  data.frame(Age = ages, Vx = Vx)
}

calc_sxj <- function(df, n0_real) {
  df %>%
    group_by(age, stage, id) %>%
    summarise(alive_id = max(alive > 0, na.rm = TRUE), .groups = "drop") %>%
    group_by(age, stage) %>%
    summarise(Sxj = sum(alive_id, na.rm = TRUE) / n0_real, .groups = "drop") %>%
    rename(Age = age)
}

calc_exj_approx <- function(Sxj_base) {
  # Descriptive approximation based on the area under each stage-specific Sxj curve.
  # Full age-stage exj requires complete transition structure.
  Sxj_base %>%
    group_by(stage) %>%
    arrange(Age, .by_group = TRUE) %>%
    mutate(exj_approx = ifelse(Sxj > 0, rev(cumsum(rev(Sxj))) / Sxj, NA_real_)) %>%
    ungroup()
}

calc_lx_sex <- function(df, n0_real) {
  n0_by_sex <- df %>%
    filter(sex %in% c("f", "m")) %>%
    group_by(sex) %>%
    summarise(n0_sex = n_distinct(id), .groups = "drop")

  # A missing daily row is not evidence of death. Complete each individual's
  # observed age span and carry the last recorded alive/dead state across
  # internal gaps; a later observed alive row therefore confirms survival
  # through the missing days. Do not extend records before first or after last
  # observation. Explicit 0 -> 1 status reversals remain visible for auditing.
  individual_status <- df %>%
    filter(sex %in% c("f", "m")) %>%
    group_by(age, sex, id) %>%
    summarise(
      alive_id = case_when(
        any(alive == 1, na.rm = TRUE) ~ 1L,
        any(alive == 0, na.rm = TRUE) ~ 0L,
        TRUE ~ NA_integer_
      ),
      .groups = "drop"
    ) %>%
    group_by(sex, id) %>%
    complete(age = seq(min(age), max(age), by = 1)) %>%
    arrange(age, .by_group = TRUE) %>%
    fill(alive_id, .direction = "down") %>%
    ungroup()

  reversals <- individual_status %>%
    filter(!is.na(alive_id)) %>%
    group_by(sex, id) %>%
    arrange(age, .by_group = TRUE) %>%
    summarise(has_reversal = any(lag(alive_id) == 0 & alive_id == 1, na.rm = TRUE),
              .groups = "drop") %>%
    filter(has_reversal)
  if (nrow(reversals) > 0) {
    warning(nrow(reversals), " individual(s) have an observed alive=0 to alive=1 ",
            "reversal; these contradictions were not corrected automatically.")
  }

  individual_status %>%
    group_by(age, sex) %>%
    summarise(n_alive = sum(alive_id, na.rm = TRUE), .groups = "drop") %>%
    left_join(n0_by_sex, by = "sex") %>%
    mutate(lx = n_alive / n0_sex) %>%
    rename(Age = age, Sex = sex) %>%
    mutate(
      Sex = case_when(
        Sex == "f" ~ "Female",
        Sex == "m" ~ "Male",
        TRUE ~ "Unknown"
      )
    )
}

compute_two_sex_logic <- function(df, n0_real) {
  lt     <- build_lifetable(df, n0_real)
  params <- calc_params(lt)
  vx     <- calc_vx(lt, params$rm)
  sxj    <- calc_sxj(df, n0_real)

  list(
    params = params,
    lt     = lt %>% rename(Age = age),
    Vx     = vx,
    Sxj    = sxj,
    exj    = calc_exj_approx(sxj),
    lx_sex = calc_lx_sex(df, n0_real)
  )
}

# ------------------------------------------------------------------------------
# 4. Bootstrap by Individual
# ------------------------------------------------------------------------------

run_boot_parallel <- function(df, n0_original, reps) {
  dat_list <- split(df, df$id)
  ids      <- names(dat_list)
  workers  <- max(1L, parallel::detectCores() - 1L)
  lib_paths <- .libPaths()

  cl <- parallel::makeCluster(workers, type = "PSOCK")
  on.exit(parallel::stopCluster(cl), add = TRUE)

  parallel::clusterExport(
    cl,
    varlist = c(
      "dat_list", "ids", "n0_original",
      "lib_paths",
      "compute_two_sex_logic", "build_lifetable", "calc_params",
      "calc_vx", "calc_sxj", "calc_exj_approx", "calc_lx_sex"
    ),
    envir = environment()
  )

  parallel::clusterEvalQ(cl, {
    .libPaths(lib_paths)
    library(dplyr)
    library(tidyr)
  })

  cat("\nStarting bootstrap with", workers, "cores. Total iterations:", reps, "\n")

  n_batches <- 10
  reps_per_batch <- floor(reps / n_batches)
  remaining_reps <- reps - reps_per_batch * n_batches

  batch_sizes <- rep(reps_per_batch, n_batches)
  if (remaining_reps > 0) batch_sizes[n_batches] <- batch_sizes[n_batches] + remaining_reps

  results <- vector("list", n_batches)

  for (batch in seq_len(n_batches)) {
    seeds <- sample.int(.Machine$integer.max, batch_sizes[batch])

    results[[batch]] <- dplyr::bind_rows(
      parallel::parLapply(cl, seq_len(batch_sizes[batch]), function(i) {
        set.seed(seeds[i])
        samp <- sample(ids, n0_original, replace = TRUE)
        # Give every draw a unique ID. Repeated selections of one individual
        # are distinct bootstrap copies and must not be collapsed downstream.
        boot_df <- dplyr::bind_rows(lapply(seq_along(samp), function(draw_id) {
          sampled_individual <- dat_list[[samp[[draw_id]]]]
          sampled_individual$id <- paste0("boot_", draw_id)
          sampled_individual
        }))
        compute_two_sex_logic(boot_df, n0_real = n0_original)$params
      })
    )

    cat(sprintf(">>> Bootstrap progress: %d%%\n", round(batch / n_batches * 100)))
  }

  dplyr::bind_rows(results)
}

boot_GVT <- run_boot_parallel(dat_GVT, n0_GVT, B_reps)
boot_JDR <- run_boot_parallel(dat_JDR, n0_JDR, B_reps)
boot_F1 <- run_boot_parallel(dat_F1, n0_F1, B_reps)
boot_F1p <- run_boot_parallel(dat_F1p, n0_F1p, B_reps)

# ------------------------------------------------------------------------------
# 5. Point Estimates
# ------------------------------------------------------------------------------

res_GVT <- compute_two_sex_logic(dat_GVT, n0_real = n0_GVT)
res_JDR <- compute_two_sex_logic(dat_JDR, n0_real = n0_JDR)
res_F1 <- compute_two_sex_logic(dat_F1, n0_real = n0_F1)
res_F1p <- compute_two_sex_logic(dat_F1p, n0_real = n0_F1p)

# ------------------------------------------------------------------------------
# 6. Percentile confidence intervals only
# ------------------------------------------------------------------------------

get_percentile_ci <- function(boot_df, real_params) {
  param_names <- names(real_params)

  purrr::map_dfr(param_names, function(pm) {
    boot_vals <- boot_df[[pm]]
    boot_vals <- boot_vals[is.finite(boot_vals)]

    data.frame(
      Metric   = pm,
      Point    = as.numeric(real_params[[pm]]),
      Perc_LCL = if (length(boot_vals) > 0) {
        unname(quantile(boot_vals, 0.025))
      } else {
        NA_real_
      },
      Perc_UCL = if (length(boot_vals) > 0) {
        unname(quantile(boot_vals, 0.975))
      } else {
        NA_real_
      }
    )
  })
}

get_bootstrap_diagnostics <- function(boot_df, genotype) {
  n_rm_nonpositive_or_failed <- sum(
    !is.finite(boot_df$rm) | boot_df$rm <= 0,
    na.rm = TRUE
  )
  positive_rm <- boot_df$rm[is.finite(boot_df$rm) & boot_df$rm > 0]

  purrr::map_dfr(names(boot_df), function(metric) {
    values <- boot_df[[metric]]
    data.frame(
      Genotype = genotype,
      Metric = metric,
      B_total = length(values),
      B_finite = sum(is.finite(values)),
      B_nonfinite = sum(!is.finite(values)),
      B_rm_nonpositive_or_failed = n_rm_nonpositive_or_failed,
      Min_positive_rm = if (length(positive_rm) > 0) min(positive_rm) else NA_real_
    )
  })
}

bootstrap_diagnostics <- bind_rows(
  get_bootstrap_diagnostics(boot_JDR, "JDR1-Sus"),
  get_bootstrap_diagnostics(boot_GVT, "GVT-Aba"),
  get_bootstrap_diagnostics(boot_F1, "F1"),
  get_bootstrap_diagnostics(boot_F1p, "F1'")
)

ic_GVT <- get_percentile_ci(boot_GVT, res_GVT$params)
ic_JDR <- get_percentile_ci(boot_JDR, res_JDR$params)
ic_F1 <- get_percentile_ci(boot_F1, res_F1$params)
ic_F1p <- get_percentile_ci(boot_F1p, res_F1p$params)
all_genotype_ci <- bind_rows(
  ic_JDR %>% mutate(Genotype = "JDR1-Sus"),
  ic_GVT %>% mutate(Genotype = "GVT-Aba"),
  ic_F1 %>% mutate(Genotype = "F1"),
  ic_F1p %>% mutate(Genotype = "F1'")
)

comparison_ci <- dplyr::left_join(
  ic_JDR,
  ic_GVT,
  by = "Metric",
  suffix = c("_JDR", "_GVT")
)

print(comparison_ci)

# ------------------------------------------------------------------------------
# 7. Pairwise real permutation tests across all genotypes - parallel version
# ------------------------------------------------------------------------------

perm_test_real_parallel <- function(df_a, df_b, group_a, group_b, reps) {
  df_a2 <- df_a %>% mutate(uid = paste0(group_a, "__", id))
  df_b2 <- df_b %>% mutate(uid = paste0(group_b, "__", id))

  all_df <- bind_rows(df_a2, df_b2)
  dat_by_uid <- split(all_df, all_df$uid)
  all_uids <- names(dat_by_uid)

  n_a <- length(unique(df_a2$uid))
  n_b <- length(unique(df_b2$uid))

  real_a <- compute_two_sex_logic(df_a, n_a)$params
  real_b <- compute_two_sex_logic(df_b, n_b)$params

  param_names <- names(real_a)

  D_obs <- purrr::map_dbl(param_names, function(pm) {
    as.numeric(real_a[[pm]]) - as.numeric(real_b[[pm]])
  })
  names(D_obs) <- param_names

  workers <- max(1L, parallel::detectCores() - 1L)
  lib_paths <- .libPaths()

  cl <- parallel::makeCluster(workers, type = "PSOCK")
  on.exit(parallel::stopCluster(cl), add = TRUE)

  parallel::clusterExport(
    cl,
    varlist = c(
      "dat_by_uid", "all_uids", "n_a", "n_b", "param_names",
      "lib_paths",
      "compute_two_sex_logic", "build_lifetable", "calc_params",
      "calc_vx", "calc_sxj", "calc_exj_approx", "calc_lx_sex"
    ),
    envir = environment()
  )

  parallel::clusterEvalQ(cl, {
    .libPaths(lib_paths)
    library(dplyr)
    library(tidyr)
    library(purrr)
  })

  cat(
    "\nStarting parallel real permutation test with",
    workers, "cores. Total:", reps, "\n"
  )

  n_batches <- 10
  reps_per_batch <- floor(reps / n_batches)
  remaining <- reps - reps_per_batch * n_batches

  batch_sizes <- rep(reps_per_batch, n_batches)
  batch_sizes[n_batches] <- batch_sizes[n_batches] + remaining

  results <- vector("list", n_batches)

  for (batch in seq_len(n_batches)) {
    seeds <- sample.int(.Machine$integer.max, batch_sizes[batch])

    results[[batch]] <- parallel::parLapply(
      cl,
      seq_len(batch_sizes[batch]),
      function(i) {
        set.seed(seeds[i])

        perm_a_uids <- sample(all_uids, n_a, replace = FALSE)
        perm_b_uids <- setdiff(all_uids, perm_a_uids)

        perm_a_df <- dplyr::bind_rows(dat_by_uid[perm_a_uids])
        perm_b_df <- dplyr::bind_rows(dat_by_uid[perm_b_uids])

        perm_a_df$id <- perm_a_df$uid
        perm_b_df$id <- perm_b_df$uid

        perm_a_params <- compute_two_sex_logic(perm_a_df, n_a)$params
        perm_b_params <- compute_two_sex_logic(perm_b_df, n_b)$params

        D <- purrr::map_dbl(param_names, function(pm) {
          as.numeric(perm_a_params[[pm]]) -
            as.numeric(perm_b_params[[pm]])
        })

        names(D) <- param_names
        as.data.frame(as.list(D))
      }
    )

    cat(sprintf(">>> Permutation progress: %d%%\n", round(batch / n_batches * 100)))
  }

  D_perm_df <- dplyr::bind_rows(unlist(results, recursive = FALSE))

  purrr::map_dfr(param_names, function(pm) {
    vals <- D_perm_df[[pm]]
    vals <- vals[!is.na(vals)]

    p_val <- mean(abs(vals) >= abs(D_obs[pm]), na.rm = TRUE)

    data.frame(
      Comparison  = paste(group_a, "vs", group_b),
      Metric      = pm,
      D_obs       = D_obs[pm],
      D_null_mean = mean(vals, na.rm = TRUE),
      D_LCL_95    = quantile(vals, 0.025, na.rm = TRUE),
      D_UCL_95    = quantile(vals, 0.975, na.rm = TRUE),
      p_value     = p_val,
      sig_005     = ifelse(p_val < 0.05, "Yes", "No"),
      sig_001     = ifelse(p_val < 0.01, "Yes", "No")
    )
  })
}

genotype_pairs <- combn(strain_order, 2, simplify = FALSE)
perm_results <- purrr::map_dfr(genotype_pairs, function(pair) {
  perm_test_real_parallel(
    dat_pop[[pair[1]]], dat_pop[[pair[2]]], pair[1], pair[2], B_perm
  )
})

print(perm_results)
# ------------------------------------------------------------------------------
# 8. Export Tables
# ------------------------------------------------------------------------------

save_csv <- function(df, suffix) {
  write.csv(df, paste0(out_prefix, "_", suffix, ".csv"), row.names = FALSE)
  cat("[INFO] Exported:", paste0(out_prefix, "_", suffix, ".csv\n"))
}

Sxj_all <- bind_rows(
  res_JDR$Sxj %>% mutate(Strain = "JDR1-Sus"),
  res_GVT$Sxj %>% mutate(Strain = "GVT-Aba"),
  res_F1$Sxj %>% mutate(Strain = "F1"),
  res_F1p$Sxj %>% mutate(Strain = "F1'")
) %>% mutate(Strain = factor(Strain, levels = strain_order))

Vx_all <- bind_rows(
  res_JDR$Vx %>% mutate(Strain = "JDR1-Sus"),
  res_GVT$Vx %>% mutate(Strain = "GVT-Aba"),
  res_F1$Vx %>% mutate(Strain = "F1"),
  res_F1p$Vx %>% mutate(Strain = "F1'")
) %>% mutate(Strain = factor(Strain, levels = strain_order))

exj_all <- bind_rows(
  res_JDR$exj %>% mutate(Strain = "JDR1-Sus"),
  res_GVT$exj %>% mutate(Strain = "GVT-Aba"),
  res_F1$exj %>% mutate(Strain = "F1"),
  res_F1p$exj %>% mutate(Strain = "F1'")
) %>% mutate(Strain = factor(Strain, levels = strain_order))

lxsex_all <- bind_rows(
  res_JDR$lx_sex %>% mutate(Strain = "JDR1-Sus"),
  res_GVT$lx_sex %>% mutate(Strain = "GVT-Aba"),
  res_F1$lx_sex %>% mutate(Strain = "F1"),
  res_F1p$lx_sex %>% mutate(Strain = "F1'")
) %>% mutate(Strain = factor(Strain, levels = strain_order))

lt_all <- bind_rows(
  res_JDR$lt %>% mutate(Strain = "JDR1-Sus"),
  res_GVT$lt %>% mutate(Strain = "GVT-Aba"),
  res_F1$lt %>% mutate(Strain = "F1"),
  res_F1p$lt %>% mutate(Strain = "F1'")
) %>% mutate(Strain = factor(Strain, levels = strain_order))

pf_audit <- bind_rows(
  res_JDR$lt %>% select(Age, pf_x) %>% mutate(Strain = "JDR1-Sus"),
  res_GVT$lt %>% select(Age, pf_x) %>% mutate(Strain = "GVT-Aba"),
  res_F1$lt %>% select(Age, pf_x) %>% mutate(Strain = "F1"),
  res_F1p$lt %>% select(Age, pf_x) %>% mutate(Strain = "F1'")
) %>% mutate(Strain = factor(Strain, levels = strain_order))

save_csv(comparison_ci, "confidence_intervals")
save_csv(all_genotype_ci, "confidence_intervals_by_genotype")
save_csv(bootstrap_diagnostics, "bootstrap_diagnostics")
save_csv(perm_results, "permutation_test")
save_csv(Sxj_all, "Sxj")
save_csv(Vx_all, "Vx")
save_csv(exj_all, "exj_approx")
save_csv(lxsex_all, "lx_by_sex")
save_csv(lt_all, "life_table")
save_csv(pf_audit, "pf_by_age")
save_csv(sex_summary, "sex_composition_by_genotype")

# ------------------------------------------------------------------------------
# 9. Figures in English
# ------------------------------------------------------------------------------

theme_clean_axes <- theme_classic(base_size = 14) +
  theme(
    axis.line        = element_line(color = "black", linewidth = 0.5),
    axis.ticks       = element_line(color = "black"),
    axis.text        = element_text(color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    strip.background = element_blank(),
    strip.text       = element_text(face = "bold"),
    plot.caption     = element_text(size = 10, color = "gray40")
  )

minor_y_ticks <- guides(y = guide_axis(minor.ticks = TRUE))
save_individual_panels <- function(plots, filename, width, height) {
  grDevices::png(filename = filename, width = width, height = height,
                 units = "in", res = 400, bg = "white")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow = 2, ncol = 2)))
  for (i in seq_along(plots)) {
    row <- if (i <= 2) 1 else 2
    col <- if (i %% 2 == 1) 1 else 2
    print(plots[[i]], vp = grid::viewport(layout.pos.row = row, layout.pos.col = col))
  }
  grDevices::dev.off()
}

strain_colors <- c("JDR1-Sus" = "#222222", "GVT-Aba" = "#2F80ED",
                   "F1" = "#8E55A4", "F1'" = "#E62D2D")

Sxj_all <- Sxj_all %>%
  mutate(
    Stage = case_when(
      grepl("egg|ovo", tolower(stage)) ~ "Egg",
      grepl("l1|1", tolower(stage)) ~ "L1",
      grepl("l2|2", tolower(stage)) ~ "L2",
      grepl("l3|3", tolower(stage)) ~ "L3",
      grepl("l4|4", tolower(stage)) ~ "L4",
      grepl("pupa", tolower(stage)) ~ "Pupa",
      grepl("adult", tolower(stage)) ~ "Adult",
      TRUE ~ NA_character_
    ),
    Stage = factor(Stage, levels = c("Egg", "L1", "L2", "L3", "L4", "Pupa", "Adult"))
  )

stage_colors <- c(
  "Egg" = "#333333", "L1" = "#2F80ED", "L2" = "#E62D2D",
  "L3" = "#8A8A8A", "L4" = "#5AA9FF", "Pupa" = "#F27B7B",
  "Adult" = "#B0B0B0"
)
stage_shapes <- c(
  "Egg" = 16,
  "L1" = 17,
  "L2" = 15,
  "L3" = 25,
  "L4" = 18,
  "Pupa" = 23,
  "Adult" = 21
)

p_sxj_panels <- lapply(strain_order, function(genotype) {
  panel_data <- Sxj_all %>%
    filter(!is.na(Stage), as.character(Strain) == genotype)

  ggplot(panel_data, aes(x = Age, y = Sxj, color = Stage,
                         shape = Stage, linetype = Stage, group = Stage)) +
    geom_line(linewidth = 0.45, na.rm = TRUE) +
    geom_point(size = 1.4, stroke = 0.45, fill = "white", na.rm = TRUE) +
    scale_color_manual(values = stage_colors, name = "Stage", drop = FALSE) +
    scale_shape_manual(values = stage_shapes, name = "Stage", drop = FALSE) +
    scale_linetype_manual(
      values = c(Egg = "solid", L1 = "dashed", L2 = "dotted", L3 = "dotdash",
                 L4 = "longdash", Pupa = "solid", Adult = "solid"),
      name = "Stage", drop = FALSE
    ) +
    scale_x_continuous(breaks = seq(0, 50, 10), limits = c(0, 50)) +
    scale_y_continuous(breaks = seq(0, 1, 0.25), limits = c(0, 1)) +
    labs(title = genotype, x = "Age (days)",
         y = expression("Survival (" * S[xj] * ")")) +
    theme_clean_axes +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 10, color = "black"),
      axis.text = element_text(size = 9, color = "black"),
      legend.position = "right",
      legend.title = element_text(size = 9, color = "black"),
      legend.text = element_text(size = 8.5, color = "black"),
      legend.key.width = grid::unit(0.4, "cm"),
      plot.margin = margin(5, 5, 5, 5)
    )
})

save_individual_panels(
  p_sxj_panels,
  paste0(out_prefix, "_Sxj_panels.png"),
  width = 12, height = 6.93
)
df_plot <- lxsex_all %>%
  filter(Sex != "Unknown") %>%
  mutate(
    Strain = factor(as.character(Strain), levels = strain_order),
    Sex = factor(Sex, levels = c("Female", "Male"))
  )

p_lxsex <- ggplot(df_plot, aes(x = Age, y = lx, color = Strain)) +
  geom_step(linewidth = 0.5, direction = "hv") +
  facet_wrap(vars(Sex), nrow = 1, scales = "free") +
  scale_color_manual(values = strain_colors, breaks = strain_order,
                     name = "Genotype", drop = FALSE) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.1),
    labels = seq(0, 100, by = 10),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(x = "Age (days)", y = expression(l[x])) +
  theme_clean_axes +
  minor_y_ticks +
  theme(plot.margin = margin(5.5, 5.5, 5.5, 5.5))
ggsave(paste0(out_prefix, "_lx_by_sex.png"),
       plot = p_lxsex, dpi = 400, width = 11, height = 5.5, bg = "white")

p_pfx <- ggplot(pf_audit, aes(x = Age, y = pf_x, color = Strain)) +
  geom_line(linewidth = 0.5) +
  geom_hline(yintercept = 0.5, linetype = "dashed",
             color = "gray50", linewidth = 0.5) +
  scale_color_manual(values = strain_colors, name = "Genotype") +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
  labs(
    x = "Age (days)",
    y = expression(p[f](x) ~ "(proportion of living females)"),
    caption = "Dashed line = 0.5, the fixed sex-ratio assumption used in the previous model."
  ) +
  theme_clean_axes +
  minor_y_ticks

ggsave(paste0(out_prefix, "_pf_by_age.png"),
       plot = p_pfx, dpi = 400, width = 8, height = 5, bg = "white")

p_mx <- ggplot(lt_all, aes(x = Age, y = mx, color = Strain)) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1.5) +
  scale_color_manual(values = strain_colors, name = "Genotype") +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(x = "Age (days)", y = expression(m[x] ~ "(eggs/female/day)")) +
  theme_clean_axes +
  minor_y_ticks

ggsave(paste0(out_prefix, "_mx.png"),
       plot = p_mx, dpi = 400, width = 8, height = 4.28, bg = "white")

p_Vx <- ggplot(Vx_all %>% filter(!is.na(Vx)),
               aes(x = Age, y = Vx, color = Strain)) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1.5) +
  scale_color_manual(values = strain_colors, name = "Genotype") +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(
    x = "Age (days)",
    y = expression("Age-stage-specific reproductive value (" * V[xj] * ")")
  ) +
  theme_clean_axes +
  minor_y_ticks

ggsave(paste0(out_prefix, "_Vx.png"),
       plot = p_Vx, dpi = 400, width = 8, height = 4.28, bg = "white")

exj_plot <- exj_all %>%
  filter(!is.na(exj_approx)) %>%
  mutate(
    Strain = factor(as.character(Strain), levels = strain_order),
    Stage = case_when(
      grepl("egg|ovo", tolower(stage)) ~ "Egg",
      grepl("l1|1", tolower(stage)) ~ "L1",
      grepl("l2|2", tolower(stage)) ~ "L2",
      grepl("l3|3", tolower(stage)) ~ "L3",
      grepl("l4|4", tolower(stage)) ~ "L4",
      grepl("pupa", tolower(stage)) ~ "Pupa",
      grepl("adult", tolower(stage)) ~ "Adult",
      TRUE ~ NA_character_
    ),
    Stage = factor(Stage, levels = c("Egg", "L1", "L2", "L3", "L4", "Pupa", "Adult"))
  ) %>%
  filter(!is.na(Stage))

p_exj_panels <- lapply(strain_order, function(genotype) {
  panel_data <- exj_plot %>% filter(as.character(Strain) == genotype)

  ggplot(panel_data, aes(x = Age, y = exj_approx,
                         color = Stage, shape = Stage, group = Stage)) +
    geom_segment(aes(xend = Age, y = 0, yend = exj_approx),
                 linewidth = 0.3, alpha = 0.55, na.rm = TRUE) +
    geom_line(linewidth = 0.4, alpha = 0.75, na.rm = TRUE) +
    geom_point(size = 1.35, stroke = 0.45, fill = "white", na.rm = TRUE) +
    scale_color_manual(values = stage_colors, name = "Stage", drop = FALSE) +
    scale_shape_manual(values = stage_shapes, name = "Stage", drop = FALSE) +
    scale_x_continuous(breaks = seq(0, 50, 10), limits = c(0, 50)) +
    scale_y_continuous(breaks = seq(0, 30, 5), limits = c(0, 30)) +
    labs(title = genotype, x = "Age (days)",
         y = expression("Life expectancy (" * e[xj] * ")")) +
    theme_clean_axes +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 10, color = "black"),
      axis.text = element_text(size = 9, color = "black"),
      legend.position = "right",
      legend.title = element_text(size = 9, color = "black"),
      legend.text = element_text(size = 8.5, color = "black"),
      legend.key.width = grid::unit(0.4, "cm"),
      plot.margin = margin(5, 5, 5, 5)
    )
})

save_individual_panels(
  p_exj_panels,
  paste0(out_prefix, "_exj_approx.png"),
  width = 12, height = 6.93
)
ic_long <- bind_rows(
  ic_JDR %>% mutate(Strain = "JDR1-Sus"),
  ic_GVT %>% mutate(Strain = "GVT-Aba"),
  ic_F1 %>% mutate(Strain = "F1"),
  ic_F1p %>% mutate(Strain = "F1'")
  ) %>%
  mutate(
    Metric = case_when(
      Metric == "R0"     ~ "R[0]",
      Metric == "rm"     ~ "r[m]",
      Metric == "lambda" ~ "lambda",
      Metric == "T"      ~ "T",
      Metric == "DT"     ~ "DT"
    ),
    Metric = factor(Metric, levels = c("R[0]", "r[m]", "lambda", "T", "DT")),
    Strain = factor(Strain, levels = strain_order)
  )

boot_plot_long <- bind_rows(
  boot_JDR %>% mutate(Strain = "JDR1-Sus"),
  boot_GVT %>% mutate(Strain = "GVT-Aba"),
  boot_F1 %>% mutate(Strain = "F1"),
  boot_F1p %>% mutate(Strain = "F1'")
) %>%
  tidyr::pivot_longer(
    cols = -Strain,
    names_to = "Metric",
    values_to = "Bootstrap_value"
  ) %>%
  mutate(
    Metric = case_when(
      Metric == "R0"     ~ "R[0]",
      Metric == "rm"     ~ "r[m]",
      Metric == "lambda" ~ "lambda",
      Metric == "T"      ~ "T",
      Metric == "DT"     ~ "DT"
    ),
    Metric = factor(Metric, levels = c("R[0]", "r[m]", "lambda", "T", "DT")),
    Strain = factor(Strain, levels = strain_order)
  ) %>%
  filter(is.finite(Bootstrap_value)) %>%
  group_by(Metric, Strain) %>%
  # Limit the display to the central 95% to keep extreme bootstrap tails
  # from compressing the boxplots; percentile CIs remain in the result tables.
  filter(
    Bootstrap_value >= quantile(Bootstrap_value, 0.025),
    Bootstrap_value <= quantile(Bootstrap_value, 0.975)
  ) %>%
  ungroup()

p_parameters_boxplot <- ggplot(
  boot_plot_long,
  aes(x = Strain, y = Bootstrap_value, fill = Strain)
) +
  geom_boxplot(width = 0.62, outlier.shape = NA, linewidth = 0.55) +
  geom_point(
    data = ic_long,
    aes(x = Strain, y = Point),
    inherit.aes = FALSE,
    shape = 23,
    size = 2.5,
    fill = "white",
    color = "black",
    stroke = 0.7,
    na.rm = TRUE
  ) +
  scale_fill_manual(values = strain_colors, guide = "none") +
  facet_wrap(~Metric, scales = "free_y", nrow = 1, labeller = label_parsed) +
  labs(
    x = "Genotype",
    y = "Bootstrap estimate (central 95%)"
  ) +
  theme_clean_axes +
  minor_y_ticks +
  theme(
    legend.position = "none",
    axis.text.x = element_text(face = "bold", size = 9, angle = 45,
                               hjust = 1, vjust = 1),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10)),
    panel.spacing = unit(1.1, "lines"),
    plot.caption = element_blank(),
    plot.margin = margin(8, 8, 18, 8)
  )

# Save to both established filenames so downstream references to either name
# receive the current boxplot figure.
ggsave(paste0(out_prefix, "_parameters_ci.png"),
       plot = p_parameters_boxplot, dpi = 400, width = 18, height = 6.5, bg = "white")
ggsave(paste0(out_prefix, "_parameters_boxplot.png"),
       plot = p_parameters_boxplot, dpi = 400, width = 18, height = 6.5, bg = "white")

perm_plot_df <- perm_results %>%
  mutate(
    Metric = case_when(
      Metric == "R0"     ~ "R[0]",
      Metric == "rm"     ~ "r[m]",
      Metric == "lambda" ~ "lambda",
      Metric == "T"      ~ "T",
      Metric == "DT"     ~ "DT"
    ),
    Metric = factor(Metric, levels = c("R[0]", "r[m]", "lambda", "T", "DT")),
    sig_label = case_when(
      p_value < 0.001 ~ "p < 0.001",
      p_value < 0.01  ~ "p < 0.01",
      p_value < 0.05  ~ "p < 0.05",
      TRUE ~ paste0("p = ", round(p_value, 3))
    )
  )

p_perm <- ggplot(perm_plot_df, aes(x = Metric, y = D_obs)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(
    aes(ymin = D_LCL_95, ymax = D_UCL_95),
    width = 0.2,
    linewidth = 0.9,
    color = "#252A30"
  ) +
  geom_point(size = 3.5, shape = 21, fill = "#A8ADB3", color = "black") +
  geom_text(
    aes(label = sig_label, y = D_UCL_95),
    vjust = -0.8,
    size = 3.5,
    color = "gray30"
  ) +
  scale_x_discrete(labels = label_parsed) +
  labs(
    x = NULL,
    y = expression(D == hat(theta)[A] - hat(theta)[B]),
    caption = "Each panel shows one pairwise genotype comparison. Segment = 95% permutation interval; point = observed difference."
  ) +
  facet_wrap(vars(Comparison), scales = "free_y", ncol = 2) +
  theme_clean_axes +
  minor_y_ticks

ggsave(paste0(out_prefix, "_permutation_test.png"),
       plot = p_perm, dpi = 400, width = 12, height = 12, bg = "white")

# ------------------------------------------------------------------------------
# 10. Console Output
# ------------------------------------------------------------------------------

cat("\n==========================================================================\n")
cat("   FINAL RESULTS - AGE-STAGE, TWO-SEX LIFE TABLE                          \n")
cat("==========================================================================\n\n")

cat("--- Point Estimates and Confidence Intervals ---\n\n")

table_ci <- comparison_ci %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  rename(
    Parameter  = Metric,
    Est_JDR    = Point_JDR,
    Perc_L_JDR = Perc_LCL_JDR,
    Perc_U_JDR = Perc_UCL_JDR,
    Est_GVT    = Point_GVT,
    Perc_L_GVT = Perc_LCL_GVT,
    Perc_U_GVT = Perc_UCL_GVT
  )

print(as.data.frame(table_ci), row.names = FALSE)

cat("\n--- Pairwise Real Permutation Tests: All Genotypes ---\n\n")

table_perm <- perm_results %>%
  mutate(across(where(is.numeric), ~sprintf("%.5f", .x))) %>%
  rename(
    Parameter   = Metric,
    D_observed  = D_obs,
    D_null_mean = D_null_mean,
    CI_L95      = D_LCL_95,
    CI_U95      = D_UCL_95,
    p_value     = p_value,
    `p<0.05`    = sig_005,
    `p<0.01`    = sig_001
  )

print(as.data.frame(table_perm), row.names = FALSE)

cat("\nProcessing completed. Revised tables and high-resolution figures saved.\n")


# ------------------------------------------------------------------------------
# 11. INTEGRATED lx/mx/lxmx FIGURE
# ------------------------------------------------------------------------------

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

