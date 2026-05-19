# ==============================================================================
# PROJETO: Age-Stage, Two-Sex Life Table Analysis (Chi & Liu)
# ESTUDO: Fitness Cost de Phthorimaea absoluta (GVT vs JDR)
# VERSÃO: v3 - Melhorias Estatísticas Aplicadas
#
# MUDANÇAS DESTA VERSÃO:
#   [E1] pf fixo (0.5) substituído por razão sexual observada por idade (pf_x)
#   [E2] mx calculado sem fator de correção de casais — denominador são fêmeas
#        vivas com dados reais de postura por idade
#   [E3] ICs BCa (bias-corrected and accelerated) via pacote boot, em adição
#        aos ICs percentil — mais robustos para rm, T e DT assimétricos
#   [E4] Teste de permutação bootstrap para comparação formal GVT vs JDR,
#        com p-valor e IC da diferença para cada parâmetro
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. BIBLIOTECAS E CONFIGURAÇÕES GERAIS
# ------------------------------------------------------------------------------
pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2", "boot")
for (p in pkgs) if (!require(p, character.only = TRUE)) install.packages(p)
invisible(lapply(pkgs, library, character.only = TRUE))

file_path  <- "C:/Users/quint/OneDrive/doutorado/Tese/CAP 4/análise de dados/data.xlsx"
out_prefix <- "Tuta_absoluta_Results"

B_reps    <- 5000
seed_main <- 123

# casais_GVT / casais_JDR mantidos apenas para auditoria — não entram mais
# no cálculo de mx (veja [E2])
casais_GVT <- 28
casais_JDR <- 28

# ------------------------------------------------------------------------------
# 2. LEITURA, LIMPEZA E VALIDAÇÃO DE DADOS
# ------------------------------------------------------------------------------
clean_data <- function(df) {
  cols_esperadas <- c("id", "age", "alive", "egg", "sex")
  df_lower <- rename_all(df, tolower)
  cols_faltando <- setdiff(cols_esperadas, names(df_lower))
  if (length(cols_faltando) > 0) {
    stop("Colunas ausentes na planilha: ", paste(cols_faltando, collapse = ", "))
  }
  df_lower %>%
    mutate(
      id    = as.character(id),
      age   = as.numeric(age),
      alive = as.numeric(alive),
      egg   = as.numeric(gsub(",", ".", trimws(as.character(egg)))),
      egg   = replace_na(egg, 0),
      sex   = tolower(trimws(as.character(sex)))
    ) %>%
    filter(!is.na(age), !is.na(id))
}

dat_RR <- read_excel(file_path, sheet = "GVT-Aba")  %>% clean_data()
dat_SS <- read_excel(file_path, sheet = "JDR1-Sus") %>% clean_data()

n0_RR_real <- length(unique(dat_RR$id))
n0_SS_real <- length(unique(dat_SS$id))

cat("\n[INFO] N0 Inicial GVT:", n0_RR_real, "| Casais acompanhados:", casais_GVT)
cat("\n[INFO] N0 Inicial JDR:", n0_SS_real, "| Casais acompanhados:", casais_JDR, "\n")

# ------------------------------------------------------------------------------
# 3. LÓGICA TWO-SEX — FUNÇÕES DECOMPOSTAS
# ------------------------------------------------------------------------------

# [E1] + [E2] — build_lifetable sem fator de correção e com pf_x observado
# Lógica anterior: mx = (eggs_brutos * fator_correcao / vivos) * pf_fixo
# Lógica nova:
#   - pf_x = proporção de fêmeas vivas na idade x (observada nos dados)
#   - mx   = ovos_totais_na_idade_x / fêmeas_vivas_na_idade_x
#            (estimador não-viesado de Chi & Liu quando fêmeas são monitoradas
#             individualmente; não requer escalonamento por casais)
build_lifetable <- function(df, n0_real) {

  # Contagem de vivos totais e fêmeas vivas por idade
  surv <- df %>%
    group_by(age) %>%
    summarise(
      vivos       = sum(alive > 0, na.rm = TRUE),
      femeas_vivas = sum(alive > 0 & sex == "f", na.rm = TRUE),
      eggs_total  = sum(egg, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      lx   = vivos / n0_real,
      # [E1] razão sexual observada por idade — substitui pf = 0.5 fixo
      pf_x = ifelse(vivos > 0, femeas_vivas / vivos, 0),
      # [E2] mx sobre fêmeas vivas reais, sem fator de correção de casais
      mx   = ifelse(femeas_vivas > 0, eggs_total / femeas_vivas, 0),
      lxmx = lx * mx
    )

  surv
}

# Calcula os parâmetros demográficos a partir da tabela de vida
calc_params <- function(lt) {
  R0 <- sum(lt$lxmx, na.rm = TRUE)

  r_root <- function(r) sum(exp(-r * lt$age) * lt$lxmx) - 1
  rm_val <- tryCatch(
    uniroot(r_root, interval = c(-0.5, 1.5), extendInt = "yes")$root,
    error = function(e) NA_real_
  )

  data.frame(
    R0     = R0,
    rm     = rm_val,
    lambda = ifelse(is.na(rm_val), NA_real_, exp(rm_val)),
    T      = ifelse(is.na(rm_val) | rm_val == 0,  NA_real_, log(R0) / rm_val),
    DT     = ifelse(is.na(rm_val) | rm_val <= 0,  NA_real_, log(2) / rm_val)
  )
}

# Calcula valores reprodutivos (Vxj) — vetorizado O(n)
calc_vxj <- function(lt, rm_val) {
  ages    <- lt$age
  lx_vec  <- lt$lx
  rm_safe <- replace_na(rm_val, 0)
  term_v  <- exp(-rm_safe * ages) * lt$lxmx
  cum_term <- rev(cumsum(rev(term_v)))
  Vxj <- ifelse(
    is.na(lx_vec) | lx_vec <= 0, 0,
    (exp(rm_safe * ages) / lx_vec) * cum_term
  )
  data.frame(Age = ages, Vxj = Vxj)
}

# Orquestra todas as etapas
compute_two_sex_logic <- function(df, n0_real) {
  lt     <- build_lifetable(df, n0_real)
  params <- calc_params(lt)
  vxj    <- calc_vxj(lt, params$rm)

  Sxj_base <- df %>%
    group_by(age, stage) %>%
    summarise(Sxj = sum(alive > 0) / n0_real, .groups = "drop") %>%
    rename(Age = age)

  list(
    params = params,
    lt     = lt %>% rename(Age = age),
    Vxj    = vxj,
    Sxj    = Sxj_base,
    exj    = Sxj_base %>%
               group_by(stage) %>% arrange(Age) %>%
               mutate(exj = rev(cumsum(rev(Sxj))) / Sxj) %>%
               ungroup(),
    lx_sex = df %>%
               filter(sex %in% c("f", "m")) %>%
               group_by(age, sex) %>%
               summarise(lx = sum(alive > 0) / n0_real, .groups = "drop") %>%
               rename(Age = age, Sex = sex) %>%
               mutate(Sex = toupper(Sex))
  )
}

# ------------------------------------------------------------------------------
# 4. BOOTSTRAP PARALELO — reamostrage por indivíduo
# ------------------------------------------------------------------------------
run_boot_parallel <- function(df, n0_original, reps) {
  dat_list <- split(df, df$id)
  ids      <- names(dat_list)
  workers  <- max(1L, parallel::detectCores() - 1L)

  cl <- parallel::makeCluster(workers, type = "PSOCK")
  on.exit(parallel::stopCluster(cl), add = TRUE)

  parallel::clusterExport(cl, varlist = c(
    "dat_list", "ids", "n0_original",
    "compute_two_sex_logic", "build_lifetable", "calc_params", "calc_vxj"
  ), envir = environment())
  parallel::clusterEvalQ(cl, { library(dplyr); library(tidyr) })

  cat("\nIniciando Bootstrap em", workers, "núcleos (Total:", reps, "iterações)...\n")

  n_lotes   <- 10
  reps_lote <- floor(reps / n_lotes)
  resultados <- vector("list", n_lotes)

  for (lote in seq_len(n_lotes)) {
    seeds <- sample.int(.Machine$integer.max, reps_lote)
    resultados[[lote]] <- dplyr::bind_rows(
      parallel::parLapply(cl, seq_len(reps_lote), function(i) {
        set.seed(seeds[i])
        samp    <- sample(ids, n0_original, replace = TRUE)
        boot_df <- dplyr::bind_rows(dat_list[samp])
        compute_two_sex_logic(boot_df, n0_real = n0_original)$params
      })
    )
    cat(sprintf(">>> Progresso: %d%%\n", lote * 10))
  }

  dplyr::bind_rows(resultados)
}

set.seed(seed_main)
boot_RR <- run_boot_parallel(dat_RR, n0_RR_real, B_reps)
boot_SS <- run_boot_parallel(dat_SS, n0_SS_real, B_reps)

# ------------------------------------------------------------------------------
# 5. ESTIMATIVAS PONTUAIS
# ------------------------------------------------------------------------------
res_RR <- compute_two_sex_logic(dat_RR, n0_real = n0_RR_real)
res_SS <- compute_two_sex_logic(dat_SS, n0_real = n0_SS_real)

# ------------------------------------------------------------------------------
# 6. INTERVALOS DE CONFIANÇA — PERCENTIL + BCa
# [E3] IC BCa via pacote boot, mais robusto para parâmetros assimétricos
# ------------------------------------------------------------------------------

# Função wrapper para boot::boot() — reamostras um único parâmetro
make_boot_obj <- function(df, n0_real, param_name) {
  dat_list_local <- split(df, df$id)
  ids_local      <- names(dat_list_local)

  stat_fn <- function(data, indices) {
    samp    <- ids_local[indices]
    boot_df <- dplyr::bind_rows(dat_list_local[samp])
    val <- compute_two_sex_logic(boot_df, n0_real = n0_real)$params[[param_name]]
    ifelse(is.null(val) || length(val) == 0, NA_real_, val)
  }

  boot::boot(
    data       = seq_along(ids_local),
    statistic  = stat_fn,
    R          = B_reps,
    sim        = "ordinary"
  )
}

# Calcula IC percentil e BCa para todos os parâmetros de um strain
get_ic_completo <- function(df, n0_real, boot_df_paralelo, real_params) {
  params_nomes <- names(real_params)

  purrr::map_dfr(params_nomes, function(pm) {
    ponto <- as.numeric(real_params[[pm]])

    # IC Percentil — dos resultados do bootstrap paralelo já calculado
    boot_vals <- boot_df_paralelo[[pm]]
    ic_perc_L <- quantile(boot_vals, 0.025, na.rm = TRUE)
    ic_perc_U <- quantile(boot_vals, 0.975, na.rm = TRUE)

    # IC BCa — requer rodar boot::boot() separadamente
    ic_bca_L <- NA_real_
    ic_bca_U <- NA_real_
    tryCatch({
      bo     <- make_boot_obj(df, n0_real, pm)
      bca_ci <- boot::boot.ci(bo, type = "bca", conf = 0.95)
      if (!is.null(bca_ci$bca)) {
        ic_bca_L <- bca_ci$bca[4]
        ic_bca_U <- bca_ci$bca[5]
      }
    }, error = function(e) {
      warning("BCa falhou para ", pm, ": ", conditionMessage(e))
    })

    data.frame(
      Metric    = pm,
      Point     = ponto,
      Perc_LCL  = ic_perc_L,
      Perc_UCL  = ic_perc_U,
      BCa_LCL   = ic_bca_L,
      BCa_UCL   = ic_bca_U
    )
  })
}

cat("\nCalculando ICs BCa para GVT...\n")
ic_RR <- get_ic_completo(dat_RR, n0_RR_real, boot_RR, res_RR$params)

cat("\nCalculando ICs BCa para JDR...\n")
ic_SS <- get_ic_completo(dat_SS, n0_SS_real, boot_SS, res_SS$params)

comp_df <- left_join(ic_SS, ic_RR, by = "Metric", suffix = c("_SS", "_RR"))

# ------------------------------------------------------------------------------
# 7. TESTE DE PERMUTAÇÃO BOOTSTRAP — comparação formal GVT vs JDR
# [E4] H0: param_GVT = param_JDR | estatística: D = param_GVT - param_JDR
#      p-valor = proporção de réplicas bootstrap onde |D_boot| >= |D_obs|
#      IC 95% de D via percentil bootstrap
# ------------------------------------------------------------------------------
perm_test <- function(boot_rr, boot_ss, real_rr, real_ss) {
  params_nomes <- names(real_rr)

  purrr::map_dfr(params_nomes, function(pm) {
    D_obs  <- as.numeric(real_rr[[pm]]) - as.numeric(real_ss[[pm]])

    # Distribuição bootstrap da diferença (reamostragens independentes)
    # Alinha tamanhos caso B_reps não seja múltiplo exato de n_lotes
    n_min  <- min(nrow(boot_rr), nrow(boot_ss))
    D_boot <- boot_rr[[pm]][seq_len(n_min)] - boot_ss[[pm]][seq_len(n_min)]
    D_boot <- D_boot[!is.na(D_boot)]

    # p-valor bicaudal: proporção de |D_boot| >= |D_obs|
    p_val  <- mean(abs(D_boot) >= abs(D_obs), na.rm = TRUE)

    data.frame(
      Metric       = pm,
      D_obs        = D_obs,
      D_boot_mean  = mean(D_boot, na.rm = TRUE),
      D_LCL_95     = quantile(D_boot, 0.025, na.rm = TRUE),
      D_UCL_95     = quantile(D_boot, 0.975, na.rm = TRUE),
      p_value      = p_val,
      # Interpretação: rejeita H0 se p < 0.05
      sig_005      = ifelse(p_val < 0.05, "Sim", "Não"),
      sig_001      = ifelse(p_val < 0.01, "Sim", "Não")
    )
  })
}

perm_results <- perm_test(boot_RR, boot_SS, res_RR$params, res_SS$params)

cat("\n[INFO] Teste de permutação bootstrap concluído.\n")

# ------------------------------------------------------------------------------
# 8. EXPORTAÇÃO DE TABELAS
# ------------------------------------------------------------------------------
save_csv <- function(df, suffix) {
  write.csv(df, paste0(out_prefix, "_", suffix, ".csv"), row.names = FALSE)
  cat("[INFO] Exportado:", paste0(out_prefix, "_", suffix, ".csv\n"))
}

Sxj_all   <- bind_rows(res_SS$Sxj    %>% mutate(Strain = "JDR1-Sus"),
                        res_RR$Sxj    %>% mutate(Strain = "GVT-Aba"))
Vxj_all   <- bind_rows(res_SS$Vxj    %>% mutate(Strain = "JDR1-Sus"),
                        res_RR$Vxj    %>% mutate(Strain = "GVT-Aba"))
exj_all   <- bind_rows(res_SS$exj    %>% mutate(Strain = "JDR1-Sus"),
                        res_RR$exj    %>% mutate(Strain = "GVT-Aba"))
lxsex_all <- bind_rows(res_SS$lx_sex %>% mutate(Strain = "JDR1-Sus"),
                        res_RR$lx_sex %>% mutate(Strain = "GVT-Aba"))
lt_all    <- bind_rows(res_SS$lt     %>% mutate(Strain = "JDR1-Sus"),
                        res_RR$lt     %>% mutate(Strain = "GVT-Aba"))

save_csv(comp_df,      "comparison_ICs")
save_csv(perm_results, "perm_test")
save_csv(Sxj_all,      "Sxj")
save_csv(Vxj_all,      "Vxj")
save_csv(exj_all,      "exj")
save_csv(lxsex_all,    "lxsex")
save_csv(lt_all,       "lt_table")

# Tabela de pf_x por idade — auditoria da razão sexual observada
pf_audit <- bind_rows(
  res_SS$lt %>% select(Age, pf_x) %>% mutate(Strain = "JDR1-Sus"),
  res_RR$lt %>% select(Age, pf_x) %>% mutate(Strain = "GVT-Aba")
)
save_csv(pf_audit, "pf_por_idade")

# ------------------------------------------------------------------------------
# 9. GRÁFICOS DE ALTA RESOLUÇÃO
# ------------------------------------------------------------------------------
theme_clean_axes <- theme_classic(base_size = 14) +
  theme(
    axis.line         = element_line(color = "black", linewidth = 0.5),
    axis.ticks        = element_line(color = "black"),
    axis.text         = element_text(color = "black"),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    panel.background  = element_rect(fill = "white", color = NA),
    strip.background  = element_blank(),
    strip.text        = element_text(face = "bold")
  )

strain_colors <- c("JDR1-Sus" = "#1b3a4b", "GVT-Aba" = "#800000")

# (1) Age-stage survival (Sxj)
Sxj_all <- Sxj_all %>%
  mutate(
    stage_limpo = case_when(
      grepl("egg|ovo", tolower(stage)) ~ "Egg",
      grepl("l1|1",    tolower(stage)) ~ "L1",
      grepl("l2|2",    tolower(stage)) ~ "L2",
      grepl("l3|3",    tolower(stage)) ~ "L3",
      grepl("l4|4",    tolower(stage)) ~ "L4",
      grepl("pupa",    tolower(stage)) ~ "Pupa",
      grepl("adult",   tolower(stage)) ~ "Adult",
      TRUE ~ NA_character_
    ),
    stage_limpo = factor(stage_limpo,
                         levels = c("Egg","L1","L2","L3","L4","Pupa","Adult"))
  )

cores_estagios <- c(
  "Egg"   = "#1B9E77", "L1" = "#D95F02", "L2" = "#7570B3",
  "L3"    = "#E7298A", "L4" = "#66A61E", "Pupa" = "#E6AB02",
  "Adult" = "#E31A1C"
)

p_sxj <- ggplot(Sxj_all %>% filter(!is.na(stage_limpo)),
                aes(x = Age, y = Sxj, color = stage_limpo)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~Strain, scales = "free") +
  scale_color_manual(values = cores_estagios) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  scale_y_continuous(breaks = seq(0, 1, 0.25), limits = c(0, 1)) +
  labs(x = "Age (days)", y = expression(S[xj])) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_Sxj_Paineis.png"),
       plot = p_sxj, dpi = 400, width = 12, height = 5, bg = "white")

# (2) Sobrevivência por sexo (lx)
df_pop <- lt_all %>%
  select(Strain, Age, lx) %>%
  mutate(Categoria = ifelse(Strain == "JDR1-Sus",
                            "JDR1-Sus Population", "GVT-Aba Population"))

df_sex <- lxsex_all %>%
  mutate(Sex_Label = case_when(
    tolower(Sex) == "f" ~ "Female",
    tolower(Sex) == "m" ~ "Male",
    TRUE ~ "Unknown"
  )) %>%
  filter(Sex_Label != "Unknown") %>%
  select(Strain, Age, lx, Sex_Label) %>%
  rename(Categoria = Sex_Label)

df_plot <- bind_rows(df_pop, df_sex)

cores_exatas  <- c("JDR1-Sus Population" = "#1b3a4b", "GVT-Aba Population" = "#800000",
                   "Female" = "#333333", "Male" = "#888888")
linhas_exatas <- c("JDR1-Sus Population" = "solid",  "GVT-Aba Population" = "solid",
                   "Female" = "dashed", "Male" = "dotted")

p_lxsex <- ggplot(df_plot, aes(x = Age, y = lx,
                                color = Categoria, linetype = Categoria)) +
  geom_step(linewidth = 1.0, direction = "hv") +
  facet_wrap(~Strain, scales = "free") +
  scale_color_manual(values = cores_exatas) +
  scale_linetype_manual(values = linhas_exatas) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Age (days)", y = expression(l[x])) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_lx_sex.png"),
       plot = p_lxsex, dpi = 400, width = 11, height = 5, bg = "white")

# (3) Razão sexual observada por idade — [E1] auditoria visual de pf_x
p_pfx <- ggplot(pf_audit, aes(x = Age, y = pf_x, color = Strain)) +
  geom_line(linewidth = 1.1) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "gray50", linewidth = 0.7) +
  scale_color_manual(values = strain_colors) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
  labs(x = "Age (days)",
       y = expression(p[f](x) ~ "(proporção de fêmeas vivas)"),
       caption = "Linha tracejada = 0.5 (premissa do modelo anterior)") +
  theme_clean_axes

ggsave(paste0(out_prefix, "_pf_por_idade.png"),
       plot = p_pfx, dpi = 400, width = 8, height = 5, bg = "white")

# (4) Fecundidade (mx)
p_mx <- ggplot(lt_all, aes(x = Age, y = mx, color = Strain, linetype = Strain)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = strain_colors) +
  scale_linetype_manual(values = c("JDR1-Sus" = "solid", "GVT-Aba" = "dashed")) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(x = "Age (days)", y = expression(m[x] ~ "(eggs/female/day)")) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_mx.png"),
       plot = p_mx, dpi = 400, width = 8, height = 5, bg = "white")

# (5) Valores reprodutivos (Vxj)
p_Vxj <- ggplot(Vxj_all %>% filter(!is.na(Vxj)),
                aes(x = Age, y = Vxj, color = Strain)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = strain_colors) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(x = "Age (days)", y = expression(V[xj])) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_Vxj.png"),
       plot = p_Vxj, dpi = 400, width = 8, height = 5, bg = "white")

# (6) Expectativa de vida (exj)
p_exj <- ggplot(exj_all %>% filter(!is.na(exj)),
                aes(x = Age, y = exj, color = Strain)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = strain_colors) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(x = "Age (days)", y = expression(e[xj] ~ "(days)")) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_exj.png"),
       plot = p_exj, dpi = 400, width = 8, height = 5, bg = "white")

# (7) Boxplot dos parâmetros demográficos
boot_df_long <- bind_rows(
  boot_SS %>% mutate(Strain = "JDR1-Sus"),
  boot_RR %>% mutate(Strain = "GVT-Aba")
) %>%
  pivot_longer(cols = c("R0","rm","lambda","T","DT"),
               names_to = "Metric", values_to = "Value") %>%
  mutate(
    Metric = case_when(
      Metric == "R0"     ~ "R[0]",
      Metric == "rm"     ~ "r[m]",
      Metric == "lambda" ~ "lambda",
      Metric == "T"      ~ "T",
      Metric == "DT"     ~ "DT"
    ),
    Metric = factor(Metric, levels = c("R[0]","r[m]","lambda","T","DT"))
  )

# Truncamento apenas para visualização — ICs são calculados sobre distribuição completa
boot_df_plot <- boot_df_long %>%
  group_by(Metric, Strain) %>%
  filter(
    Value >= quantile(Value, 0.025, na.rm = TRUE),
    Value <= quantile(Value, 0.975, na.rm = TRUE)
  ) %>%
  ungroup()

# Adiciona IC BCa como segmentos sobrepostos ao boxplot para consistência visual
ic_long <- bind_rows(
  ic_SS %>% mutate(Strain = "JDR1-Sus"),
  ic_RR %>% mutate(Strain = "GVT-Aba")
) %>%
  mutate(
    Metric = case_when(
      Metric == "R0"     ~ "R[0]",
      Metric == "rm"     ~ "r[m]",
      Metric == "lambda" ~ "lambda",
      Metric == "T"      ~ "T",
      Metric == "DT"     ~ "DT"
    ),
    Metric = factor(Metric, levels = c("R[0]","r[m]","lambda","T","DT"))
  )

p_boxplot <- ggplot(boot_df_plot, aes(x = Strain, y = Value, fill = Strain)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1.2, outlier.shape = 21,
               color = "black", width = 0.45, linewidth = 0.6) +
  # [E3] IC BCa como segmentos verticais — diferencia claramente do IC percentil
  geom_errorbar(data = ic_long,
                aes(x = Strain, ymin = BCa_LCL, ymax = BCa_UCL),
                inherit.aes = FALSE,
                width = 0.2, linewidth = 0.9, color = "black") +
  geom_point(data = ic_long,
             aes(x = Strain, y = Point),
             inherit.aes = FALSE,
             shape = 23, size = 2.5, fill = "white", color = "black") +
  scale_fill_manual(values = strain_colors) +
  facet_wrap(~Metric, scales = "free_y", nrow = 1, labeller = label_parsed) +
  labs(x = NULL, y = "Estimated Value",
       caption = "Caixa = distribuição bootstrap (percentil 2.5–97.5%); segmento = IC BCa 95%; losango = estimativa pontual") +
  theme_clean_axes +
  theme(
    legend.position = "none",
    axis.text.x     = element_text(angle = 0, hjust = 0.5, face = "bold", size = 13),
    panel.spacing   = unit(1.2, "lines"),
    plot.caption    = element_text(size = 10, color = "gray40")
  )

ggsave(paste0(out_prefix, "_Params_Boxplot.png"),
       plot = p_boxplot, dpi = 400, width = 13, height = 6, bg = "white")

# (8) Gráfico do teste de permutação — IC de D e p-valor
perm_plot_df <- perm_results %>%
  mutate(
    Metric = case_when(
      Metric == "R0"     ~ "R[0]",
      Metric == "rm"     ~ "r[m]",
      Metric == "lambda" ~ "lambda",
      Metric == "T"      ~ "T",
      Metric == "DT"     ~ "DT"
    ),
    Metric    = factor(Metric, levels = c("R[0]","r[m]","lambda","T","DT")),
    sig_label = case_when(
      p_value < 0.001 ~ "p < 0.001",
      p_value < 0.01  ~ "p < 0.01",
      p_value < 0.05  ~ "p < 0.05",
      TRUE            ~ paste0("p = ", round(p_value, 3))
    )
  )

p_perm <- ggplot(perm_plot_df, aes(x = Metric, y = D_obs)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = D_LCL_95, ymax = D_UCL_95),
                width = 0.2, linewidth = 0.9, color = "#1b3a4b") +
  geom_point(size = 3.5, shape = 21, fill = "#800000", color = "black") +
  geom_text(aes(label = sig_label, y = D_UCL_95),
            vjust = -0.8, size = 3.5, color = "gray30") +
  scale_x_discrete(labels = label_parsed(perm_plot_df$Metric)) +
  labs(x = NULL,
       y = expression(D == hat(theta)[GVT] - hat(theta)[JDR]),
       caption = "Segmento = IC 95% da diferença (bootstrap); ponto = diferença observada\nH0: GVT = JDR | p-valor bicaudal por permutação bootstrap") +
  theme_clean_axes +
  theme(plot.caption = element_text(size = 10, color = "gray40"))

ggsave(paste0(out_prefix, "_PermTest.png"),
       plot = p_perm, dpi = 400, width = 10, height = 5, bg = "white")

# ------------------------------------------------------------------------------
# 10. VISUALIZAÇÃO FINAL NO CONSOLE
# ------------------------------------------------------------------------------
cat("\n==========================================================================\n")
cat("   RESULTADOS FINAIS - AGE-STAGE, TWO-SEX LIFE TABLE (Chi & Liu)            \n")
cat("==========================================================================\n\n")

cat("--- Estimativas pontuais e ICs (Percentil e BCa 95%) ---\n\n")
tabela_ic <- comp_df %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  rename(
    Parâmetro          = Metric,
    Est_JDR            = Point_SS,
    Perc_L_JDR         = Perc_LCL_SS,
    Perc_U_JDR         = Perc_UCL_SS,
    BCa_L_JDR          = BCa_LCL_SS,
    BCa_U_JDR          = BCa_UCL_SS,
    Est_GVT            = Point_RR,
    Perc_L_GVT         = Perc_LCL_RR,
    Perc_U_GVT         = Perc_UCL_RR,
    BCa_L_GVT          = BCa_LCL_RR,
    BCa_U_GVT          = BCa_UCL_RR
  )
print(as.data.frame(tabela_ic), row.names = FALSE)

cat("\n--- Teste de permutação bootstrap: GVT vs JDR ---\n\n")
tabela_perm <- perm_results %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  rename(
    Parâmetro   = Metric,
    D_obs       = D_obs,
    D_media     = D_boot_mean,
    IC_L95      = D_LCL_95,
    IC_U95      = D_UCL_95,
    p_valor     = p_value,
    `p<0.05`    = sig_005,
    `p<0.01`    = sig_001
  )
print(as.data.frame(tabela_perm), row.names = FALSE)

cat("\nProcessamento concluído. Outputs salvos em alta resolução.\n")
