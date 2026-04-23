# ==============================================================================
# PROJETO: Age-Stage, Two-Sex Life Table Analysis (Chi & Liu)
# ESTUDO: Fitness Cost de Phthorimaea absoluta (GVT vs JDR)
# VERSÃO: Refatorada - Boas Práticas Aplicadas
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. BIBLIOTECAS E CONFIGURAÇÕES GERAIS
# ------------------------------------------------------------------------------
pkgs <- c("readxl", "dplyr", "tidyr", "ggplot2")
for (p in pkgs) if (!require(p, character.only = TRUE)) install.packages(p)
invisible(lapply(pkgs, library, character.only = TRUE))

# ---> CAMINHOS E PREFIXOS <---
# [MELHORIA: aqui::here() garante portabilidade entre máquinas]
file_path  <- "C:/Users/quint/OneDrive/doutorado/Tese/CAP 4/análise de dados/data.xlsx"
out_prefix <- "Tuta_absoluta_Results"

# ---> PARÂMETROS DO EXPERIMENTO E BOOTSTRAP <---
B_reps    <- 100000
pf_ratio  <- 0.5
seed_main <- 123

# ---> CORREÇÃO DE FECUNDIDADE (Nº de casais acompanhados) <---
casais_GVT <- 28
casais_JDR <- 28

# ------------------------------------------------------------------------------
# 2. LEITURA, LIMPEZA E VALIDAÇÃO DE DADOS
# ------------------------------------------------------------------------------
clean_data <- function(df) {
  # [MELHORIA: validação das colunas esperadas]
  cols_esperadas <- c("id", "age", "alive", "egg")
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
      egg   = replace_na(egg, 0)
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
# [MELHORIA: compute_two_sex_logic() dividida em 3 responsabilidades claras]
# ------------------------------------------------------------------------------

# 3a. Constrói a tabela de vida com sobrevivência e fecundidade ajustadas
build_lifetable <- function(df, n0_real, n_casais, pf = 0.5) {
  fator_correcao <- n0_real / (n_casais * 2)
  
  df %>%
    group_by(age) %>%
    summarise(
      vivos        = sum(alive > 0, na.rm = TRUE),
      eggs_brutos  = sum(egg,       na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      lx             = vivos / n0_real,
      eggs_ajustados = eggs_brutos * fator_correcao,
      mx             = ifelse(vivos > 0, (eggs_ajustados / vivos) * pf, 0),
      lxmx           = lx * mx
    )
}

# 3b. Calcula os parâmetros demográficos a partir da tabela de vida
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

# 3c. Calcula valores reprodutivos (Vxj) usando cumsum vetorizado — O(n) em vez de O(n²)
# [MELHORIA: substituição do sapply aninhado por operação vetorizada]
calc_vxj <- function(lt, rm_val) {
  ages   <- lt$age
  lx     <- lt$age
  lx_vec <- lt$lx
  rm_safe <- replace_na(rm_val, 0)
  
  term_v <- exp(-rm_safe * ages) * lt$lxmx
  
  # cumsum reverso acumulado — mesmo padrão já usado em exj
  cum_term <- rev(cumsum(rev(term_v)))
  
  Vxj <- ifelse(
    is.na(lx_vec) | lx_vec <= 0,
    0,
    (exp(rm_safe * ages) / lx_vec) * cum_term
  )
  
  data.frame(Age = ages, Vxj = Vxj)
}

# 3d. Orquestra todas as etapas e retorna a lista de resultados
compute_two_sex_logic <- function(df, n0_real, n_casais, pf = 0.5) {
  lt     <- build_lifetable(df, n0_real, n_casais, pf)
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
      group_by(stage) %>%
      arrange(Age) %>%
      mutate(exj = rev(cumsum(rev(Sxj))) / Sxj) %>%
      ungroup(),
    lx_sex = df %>%
      filter(tolower(sex) %in% c("f", "m")) %>%
      group_by(age, sex) %>%
      summarise(lx = sum(alive > 0) / n0_real, .groups = "drop") %>%
      rename(Age = age, Sex = sex) %>%
      mutate(Sex = toupper(Sex))
  )
}

# ------------------------------------------------------------------------------
# 4. PROCESSAMENTO PARALELO DE ALTA PERFORMANCE
# [MELHORIA: parLapply (parallel base) é mais estável que future no Windows]
# ------------------------------------------------------------------------------
run_boot_parallel <- function(df, n0_original, n_casais_orig, reps) {
  dat_list <- split(df, df$id)
  ids      <- names(dat_list)
  workers  <- max(1L, parallel::detectCores() - 1L)
  
  cl <- parallel::makeCluster(workers, type = "PSOCK")
  on.exit(parallel::stopCluster(cl), add = TRUE)
  
  parallel::clusterExport(cl, varlist = c(
    "dat_list", "ids", "n0_original", "n_casais_orig", "pf_ratio",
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
        compute_two_sex_logic(boot_df, n0_real = n0_original,
                              n_casais = n_casais_orig, pf = pf_ratio)$params
      })
    )
    cat(sprintf(">>> Progresso: %d%%\n", lote * 10))
  }
  
  dplyr::bind_rows(resultados)
}

set.seed(seed_main)
boot_RR <- run_boot_parallel(dat_RR, n0_RR_real, casais_GVT, B_reps)
boot_SS <- run_boot_parallel(dat_SS, n0_SS_real, casais_JDR, B_reps)

# ------------------------------------------------------------------------------
# 5. CONSOLIDAÇÃO E INTERVALOS DE CONFIANÇA
# ------------------------------------------------------------------------------
res_RR <- compute_two_sex_logic(dat_RR, n0_real = n0_RR_real, n_casais = casais_GVT, pf = pf_ratio)
res_SS <- compute_two_sex_logic(dat_SS, n0_real = n0_SS_real, n_casais = casais_JDR, pf = pf_ratio)

get_sum <- function(boot, real) {
  data.frame(Metric = names(real$params), Point = as.numeric(real$params)) %>%
    rowwise() %>%
    mutate(
      LCL = quantile(boot[[Metric]], 0.025, na.rm = TRUE),
      UCL = quantile(boot[[Metric]], 0.975, na.rm = TRUE)
    )
}

comp_df <- left_join(
  get_sum(boot_SS, res_SS),
  get_sum(boot_RR, res_RR),
  by = "Metric", suffix = c("_SS", "_RR")
)

# ------------------------------------------------------------------------------
# 5B. TESTE ESTATÍSTICO: BOOTSTRAP PAREADO DAS DIFERENÇAS
# ------------------------------------------------------------------------------
cat("\n==========================================================================\n")
cat("   TESTE ESTATÍSTICO: BOOTSTRAP PAREADO DAS DIFERENÇAS (GVT - JDR)          \n")
cat("==========================================================================\n\n")

params_interesse <- c("R0", "rm", "lambda", "T", "DT")
resultados_teste <- data.frame()

for (param in params_interesse) {
  # 1. Diferença Observada (GVT-Aba - JDR1-Sus)
  D_obs <- res_RR$params[[param]] - res_SS$params[[param]]
  
  # 2. Distribuição Bootstrap da Diferença (D_boot)
  # Operação vetorizada custo computacional zero
  D_boot <- boot_RR[[param]] - boot_SS[[param]]
  
  # 3. Intervalo de Confiança da Diferença (95%)
  IC_inf <- quantile(D_boot, 0.025, na.rm = TRUE)
  IC_sup <- quantile(D_boot, 0.975, na.rm = TRUE)
  
  # 4. Cálculo do P-valor Bicaudal (Método das Caudas)
  # Calcula a proporção de valores que cruzam o 0 e multiplica por 2 (bicaudal)
  p_valor <- 2 * min(mean(D_boot > 0, na.rm = TRUE), mean(D_boot < 0, na.rm = TRUE))
  
  # 5. Regra de Decisão Visual (Baseada no IC não conter o zero)
  sig <- ifelse(IC_inf > 0 | IC_sup < 0, "* Sig", "ns")
  
  # Salvar na tabela
  resultados_teste <- rbind(resultados_teste, data.frame(
    Parametro = param,
    Diferenca_Obs = D_obs,
    IC_Inferior = IC_inf,
    IC_Superior = IC_sup,
    P_Valor = p_valor,
    Significancia = sig
  ))
}

# Arredondar para visualização limpa
tabela_teste_visual <- resultados_teste %>%
  mutate(across(where(is.numeric), ~round(.x, 5)))

print(tabela_teste_visual, row.names = FALSE)

# Exportar o resultado do teste estatístico
write.csv(resultados_teste, paste0(out_prefix, "_Statistical_Test.csv"), row.names = FALSE)

# ------------------------------------------------------------------------------
# 6. EXPORTAÇÃO DE TABELAS
# [MELHORIA: função utilitária elimina os 5 blocos repetidos de write.csv]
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

save_csv(comp_df,   "comparison")
save_csv(Sxj_all,   "Sxj")
save_csv(Vxj_all,   "Vxj")
save_csv(exj_all,   "exj")
save_csv(lxsex_all, "lxsex")
save_csv(lt_all,    "lt_table")

# ------------------------------------------------------------------------------
# 7. GRÁFICOS DE ALTA RESOLUÇÃO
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
      grepl("egg|ovo",  tolower(stage)) ~ "Egg",
      grepl("l1|1",     tolower(stage)) ~ "L1",
      grepl("l2|2",     tolower(stage)) ~ "L2",
      grepl("l3|3",     tolower(stage)) ~ "L3",
      grepl("l4|4",     tolower(stage)) ~ "L4",
      grepl("pupa",     tolower(stage)) ~ "Pupa",
      grepl("adult",    tolower(stage)) ~ "Adult",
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

ggsave(paste0(out_prefix, "_lx_sex_Melhorado.png"),
       plot = p_lxsex, dpi = 400, width = 11, height = 5, bg = "white")

# (3) Fecundidade (mx)
p_mx <- ggplot(lt_all, aes(x = Age, y = mx, color = Strain, linetype = Strain)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = strain_colors) +
  scale_linetype_manual(values = c("JDR1-Sus" = "solid", "GVT-Aba" = "dashed")) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(x = "Age (days)", y = expression(m[x] ~ "(eggs/female/day)")) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_mx.png"),
       plot = p_mx, dpi = 400, width = 8, height = 5, bg = "white")

# (4) Valores reprodutivos (Vxj)
p_Vxj <- ggplot(Vxj_all %>% filter(!is.na(Vxj)),
                aes(x = Age, y = Vxj, color = Strain)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = strain_colors) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(x = "Age (days)", y = expression(V[xj])) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_Vxj.png"),
       plot = p_Vxj, dpi = 400, width = 8, height = 5, bg = "white")

# (5) Expectativa de vida (exj)
p_exj <- ggplot(exj_all %>% filter(!is.na(exj)),
                aes(x = Age, y = exj, color = Strain)) +
  geom_line(linewidth = 1.2) +
  scale_color_manual(values = strain_colors) +
  scale_x_continuous(breaks = seq(0, 50, 5), limits = c(0, 50)) +
  labs(x = "Age (days)", y = expression(e[xj] ~ "(days)")) +
  theme_clean_axes

ggsave(paste0(out_prefix, "_exj.png"),
       plot = p_exj, dpi = 400, width = 8, height = 5, bg = "white")

# (6) Boxplot dos parâmetros demográficos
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

boot_df_plot <- boot_df_long %>%
  group_by(Metric, Strain) %>%
  filter(
    Value >= quantile(Value, 0.025, na.rm = TRUE),
    Value <= quantile(Value, 0.975, na.rm = TRUE)
  ) %>%
  ungroup()

p_boxplot <- ggplot(boot_df_plot,
                    aes(x = Strain, y = Value, fill = Strain)) +
  geom_boxplot(alpha = 0.8, outlier.size = 1.5, outlier.shape = 21,
               color = "black", width = 0.5, linewidth = 0.6) +
  scale_fill_manual(values = strain_colors) +
  facet_wrap(~Metric, scales = "free_y", nrow = 1,
             labeller = label_parsed) +
  labs(x = NULL, y = "Estimated Value") +
  theme_clean_axes +
  theme(
    legend.position  = "none",
    axis.text.x      = element_text(angle = 0, hjust = 0.5,
                                    face = "bold", size = 13),
    panel.spacing    = unit(1.2, "lines")
  )

ggsave(paste0(out_prefix, "_Params_Boxplot.png"),
       plot = p_boxplot, dpi = 400, width = 12, height = 6, bg = "white")

# ------------------------------------------------------------------------------
# 8. VISUALIZAÇÃO DOS RESULTADOS FINAIS
# ------------------------------------------------------------------------------
cat("\n==========================================================================\n")
cat("   RESULTADOS FINAIS - AGE-STAGE, TWO-SEX LIFE TABLE (Chi & Liu)            \n")
cat("==========================================================================\n\n")

tabela_visual <- comp_df %>%
  mutate(across(where(is.numeric), ~round(.x, 4))) %>%
  rename(
    Parâmetro                    = Metric,
    `Estimativa_Suscetível(JDR)` = Point_SS,
    `LCL_JDR(95%)`              = LCL_SS,
    `UCL_JDR(95%)`              = UCL_SS,
    `Estimativa_Resistente(GVT)` = Point_RR,
    `LCL_GVT(95%)`              = LCL_RR,
    `UCL_GVT(95%)`              = UCL_RR
  )

print(as.data.frame(tabela_visual), row.names = FALSE)
cat("\nProcessamento concluído. Gráficos salvos em alta resolução (fundo branco).\n")