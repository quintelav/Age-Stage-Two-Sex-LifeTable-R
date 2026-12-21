# If you use or adapt this script, please cite the repository:
# Quintela, V. (2026). Age-Stage, Two-Sex Life Table Analysis in R: A pipeline for demographic evaluation and fitness cost estimation in Phthorimaea absoluta. GitHub repository.
# https://github.com/quintelav/Age-Stage-Two-Sex-LifeTable-R
# See CITATION.cff for citation metadata.

# =========================================================================
# ANÁLISE DE PESO PUPAL DE PHTHORIMAEA ABSOLUTA
# =========================================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(car)
library(emmeans)

# Caminhos curtos do Windows evitam falhas de codificação do Rscript no locale C.
diretorio_script <- "C:/Users/quint/OneDrive/DOUTOR~1/Tese/CAP4~1/ANLISE~1/Age-Stage-Two-Sex-LifeTable-R-06112026"
diretorio_saida <- diretorio_script

# Cria a pasta de saída e evita que um PNG aberto/bloqueado interrompa
# as análises seguintes. Em caso de falha, tenta um nome alternativo e,
# por último, a pasta temporária do R.
dir.create(diretorio_saida, recursive = TRUE, showWarnings = FALSE)

salvar_com_fallback <- function(caminho, escritor) {
  dir.create(dirname(caminho), recursive = TRUE, showWarnings = FALSE)
  extensao <- tools::file_ext(caminho)
  base <- tools::file_path_sans_ext(basename(caminho))
  sufixo <- format(Sys.time(), "%Y%m%d_%H%M%S")
  caminho_alternativo <- file.path(
    dirname(caminho), paste0(base, "_", sufixo,
                             if (nzchar(extensao)) paste0(".", extensao) else "")
  )
  caminho_temporario <- file.path(
    tempdir(), paste0(base, "_", sufixo,
                      if (nzchar(extensao)) paste0(".", extensao) else "")
  )

  ultimo_erro <- NULL
  for (destino in unique(c(caminho, caminho_alternativo, caminho_temporario))) {
    resultado <- tryCatch({
      escritor(destino)
      NULL
    }, error = function(e) e)
    if (is.null(resultado)) {
      if (!identical(destino, caminho)) {
        message("Não foi possível gravar em ", caminho,
                "; arquivo salvo em: ", destino)
      }
      return(destino)
    }
    ultimo_erro <- resultado
  }

  warning("Falha ao salvar ", caminho, ". Último erro: ",
          conditionMessage(ultimo_erro), call. = FALSE)
  NA_character_
}

ler_excel_copia_temporaria <- function(caminho, leitor) {
  arquivo_temporario <- tempfile(fileext = ".xlsx")
  if (!file.copy(caminho, arquivo_temporario, overwrite = TRUE)) {
    stop("Não foi possível criar uma cópia temporária do arquivo: ", caminho)
  }
  on.exit(unlink(arquivo_temporario), add = TRUE)
  leitor(arquivo_temporario)
}

# 1. IMPORTAÇÃO E TRATAMENTO DE DADOS -------------------------------------
caminho_arquivo <- "C:/Users/quint/OneDrive/DOUTOR~1/Tese/CAP4~1/ANLISE~1/Age-Stage-Two-Sex-LifeTable-R-1/pupalw.xlsx"

if (!file.exists(caminho_arquivo)) {
  stop("Arquivo de dados não encontrado: ", caminho_arquivo)
}

dados <- ler_excel_copia_temporaria(
  caminho_arquivo,
  function(arquivo_temporario) read_excel(arquivo_temporario)
) %>%
  mutate(
    pop = gsub("’|`", "'", trimws(as.character(pop))),
    pop = dplyr::recode(pop, "F1I" = "F1'", "GVT-Abam" = "GVT-Aba"),
    sex = toupper(trimws(as.character(sex))),
    pupal_weight = as.numeric(gsub(",", ".", as.character(pupal_weight)))
  ) %>%
  filter(!is.na(pop) & !is.na(sex) & !is.na(pupal_weight)) %>%
  mutate(
    pop = factor(pop, levels = c("JDR1-Sus", "GVT-Aba", "F1", "F1'")),
    sex = factor(sex, levels = c("F", "M"))
  ) %>%
  droplevels()

if (nrow(dados) == 0) {
  stop("Nenhuma observação completa restou após a limpeza dos dados.")
}
if (nlevels(dados$pop) < 2) {
  stop("São necessárias pelo menos duas populações para comparar populações.")
}
if (nlevels(dados$sex) < 2) {
  stop("São necessários os dois sexos, codificados como F e M, para o modelo fatorial.")
}

sexos_invalidos <- setdiff(unique(dados$sex), c("F", "M"))
if (length(sexos_invalidos) > 0 || any(is.na(dados$sex))) {
  stop("A coluna 'sex' deve usar somente os códigos F e M. Verifique a planilha.")
}

tabela_grupos <- xtabs(~ pop + sex, data = dados)
if (any(tabela_grupos == 0)) {
  stop("O delineamento não está completamente cruzado: falta ao menos uma combinação população x sexo. Verifique a planilha antes da ANOVA fatorial.")
}

cat("--- Número de observações por população e sexo ---\n")
print(tabela_grupos)

# 2. MODELO E ANOVA FATORIAL ----------------------------------------------
# Contrastes soma-a-zero permitem testar efeitos principais e interação
# por ANOVA tipo III. Os efeitos principais representam médias marginais;
# interprete-os com cautela se a interação for significativa.
contrastes_originais <- options("contrasts")
options(contrasts = c("contr.sum", "contr.poly"))
modelo <- lm(pupal_weight ~ pop * sex, data = dados)

cat("\n--- Teste de normalidade dos resíduos (Shapiro-Wilk) ---\n")
if (length(residuals(modelo)) >= 3 && length(residuals(modelo)) <= 5000) {
  print(shapiro.test(residuals(modelo)))
} else {
  cat("Shapiro-Wilk não executado: requer entre 3 e 5000 resíduos.\n")
}

cat("\n--- Teste de homogeneidade de variâncias (Levene) ---\n")
print(leveneTest(pupal_weight ~ pop * sex, data = dados))

cat("\n--- ANOVA tipo III ---\n")
print(car::Anova(modelo, type = 3))

# Restaura os contrastes da sessão após ajustar o modelo.
options(contrasts = contrastes_originais$contrasts)

# 3. COMPARAÇÕES DE MÉDIAS (EMMEANS) --------------------------------------
cat("\n--- Comparação entre populações dentro de cada sexo ---\n")
print(pairs(emmeans(modelo, ~ pop | sex), adjust = "tukey"))

cat("\n--- Comparação entre sexos dentro de cada população ---\n")
print(pairs(emmeans(modelo, ~ sex | pop), adjust = "tukey"))

# 4. TESTES NÃO-PARAMÉTRICOS ----------------------------------------------
# Análises complementares por sexo; não testam a interação população x sexo.
cat("\n--- Testes não paramétricos por sexo (Kruskal-Wallis) ---\n")
for (s in c("F", "M")) {
  dados_sexo <- filter(dados, sex == s)
  cat("\nSexo", s, "\n")
  if (n_distinct(dados_sexo$pop) >= 2) {
    print(kruskal.test(pupal_weight ~ pop, data = dados_sexo))
  } else {
    cat("Teste não executado: menos de duas populações com observações.\n")
  }
}

cat("\n--- Comparações par a par não paramétricas (Wilcoxon) ---\n")
for (s in c("F", "M")) {
  dados_sexo <- filter(dados, sex == s)
  cat("\nDiferenças entre populações para sexo", s, ":\n")
  if (n_distinct(dados_sexo$pop) >= 2) {
    print(pairwise.wilcox.test(
      x = dados_sexo$pupal_weight,
      g = dados_sexo$pop,
      p.adjust.method = "bonferroni",
      exact = FALSE
    ))
  } else {
    cat("Teste não executado: menos de duas populações com observações.\n")
  }
}

# 5. GRÁFICO EXPLORATÓRIO -------------------------------------------------
cores_sexo <- c("F" = "#595959", "M" = "#A6A6A6")

p_boxplot <- ggplot(dados, aes(x = pop, y = pupal_weight, fill = sex)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, color = "black", linewidth = 0.6) +
  geom_jitter(
    aes(color = sex),
    position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75),
    alpha = 0.5,
    size = 1.8,
    show.legend = FALSE
  ) +
  scale_fill_manual(values = cores_sexo, breaks = c("F", "M"), labels = c("Female", "Male")) +
  scale_color_manual(values = cores_sexo, breaks = c("F", "M"), labels = c("Female", "Male")) +
  scale_x_discrete(limits = c("JDR1-Sus", "GVT-Aba", "F1", "F1'"), drop = TRUE) +
  labs(x = "Genotype", y = "Pupal weight (mg)", fill = "Sex:") +
  theme_classic(base_size = 14) +
  theme(
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.title = element_text(size = 14, face = "bold", color = "black"),
    axis.text = element_text(size = 14, face = "bold", color = "black"),
    strip.text = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_text(size = 12, face = "bold", color = "black"),
    legend.text = element_text(size = 12, color = "black"),
    plot.margin = margin(8, 12, 8, 8)
  )

arquivo_grafico <- file.path(diretorio_saida, "boxplot_peso_pupal_4pop.png")
arquivo_grafico <- salvar_com_fallback(
  arquivo_grafico,
  function(destino) ggsave(destino, plot = p_boxplot, width = 10, height = 6, dpi = 400)
)


# 6. SOBREVIVÊNCIA PUPAL, EMERGÊNCIA E TEMPO DE DESENVOLVIMENTO ----------
# A planilha registra os estágios como "Pupa" (também aceitamos "P").
# A sobrevivência pupal é estimada pela proporção de pupas que emergem como
# adultos. As pupas sem desfecho observado permanecem censuradas e são
# excluídas do denominador, em vez de serem classificadas como mortes.
# O tempo pupal é calculado somente para indivíduos que emergiram:
# idade da primeira observação como Adulto menos idade da primeira observação
# como Pupa. Assim, não se mistura desenvolvimento com tempo até mortalidade.

caminho_dados_life <- file.path(diretorio_script, "data_limpa.xlsx")

if (!file.exists(caminho_dados_life)) {
  stop("Arquivo de tabela de vida não encontrado: ", caminho_dados_life)
}

ordem_genotipos <- c("JDR1-Sus", "GVT-Aba", "F1", "F1I")
abas_disponiveis <- ler_excel_copia_temporaria(
  caminho_dados_life,
  readxl::excel_sheets
)
abas_faltantes <- setdiff(ordem_genotipos, abas_disponiveis)
if (length(abas_faltantes) > 0) {
  stop("A planilha não contém as abas esperadas: ", paste(abas_faltantes, collapse = ", "))
}

colunas_necessarias <- c("id", "age", "stage", "alive", "sex")
dados_estagios <- bind_rows(lapply(ordem_genotipos, function(genotipo_atual) {
  dados_aba <- ler_excel_copia_temporaria(
    caminho_dados_life,
    function(arquivo_temporario) read_excel(arquivo_temporario, sheet = genotipo_atual)
  )
  colunas_ausentes <- setdiff(colunas_necessarias, names(dados_aba))
  if (length(colunas_ausentes) > 0) {
    stop("Colunas ausentes na aba ", genotipo_atual, ": ", paste(colunas_ausentes, collapse = ", "))
  }
  dados_aba %>%
    transmute(
      genotipo = genotipo_atual,
      id = as.character(id),
      sexo = toupper(trimws(as.character(sex))),
      idade = as.numeric(age),
      estagio = toupper(trimws(as.character(stage))),
      alive = as.numeric(alive)
    )
}))

dados_estagios <- dados_estagios %>%
  group_by(genotipo, id) %>%
  mutate(
    n_sexos_identificados = n_distinct(sexo[!is.na(sexo) & sexo != ""]),
    sexo_individuo = if_else(
      n_sexos_identificados == 1L,
      first(sexo[!is.na(sexo) & sexo != ""]),
      sexo
    )
  ) %>%
  ungroup()

linhas_incompletas <- dados_estagios %>%
  filter(is.na(id) | id == "" | is.na(idade))
linhas_pupais_incompletas <- linhas_incompletas %>%
  filter(estagio %in% c("P", "PUPA"))
if (nrow(linhas_pupais_incompletas) > 0) {
  stop("Há registros pupais sem ID ou idade; confira data_limpa.xlsx antes da análise.")
}
if (nrow(linhas_incompletas) > 0) {
  message(nrow(linhas_incompletas), " linha(s) sem ID/idade e sem estágio foram excluídas; não são observações pupais válidas.")
  dados_estagios <- dados_estagios %>%
    filter(!is.na(id), id != "", !is.na(idade))
}

dados_pupa <- dados_estagios %>%
  mutate(
    e_pupa = estagio %in% c("P", "PUPA"),
    e_adulto = estagio %in% c("ADULT", "ADULTO")
  ) %>%
  group_by(genotipo, id, sexo_individuo) %>%
  filter(any(e_pupa)) %>%
  arrange(idade, .by_group = TRUE) %>%
  summarise(
    inicio_pupa = min(idade[e_pupa], na.rm = TRUE),
    idade_emergencia = {
      idades_adulto <- idade[e_adulto & idade >= min(idade[e_pupa], na.rm = TRUE)]
      if (length(idades_adulto) == 0) NA_real_ else min(idades_adulto, na.rm = TRUE)
    },
    ultimo_estagio = dplyr::last(estagio),
    ultimo_status = dplyr::last(alive),
    .groups = "drop"
  ) %>%
  mutate(
    desfecho = case_when(
      !is.na(idade_emergencia) ~ "Emergiu",
      ultimo_estagio %in% c("P", "PUPA") & ultimo_status == 0 ~ "Morreu na fase pupal",
      TRUE ~ "Censurada / sem desfecho observado"
    ),
    emergiu = as.integer(desfecho == "Emergiu"),
    duracao_pupal = if_else(
      emergiu == 1L,
      idade_emergencia - inicio_pupa,
      NA_real_
    ),
    genotipo = factor(genotipo, levels = ordem_genotipos)
  )

if (nrow(dados_pupa) == 0) {
  stop("Não foram encontrados indivíduos que chegaram ao estágio pupal.")
}

# Resumo de desfechos: sobrevivência pupal/emergência, mortalidade e censura.
resumo_pupal <- dados_pupa %>%
  group_by(genotipo) %>%
  summarise(
    pupas_observadas = n(),
    emergiram = sum(desfecho == "Emergiu"),
    morreram_na_pupa = sum(desfecho == "Morreu na fase pupal"),
    censuradas = sum(desfecho == "Censurada / sem desfecho observado"),
    n_desfecho_conhecido = emergiram + morreram_na_pupa,
    taxa_sobrevivencia_emergencia = if_else(
      n_desfecho_conhecido > 0,
      emergiram / n_desfecho_conhecido,
      NA_real_
    ),
    .groups = "drop"
  )

cat("\n--- Desfechos pupais por genótipo ---\n")
print(resumo_pupal)

# Comparação da probabilidade de emergência entre genótipos por regressão
# logística binomial. O efeito do genótipo é testado por razão de verossimilhanças.
dados_emergencia <- dados_pupa %>%
  filter(desfecho %in% c("Emergiu", "Morreu na fase pupal")) %>%
  droplevels()
if (n_distinct(dados_emergencia$genotipo) < 2) {
  stop("São necessários pelo menos dois genótipos com desfecho pupal conhecido.")
}
modelo_emergencia <- glm(emergiu ~ genotipo, data = dados_emergencia, family = binomial(link = "logit"))
cat("\n--- Efeito do genótipo sobre sobrevivência pupal / emergência (GLM binomial) ---\n")
print(car::Anova(modelo_emergencia, type = 2, test.statistic = "LR"))
cat("\n--- Comparações par a par de emergência (escala logit; ajuste de Tukey) ---\n")
print(pairs(emmeans(modelo_emergencia, ~ genotipo), adjust = "tukey"))

# Estimativas e IC 95% na escala de probabilidade para a figura.
grid_emergencia <- data.frame(genotipo = factor(ordem_genotipos, levels = ordem_genotipos))
pred_emergencia <- predict(modelo_emergencia, newdata = grid_emergencia, type = "link", se.fit = TRUE)
grid_emergencia <- grid_emergencia %>%
  mutate(
    probabilidade = plogis(pred_emergencia$fit),
    ic_inferior = plogis(pred_emergencia$fit - qnorm(0.975) * pred_emergencia$se.fit),
    ic_superior = plogis(pred_emergencia$fit + qnorm(0.975) * pred_emergencia$se.fit)
  ) %>%
  left_join(resumo_pupal %>% select(genotipo, n_desfecho_conhecido), by = "genotipo")

figura_emergencia <- ggplot(grid_emergencia, aes(x = genotipo, y = probabilidade)) +
  geom_errorbar(aes(ymin = ic_inferior, ymax = ic_superior), width = 0.15, linewidth = 0.7) +
  geom_point(size = 3, color = "#333333") +
  geom_text(aes(label = paste0("n = ", n_desfecho_conhecido)), vjust = 1.8, size = 3.5) +
  scale_x_discrete(limits = ordem_genotipos, labels = c("JDR1-Sus", "GVT-Aba", "F1", "F1'"), drop = FALSE) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(
    x = "Genotype",
    y = "Pupal survival / adult emergence (%)",
    title = "Pupal survival and adult emergence by genotype",
    subtitle = "Binomial GLM estimates with 95% CI; censored pupae excluded"
  ) +
  theme_classic(base_size = 13)

# Tempo de desenvolvimento pupal até a emergência: comparação não paramétrica.
dados_tempo_pupal <- dados_pupa %>%
  filter(desfecho == "Emergiu", is.finite(duracao_pupal)) %>%
  mutate(
    genotipo = factor(genotipo, levels = ordem_genotipos),
    sexo_individuo = factor(sexo_individuo, levels = c("F", "M"))
  ) %>%
  droplevels()

# Sexo ausente nao pode ser atribuido a Female/Male; manter esses casos nas analises gerais,
# mas exclui-los somente da figura estratificada por sexo e informar os registros.
dados_tempo_pupal_sem_sexo <- dados_tempo_pupal %>%
  filter(is.na(sexo_individuo))
if (nrow(dados_tempo_pupal_sem_sexo) > 0) {
  cat("\nEmergencias sem sexo registrado (excluidas somente da figura por sexo):\n")
  print(as.data.frame(dados_tempo_pupal_sem_sexo %>%
    transmute(genotipo, id, duracao_pupal)))
}
dados_tempo_pupal_plot <- dados_tempo_pupal %>%
  filter(!is.na(sexo_individuo)) %>%
  droplevels()

if (n_distinct(dados_tempo_pupal$genotipo) >= 2) {
  cat("\n--- Tempo pupal até emergência por genótipo (Kruskal-Wallis) ---\n")
  print(kruskal.test(duracao_pupal ~ genotipo, data = dados_tempo_pupal))
  cat("\n--- Comparações par a par do tempo pupal (Wilcoxon; ajuste de Bonferroni) ---\n")
  print(pairwise.wilcox.test(
    x = dados_tempo_pupal$duracao_pupal,
    g = dados_tempo_pupal$genotipo,
    p.adjust.method = "bonferroni",
    exact = FALSE
  ))
} else {
  cat("\nTempo pupal não comparado: menos de dois genótipos têm emergências observadas.\n")
}

# Distribuição do tempo pupal por genótipo e sexo.
cores_sexo_tempo <- c("F" = "#595959", "M" = "#A6A6A6")

figura_tempo_pupal <- ggplot(
  dados_tempo_pupal_plot,
  aes(x = genotipo, y = duracao_pupal, fill = sexo_individuo, color = sexo_individuo)
) +
  geom_violin(
    trim = TRUE,
    scale = "width",
    width = 0.78,
    alpha = 0.24,
    linewidth = 0.55,
    position = position_dodge(width = 0.82)
  ) +
  geom_point(
    aes(group = sexo_individuo),
    position = position_jitterdodge(jitter.width = 0.04, dodge.width = 0.82),
    alpha = 0.65,
    size = 1.8
  ) +
  scale_x_discrete(
    limits = ordem_genotipos,
    labels = c("JDR1-Sus", "GVT-Aba", "F1", "F1'"),
    drop = FALSE
  ) +
  scale_fill_manual(
    name = "Sex",
    values = cores_sexo_tempo,
    breaks = c("F", "M"),
    labels = c("Female", "Male")
  ) +
  scale_color_manual(
    name = "Sex",
    values = cores_sexo_tempo,
    breaks = c("F", "M"),
    labels = c("Female", "Male")
  ) +
  labs(
    x = "Genotype",
    y = "Pupal development time (days)"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 12, face = "bold", color = "black"),
    legend.text = element_text(size = 12, color = "black"),
    axis.title = element_text(size = 14, face = "bold", color = "black"),
    axis.text = element_text(size = 14, face = "bold", color = "black"),
    plot.margin = margin(8, 12, 8, 8)
  )

arquivo_figura_emergencia <- file.path(diretorio_saida, "sobrevivencia_pupal_emergencia_4_genotipos.png")
arquivo_figura_tempo <- file.path(diretorio_saida, "tempo_pupal_emergencia_4_genotipos.png")
arquivo_figura_emergencia <- salvar_com_fallback(
  arquivo_figura_emergencia,
  function(destino) ggsave(destino, plot = figura_emergencia, width = 8, height = 5.5, dpi = 400)
)
arquivo_figura_tempo <- salvar_com_fallback(
  arquivo_figura_tempo,
  function(destino) ggsave(destino, plot = figura_tempo_pupal, width = 10, height = 6, dpi = 400)
)
arquivo_resumo <- salvar_com_fallback(
  file.path(diretorio_saida, "resumo_desfechos_pupais_4_genotipos.csv"),
  function(destino) write.csv(resumo_pupal, destino, row.names = FALSE, na = "")
)
arquivo_dados <- salvar_com_fallback(
  file.path(diretorio_saida, "dados_individuais_pupais_4_genotipos.csv"),
  function(destino) write.csv(dados_pupa, destino, row.names = FALSE, na = "")
)

cat("\nFiguras e tabelas da análise pupal salvas em:\n", diretorio_saida, "\n")

cat("\nAnálise concluída. Todos os outputs foram salvos em:\n", diretorio_saida, "\n")
