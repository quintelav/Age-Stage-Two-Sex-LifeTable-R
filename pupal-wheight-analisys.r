# If you use or adapt this script, please cite the repository:
# Quintela, V. (2026). Age-Stage, Two-Sex Life Table Analysis in R: A pipeline for demographic evaluation and fitness cost estimation in Phthorimaea absoluta. GitHub repository.
# https://github.com/quintelav/Age-Stage-Two-Sex-LifeTable-R
# See CITATION.cff for citation metadata.

# =========================================================================
# ANÁLISE DE PESO PUPAL DE PHTHORIMAEA ABSOLUTA (COM PARENTAIS, F1 E F1')
# =========================================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(car)
library(emmeans)

# 1. IMPORTAÇÃO E TRATAMENTO DE DADOS -------------------------------------
caminho_arquivo <- "/home/vitorquintelas/projects/Age-Stage-Two-Sex-LifeTable-R/pupalw.xlsx"
dados <- read_excel(caminho_arquivo) %>%
  # Detecta e padroniza a coluna de peso caso venha como 'weight' ou 'pupal_weight'
  rename_with(~ "pupal_weight", any_of(c("weight", "peso", "peso_pupal", "pupal_w"))) %>%
  mutate(
    # 1. Tratamento da coluna de População (Preserva e padroniza F1 e F1')
    pop = trimws(as.character(pop)),
    pop = gsub("[’`′]", "'", pop),                # Padroniza variações do apóstrofo em F1'
    pop = ifelse(pop == "F1_linha", "F1'", pop),  # Mapeia 'F1_linha' para 'F1'' se necessário
    
    # 2. Tratamento da coluna de Sexo
    sex = trimws(as.character(sex)),
    
    # 3. Conversão robusta de peso para numérico (trata notação científica 'E-3' e vírgulas)
    pupal_weight = trimws(as.character(pupal_weight)),
    pupal_weight = gsub(",", ".", pupal_weight),
    pupal_weight = as.numeric(pupal_weight)
  ) %>%
  # Filtra apenas registros válidos e conhecidos
  filter(!is.na(pop) & !is.na(sex) & !is.na(pupal_weight)) %>%
  filter(sex %in% c("F", "M")) %>%
  mutate(
    pop = factor(pop),
    sex = factor(sex)
  ) %>%
  droplevels()

cat("--- Níveis de População Encontrados (Parentais e Híbridos) ---\n")
print(table(dados$pop))

cat("\n--- Níveis de Sexo Encontrados ---\n")
print(table(dados$sex))

# 2. MODELO E ANOVA FATORIAL ----------------------------------------------
modelo <- lm(pupal_weight ~ pop * sex, data = dados)

cat("\n--- Teste de Normalidade dos Resíduos (Shapiro-Wilk) ---\n")
print(shapiro.test(residuals(modelo)))

cat("\n--- Teste de Homogeneidade de Variâncias (Levene) ---\n")
print(leveneTest(pupal_weight ~ pop * sex, data = dados))

cat("\n--- Tabela de ANOVA Fatorial ---\n")
print(anova(modelo))

# 3. COMPARAÇÕES DE MÉDIAS (EMMEANS / TUKEY) ------------------------------
cat("\n--- Médias Estimadas por População e Sexo ---\n")
medias <- emmeans(modelo, ~ pop * sex)
print(medias)

cat("\n--- Comparação entre Populações Dentro de Cada Sexo (Tukey) ---\n")
print(pairs(emmeans(modelo, ~ pop | sex), adjust = "tukey"))

cat("\n--- Comparação entre Sexos Dentro de Cada População (Tukey) ---\n")
print(pairs(emmeans(modelo, ~ sex | pop), adjust = "tukey"))

# 4. TESTES NÃO-PARAMÉTRICOS (PARA MÚLTIPLOS GRUPOS) ---------------------
cat("\n--- Testes Não-Paramétricos (Kruskal-Wallis) ---\n")
cat("Fêmeas:\n")
print(kruskal.test(pupal_weight ~ pop, data = filter(dados, sex == "F")))

cat("\nMachos:\n")
print(kruskal.test(pupal_weight ~ pop, data = filter(dados, sex == "M")))

cat("\n--- Comparação Par a Par Não-Paramétrica (Pairwise Wilcoxon) ---\n")
cat("Diferenças entre Populações nas Fêmeas:\n")
print(pairwise.wilcox.test(
  x = filter(dados, sex == "F")$pupal_weight,
  g = filter(dados, sex == "F")$pop,
  p.adjust.method = "bonferroni",
  exact = FALSE
))

cat("\nDiferenças entre Populações nos Machos:\n")
print(pairwise.wilcox.test(
  x = filter(dados, sex == "M")$pupal_weight,
  g = filter(dados, sex == "M")$pop,
  p.adjust.method = "bonferroni",
  exact = FALSE
))

cat("\nAnálise executada com sucesso!\n")