# =========================================================================
# ANÁLISE DE PESO PUPAL DE PHTHORIMAEA ABSOLUTA
# =========================================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(car)
library(emmeans)

# 1. IMPORTAÇÃO E TRATAMENTO DE DADOS -------------------------------------
# Caminho configurado com barras / (padrão do R para Windows)
caminho_arquivo <- "C:/Users/quint/OneDrive/doutorado/Tese/CAP 4/análise de dados/Age-Stage-Two-Sex-LifeTable-R-1/pupalw.xlsx"

dados <- read_excel(caminho_arquivo) %>%
  mutate(
    # Trata apóstrofos curvos/retos e remove espaços em branco extras
    pop = gsub("’|`", "'", trimws(as.character(pop))),
    sex = trimws(as.character(sex)),
    pupal_weight = as.numeric(gsub(",", ".", as.character(pupal_weight)))
  ) %>%
  filter(!is.na(pop) & !is.na(sex) & !is.na(pupal_weight)) %>%
  mutate(
    pop = factor(pop),
    sex = factor(sex)
  ) %>%
  droplevels()

cat("--- Níveis de População Encontrados ---\n")
print(table(dados$pop))

cat("\n--- Níveis de Sexo Encontrados ---\n")
print(table(dados$sex))

# 2. MODELO E ANOVA FATORIAL ----------------------------------------------
modelo <- lm(pupal_weight ~ pop * sex, data = dados)

cat("\n--- Teste de Normalidade dos Resíduos (Shapiro-Wilk) ---\n")
print(shapiro.test(residuals(modelo)))

cat("\n--- Teste de Homogeneidade de Variâncias (Levene) ---\n")
print(leveneTest(pupal_weight ~ pop * sex, data = dados))

cat("\n--- Tabela de ANOVA ---\n")
print(anova(modelo))

# 3. COMPARAÇÕES DE MÉDIAS (EMMEANS) --------------------------------------
cat("\n--- Comparação entre Populações Dentro de Cada Sexo ---\n")
print(pairs(emmeans(modelo, ~ pop | sex), adjust = "tukey"))

cat("\n--- Comparação entre Sexos Dentro de Cada População ---\n")
print(pairs(emmeans(modelo, ~ sex | pop), adjust = "tukey"))

# 4. TESTES NÃO-PARAMÉTRICOS (SEM WARNING DE TIES) ------------------------
cat("\n--- Testes Não-Paramétricos (Kruskal-Wallis) ---\n")
cat("Fêmeas:\n")
print(kruskal.test(pupal_weight ~ pop, data = filter(dados, sex == "F")))

cat("\nMachos:\n")
print(kruskal.test(pupal_weight ~ pop, data = filter(dados, sex == "M")))

cat("\n--- Comparação Par a Par Não-Paramétrica (Pairwise Wilcoxon) ---\n")
cat("Diferenças de População em Fêmeas:\n")
print(pairwise.wilcox.test(
  x = filter(dados, sex == "F")$pupal_weight,
  g = filter(dados, sex == "F")$pop,
  p.adjust.method = "bonferroni",
  exact = FALSE
))

cat("\nDiferenças de População em Machos:\n")
print(pairwise.wilcox.test(
  x = filter(dados, sex == "M")$pupal_weight,
  g = filter(dados, sex == "M")$pop,
  p.adjust.method = "bonferroni",
  exact = FALSE
))

# 5. GRÁFICO EXPLORATÓRIO -------------------------------------------------
cores_sexo <- c("F" = "#333333", "M" = "#888888")

p_boxplot <- ggplot(dados, aes(x = pop, y = pupal_weight, fill = sex)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA, color = "black", linewidth = 0.6) +
  geom_jitter(
    aes(color = sex),
    position    = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75),
    alpha       = 0.5,
    size        = 1.8,
    show.legend = FALSE
  ) +
  scale_fill_manual(values = cores_sexo, labels = c("Fêmea", "Macho")) +
  scale_color_manual(values = cores_sexo) +
  scale_x_discrete(drop = TRUE) +
  labs(x = "População / Cruzamento", y = "Peso pupal (mg)", fill = "Sexo:") +
  theme_classic(base_size = 14) +
  theme(
    axis.line       = element_line(color = "black", linewidth = 0.5),
    strip.text      = element_text(face = "bold"),
    legend.position = "top"
  )

ggsave("boxplot_peso_pupal_4pop.png", plot = p_boxplot, width = 9, height = 5.5, dpi = 400)

cat("\nAnálise executada com sucesso!\n")