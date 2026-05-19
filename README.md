# 🐛 Age‑Stage, Two‑Sex Life Table (Chi & Liu)  
### Análise Demográfica e Custo de Adaptação (Fitness Cost) em *Phthorimaea absoluta*

![R](https://img.shields.io/badge/R-4.3.0-276DC3?style=for-the-badge&logo=r&logoColor=white)
![Language](https://img.shields.io/badge/Language-R-blue?style=for-the-badge)
![License](https://img.shields.io/badge/License-MIT-green?style=for-the-badge)
![Version](https://img.shields.io/badge/Version-v3.0-orange?style=for-the-badge)
![DOI](https://img.shields.io/badge/DOI-pending-lightgrey?style=for-the-badge)

Este repositório contém um **pipeline estatístico completo em R** para análise demográfica baseada na **Tabela de Vida Idade‑Estágio para Ambos os Sexos** (*Age‑Stage, Two‑Sex Life Table*), conforme Chi & Liu (1985) e Chi (1988).  
O objetivo é quantificar o **custo de adaptação (fitness cost)** associado à resistência a inseticidas em *Phthorimaea absoluta*, comparando:

- **JDR1‑Sus** (suscetível)  
- **GVT‑Aba** (resistente)

O script implementa **melhorias estatísticas avançadas**, incluindo ICs BCa, permutação bootstrap e cálculo de fecundidade corrigido.

---

## ✨ Principais Melhorias Implementadas (v3)

### 🔹 [E1] Razão sexual observada por idade (pf_x)  
Estimativa direta da proporção de fêmeas vivas em cada idade.

### 🔹 [E2] Fecundidade (mx) sem fator de correção de casais  
mx = ovos_totais / fêmeas_vivas — estimador não‑viesado recomendado por Chi & Liu.

### 🔹 [E3] Intervalos de Confiança BCa (Bias‑Corrected and Accelerated)  
Mais robustos para distribuições assimétricas (rm, T, DT).

### 🔹 [E4] Teste de Permutação Bootstrap (GVT vs JDR)  
Inclui:
- diferença observada (D_obs)  
- IC 95%  
- p‑valor bicaudal  
- indicação de significância  

### 🔹 Processamento Paralelo  
Bootstrap distribuído em múltiplos núcleos via `parallel::parLapply`.

### 🔹 Gráficos High‑Resolution (400 DPI)  
Estética *ready‑to‑publish* com tema limpo e padronizado.

---

## ⚙️ Dependências

O script instala automaticamente:

- `readxl`
- `dplyr`
- `tidyr`
- `ggplot2`
- `boot`
- `parallel`

---

## 📂 Estrutura Esperada do Arquivo Excel

O arquivo `.xlsx` deve conter **duas abas**:

1. `GVT-Aba` — população resistente  
2. `JDR1-Sus` — população suscetível  

### Colunas obrigatórias:

| id | age | stage | alive | egg | sex |
|----|-----|--------|--------|------|------|

**Regras importantes:**

- `alive`: 1 = vivo, 0 = morto  
- `egg`: ovos produzidos **naquele dia**  
- `sex`: F/M apenas para adultos  
- `id`: identificador único  

---

## 🚀 Como Executar o Script

### 1. Defina o caminho do arquivo e o prefixo dos outputs


- `file_path  <- "C:/Users/.../data.xlsx"`
- `out_prefix <- "Tuta_absoluta_Results"`

--- 

### 📊 Outputs Gerados
Todos os arquivos são salvos automaticamente na pasta do projeto.

📁 Tabelas (.csv)
*_comparison_ICs.csv

*_perm_test.csv

*_lt_table.csv

*_Sxj.csv, *_Vxj.csv, *_exj.csv, *_lxsex.csv

*_pf_por_idade.csv

### 🖼️ Gráficos (.png)
*_Sxj_Paineis.png

*_lx_sex.png

*_pf_por_idade.png

*_mx.png

*_Vxj.png

*_exj.png

*_Params_Boxplot.png

*_PermTest.png

### 🔄 Fluxograma da Análise
flowchart TD

A[Importação do Excel] --> B[Limpeza e Validação dos Dados]
B --> C[Cálculo da Tabela de Vida<br>Age‑Stage, Two‑Sex]
C --> D[Estimativas Pontuais<br>R0, rm, λ, T, DT]
D --> E[Bootstrap Paralelo<br>5000 iterações]
E --> F[Intervalos de Confiança<br>Percentil + BCa]
F --> G[Teste de Permutação<br>GVT vs JDR]
G --> H[Exportação de Tabelas]
G --> I[Geração de Gráficos High‑Res]
H --> J[Resultados Finais]
I --> J

### 📚 Como Citar Este Repositório
Quintela, V. (2026). Age‑Stage, Two‑Sex Life Table Analysis in R:
A pipeline for demographic evaluation and fitness cost estimation in
Phthorimaea absoluta. GitHub repository.
https://github.com/quintelav/Age-Stage-Two-Sex-LifeTable-R

### 📚 Referências Científicas
Chi, H., & Liu, H. (1985). Two new methods for the study of insect population ecology. Bulletin of the Institute of Zoology, Academia Sinica, 24(2), 225–240.

Chi, H. (1988). Life‑table analysis incorporating both sexes and variable development rates among individuals. Environmental Entomology, 17(1), 26–34.