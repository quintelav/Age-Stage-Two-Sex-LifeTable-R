# 🐛 Age-Stage, Two-Sex Life Table
### Análise Demográfica e Custo de Adaptação (Fitness Cost) em *Phthorimaea absoluta*

![R](https://img.shields.io/badge/R-4.5.2-276DC3?style=for-the-badge&logo=r&logoColor=white)
![Language](https://img.shields.io/badge/Language-R-blue?style=for-the-badge)
![License](https://img.shields.io/badge/License-MIT-green?style=for-the-badge)
![Version](https://img.shields.io/badge/Version-v4.0-orange?style=for-the-badge)
![DOI](https://img.shields.io/badge/DOI-pending-lightgrey?style=for-the-badge)

Este repositório contém um **pipeline estatístico completo em R** para análise demográfica baseada na **Tabela de Vida Idade-Estágio para Ambos os Sexos** (*Age-Stage, Two-Sex Life Table*), conforme Chi & Liu (1985) e Chi (1988).

O objetivo é quantificar o **custo de adaptação (fitness cost)** associado à resistência a inseticidas em *Phthorimaea absoluta*, comparando:

- **JDR1-Sus** (suscetível)
- **GVT-Aba** (resistente)

O script implementa melhorias estatísticas, incluindo **bootstrap percentil por indivíduo**, **permutação real paralelizada entre populações** e **correção da contribuição reprodutiva usada nos parâmetros demográficos**.

---

## ✨ Principais Melhorias Implementadas

### 🔹 [E1] Razão sexual observada por idade (`pf_x`)

Estimativa direta da proporção de fêmeas vivas em cada idade, usada como diagnóstico da estrutura sexual ao longo do tempo.

### 🔹 [E2] Correção da contribuição reprodutiva (`lxmx`)

A fecundidade diária por fêmea viva é mantida como:


``mx = ovos_totais / fêmeas_vivas``

para fins descritivos e gráficos.

Entretanto, para o cálculo de R0, rm, lambda, T e DT, a contribuição populacional foi corrigida para:

``lxmx = ovos_totais / N0``

Essa alteração evita superestimar a reprodução ao multiplicar sobrevivência total, machos + fêmeas, por fecundidade específica de fêmeas.

### 🔹 [E3] Intervalos de Confiança por Bootstrap Percentil
Os intervalos de confiança são estimados por bootstrap percentil com reamostragem por indivíduo.

Os ICs BCa foram removidos da rotina principal, pois aumentavam muito o tempo de processamento e não eram essenciais para a interpretação final dos parâmetros demográficos.

### 🔹 [E4] Teste de Permutação Real entre GVT-Aba e JDR1-Sus
O teste de comparação entre populações foi atualizado para uma permutação real dos rótulos dos indivíduos sob a hipótese nula:

H0: GVT-Aba = JDR1-Sus

O teste gera:

diferença observada (D_obs);
média da distribuição nula (D_null_mean);
intervalo nulo de 95%;
p-valor bicaudal;
indicação de significância.
🔹 Processamento Paralelo
Tanto o bootstrap quanto o teste de permutação são executados em múltiplos núcleos via `parallel

``::parLapply``
`, reduzindo o tempo de processamento.

🔹 Figuras Padronizadas em Inglês
Todos os eixos, legendas, captions e nomes dos gráficos foram padronizados em inglês.

🔹 exj como Aproximação Descritiva
A expectativa de vida estágio-específica foi mantida como uma aproximação descritiva (exj_approx), pois o cálculo completo de e_xj exigiria modelagem detalhada das transições entre estágios.

⚙️ Dependências
O script utiliza:

``readxl``
``dplyr``
``tidyr``
``ggplot2``
``purrr``
``parallel``
O pacote boot não é mais necessário na versão sem ICs BCa.

📂 Estrutura Esperada do Arquivo Excel
O arquivo .xlsx deve conter duas abas:

GVT-Aba — população resistente
JDR1-Sus — população suscetível
Colunas obrigatórias
id	age	stage	alive	egg	sex
Regras importantes
alive: 1 = vivo, 0 = morto
egg: ovos produzidos naquele dia
sex: F/M apenas para adultos; fases imaturas podem ficar sem sexo definido
id: identificador único do indivíduo
age: idade em dias
stage: estágio de desenvolvimento

### 🚀 Como Executar o Script
1. Defina o caminho do arquivo e o prefixo dos outputs

``file_path  <- "C:/Users/.../data.xlsx"``
``out_prefix <- "Tuta_absoluta_Results_revised"``

2. Defina o número de reamostragens
Para testes rápidos:

``B_reps <- 1000``
``B_perm <- 1000``

Para análise final:

``B_reps <- 5000``
``B_perm <- 5000``

3. Execute o script completo no R
Os arquivos .csv e .png serão salvos automaticamente na pasta de execução.

3. Execute o script completo no R
Os arquivos .csv e .png serão salvos automaticamente na pasta de execução.

### 📊 Outputs Gerados
Todos os arquivos são salvos automaticamente na pasta de execução do script.

📁 Tabelas (.csv)
*_confidence_intervals.csv
Estimativas pontuais e ICs 95% por bootstrap percentil.

*_permutation_test.csv
Resultado da permutação real entre GVT-Aba e JDR1-Sus.

*_life_table.csv
Tabela de vida com lx, mx, lxmx, pf_x e contagens por idade.

*_Sxj.csv
Sobrevivência idade-estágio.

*_Vx.csv
Valor reprodutivo idade-específico.

*_exj_approx.csv
Aproximação descritiva da expectativa de vida por estágio.

*_lx_by_sex.csv
Sobrevivência por sexo.

*_pf_by_age.csv
Proporção de fêmeas vivas por idade.

🖼️ Gráficos (.png)
*_Sxj_panels.png
*_lx_by_sex.png
*_pf_by_age.png
*_mx.png
*_Vx.png
*_exj_approx.png
*_parameters_boxplot.png
*_permutation_test.png

🔄 Fluxograma da Análise


```mermaid
flowchart TD

A[Import Excel file] --> B[Data cleaning and validation]
B --> C[Age-Stage, Two-Sex life table]
C --> D[Point estimates: R0, rm, lambda, T, DT]
D --> E[Parallel bootstrap by individual]
E --> F[95% percentile confidence intervals]
D --> G[Parallel real permutation test]
F --> H[Export tables]
G --> H
F --> I[Generate high-resolution figures]
G --> I
H --> J[Final results]
I --> J
```
### 📌 Interpretação dos Principais Parâmetros
R0: taxa líquida de reprodução. Valores maiores indicam maior produção reprodutiva acumulada.
rm: taxa intrínseca de crescimento. Valores maiores indicam maior potencial de crescimento populacional.
lambda: taxa finita de aumento. Valores acima de 1 indicam crescimento populacional.
T: tempo médio de geração.
DT: tempo de duplicação populacional. Valores maiores indicam crescimento mais lento.
A comparação entre GVT-Aba e JDR1-Sus é feita pela diferença:

D = parâmetro_GVT - parâmetro_JDR

Valores negativos para R0, rm e lambda indicam menor desempenho demográfico de GVT-Aba.
Valores positivos para DT indicam que GVT-Aba demora mais para duplicar sua população.

### ⚠️ Observações Metodológicas
Os ICs BCa foram removidos da rotina principal para reduzir o custo computacional.
A análise principal utiliza IC 95% por bootstrap percentil e teste de permutação real.
mx é apresentado como fecundidade por fêmea viva, enquanto lxmx representa a contribuição populacional correta para os parâmetros demográficos.
exj_approx deve ser interpretado como aproximação descritiva, não como cálculo completo da expectativa de vida idade-estágio.

### 📚 Como Citar Este Repositório
Quintela, V. (2026). Age-Stage, Two-Sex Life Table Analysis in R:
A pipeline for demographic evaluation and fitness cost estimation in
Phthorimaea absoluta. GitHub repository.
https://github.com/quintelav/Age-Stage-Two-Sex-LifeTable-R

### 📚 Referências Científicas
Chi, H., & Liu, H. (1985). Two new methods for the study of insect population ecology. Bulletin of the Institute of Zoology, Academia Sinica, 24(2), 225-240.

Chi, H. (1988). Life-table analysis incorporating both sexes and variable development rates among individuals. Environmental Entomology, 17(1), 26-34.