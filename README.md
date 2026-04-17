# 🐛 Demografia e Custo de Adaptação (Fitness Cost) em Insetos
**Análise de Tabela de Vida Idade-Estágio para Ambos os Sexos (Age-Stage, Two-Sex Life Table)**

![R](https://img.shields.io/badge/R-276DC3?style=for-the-badge&logo=r&logoColor=white)
![ggplot2](https://img.shields.io/badge/ggplot2-333333?style=for-the-badge&logo=r&logoColor=white)

Este repositório fornece um *pipeline* estatístico completo em linguagem R para avaliar o impacto demográfico (custo de adaptação/fitness cost) da resistência a inseticidas em populações de insetos, utilizando *Phthorimaea absoluta* como modelo de estudo (populações **JDR1-Sus** e **GVT-Aba**).

O script baseia-se na teoria de **Chi & Liu (1985)** e **Chi (1988)**, permitindo calcular parâmetros demográficos precisos que consideram a taxa variável de desenvolvimento entre indivíduos e a contribuição de ambos os sexos.

---

## ✨ Principais Funcionalidades

* **Fator de Correção de Subamostragem:** Inclui uma correção matemática exclusiva para ajustar a fecundidade ($m_x$) quando o número de casais acompanhados na fase adulta é inferior ao número total de indivíduos da coorte inicial ($N_0$).
* **Estatística Robusta (Bootstrap):** Utiliza reamostragem Bootstrap (5.000 iterações por padrão) para estimar os erros padrão e os intervalos de confiança a 95% de todos os parâmetros populacionais ($R_0$, $r_m$, $\lambda$, $T$, $DT$).
* **Processamento Paralelo:** Implementação de `future.apply` para dividir o cálculo de Bootstrap pelos vários núcleos do processador, reduzindo drasticamente o tempo de execução.
* **Gráficos *Ready-to-Publish*:** Gera automaticamente gráficos de alta resolução (400 DPI) utilizando o `ggplot2` com um tema clássico, limpo e padronizado (fundo branco, sem grelhas, eixos independentes), ideal para revistas científicas de alto impacto.

---

## ⚙️ Pré-requisitos e Instalação

Para executar este script, precisa de ter o **R** (versão 4.0 ou superior) instalado. Recomenda-se o uso do **RStudio**.

O script instalará e carregará automaticamente os pacotes necessários na primeira execução. A lista de dependências inclui:
* `readxl` (para ler os dados base)
* `dplyr` e `tidyr` (para manipulação de dados)
* `ggplot2` (para a geração de gráficos)
* `future.apply` (para o processamento paralelo)

---

## 📂 Preparação do Arquivo de Dados (Excel)

O script espera um arquivo Excel (`.xlsx`) no formato "Longo" (*Long format*), contendo o rastreio diário de cada indivíduo. 

**⚠️ REQUISITO CRÍTICO:** O arquivo Excel **deve** conter duas planilhas (abas/sheets) com os seguintes nomes exatos (ou será necessário alterar o código na Seção 2):
1. `JDR1-Sus` (Para a população suscetível/controle)
2. `GVT-Aba` (Para a população resistente/tratamento)

### Estrutura das Colunas
Dentro de cada aba, as colunas devem estar organizadas da seguinte forma (o cabeçalho não é sensível a maiúsculas, o script converte tudo para minúsculas):

| ID | Age | Stage | Alive | Egg | Sex |
| :--- | :--- | :--- | :--- | :--- | :--- |
| 1 | 0 | Egg | 1 | 0 | NA |
| 1 | 1 | Egg | 1 | 0 | NA |
| ... | ... | ... | ... | ... | ... |
| 1 | 25 | Adult | 1 | 42 | F |
| 2 | 25 | Adult | 1 | 0 | M |
| 3 | 25 | Dead | 0 | 0 | NA |

* **ID:** Identificador único do indivíduo (ex: 1, 2, 3...).
* **Age:** Idade em dias (começa em 0).
* **Stage:** Estágio de desenvolvimento na observação (ex: Egg, L1, L2, L3, L4, Pupa, Adult, Dead).
* **Alive:** `1` se o indivíduo está vivo naquele dia, `0` se está morto.
* **Egg:** Número de ovos produzidos **naquele dia** por aquela fêmea específica (deixar `0` para machos e imaturos).
* **Sex:** Sexo do adulto (`F` para fêmea, `M` para macho). Pode ficar vazio ou `NA` para imaturos.

---

## 🚀 Guia Passo a Passo: Como Executar o Script

Siga estes passos para correr a análise com os seus próprios dados:

### Passo 1: Configurar os Caminhos
Abra o script no RStudio e vá até à **Seção 1**. 
Substitua o caminho da variável `file_path` pela localização exata do seu arquivo Excel no seu computador.
*Lembre-se de usar barras normais (`/`) ou barras invertidas duplas (`\\`).*


file_path  <- "C:/caminho/para/o/seu/arquivo.xlsx" 
out_prefix <- "Nome_Do_Seu_Projeto" # Prefixo para os arquivos gerados


### Passo 2: Ajustar o Número de Casais (Correção de Fecundidade)
Indique quantos casais reais foram acompanhados para recolha de dados de postura. Este valor corrige a taxa $m_x$ em relação à coorte inicial.

casais_GVT <- 28 # Número de casais na população resistente
casais_JDR <- 28 # Número de casais na população suscetível
Passo 3: Ajustar os Nomes das Abas do Excel
Na Seção 2, certifique-se de que o script lê os nomes exatos das planilhas (sheets) do seu ficheiro Excel.


# Substitua pelos nomes das abas do seu ficheiro
`dat_RR <- read_excel(file_path, sheet = "Sua_Aba_Resistente") %>% clean_data()`
`dat_SS <- read_excel(file_path, sheet = "Sua_Aba_Suscetivel") %>% clean_data()`

### Passo 4: Executar a Análise
Selecione todo o código (Ctrl + A) e execute (Ctrl + Enter). O script processará os dados e mostrará o progresso do Bootstrap (de 10% em 10%) na consola do R.

## 📊 Resultados Gerados
Os resultados serão guardados automaticamente na sua pasta de trabalho (getwd()):

## 📂 Tabelas (.csv)
comparison.csv: Resumo dos parâmetros demográficos com IC 95%.

`lt_table.csv, _Sxj.csv, _Vxj.csv, _exj.csv, _lxsex.csv: Tabelas detalhadas de cada parâmetro.`

## 🖼️ Gráficos (.png)
`Sxj_Paineis.png: Sobrevivência por idade e estágio biológico.`

`lx_sex_Melhorado.png: Sobrevivência geral e por sexo.`

`mx.png, _Vxj.png, _exj.png: Curvas de fecundidade, valor reprodutivo e expectativa de vida (Eixo X: 0-50 dias).`

Params_Boxplot.png: Distribuição das estimativas do Bootstrap.

## 📚 Referências Científicas
Chi, H., & Liu, H. (1985). Two new methods for the study of insect population ecology. Bulletin of the Institute of Zoology, Academia Sinica, 24(2), 225-240.

Chi, H. (1988). Life-table analysis incorporating both sexes and variable development rates among individuals. Environmental Entomology, 17(1), 26-34.