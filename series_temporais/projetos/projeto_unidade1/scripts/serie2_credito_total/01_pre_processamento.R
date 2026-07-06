############################################################
# SCRIPT: 01_PRE_PROCESSAMENTO
# Objetivo: Ler dados brutos, tratar base mensal de credito
# total, padronizar colunas e criar serie completa
# Formato saida: PARQUET
############################################################

# Lib's
use("readr", "dplyr", "tidyr", "lubridate", "arrow")


# CONFIGURACAO DE DIRETORIOS

# Caminho base do projeto
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade1"

# Diretorios - Entrada/Saida
dir_entrada <- file.path(caminho_base, "dataset/df_credito_total_bruto")
dir_saida  <- file.path(caminho_base, "dataset/df_credito_total_processado")

if (!dir.exists(dir_saida)) {
  dir.create(dir_saida, recursive = TRUE, showWarnings = FALSE)
}


# 1. LEITURA DOS DADOS BRUTOS

arquivo_entrada <- file.path(dir_entrada, "credito_total.csv")

dados_brutos <- readr::read_delim(
  arquivo_entrada,
  delim = ";",
  col_types = readr::cols(.default = readr::col_character()),
  locale = readr::locale(encoding = "UTF-8"),
  show_col_types = FALSE
)

cat("Arquivo carregado:", arquivo_entrada, "\n")
cat("Total de linhas brutas:", nrow(dados_brutos), "\n")


# 2. REMOCAO DA LINHA DE FONTE + PADRONIZACAO

df_processado <- dados_brutos |>
  setNames(c("data", "credito_total_milhoes")) |>
  filter(data != "Fonte") |>
  mutate(
    data = lubridate::dmy(paste0("01/", data)),
    credito_total_milhoes = readr::parse_number(
      credito_total_milhoes,
      locale = readr::locale(decimal_mark = ",", grouping_mark = ".")
    )
  ) |>
  arrange(data) |>
  select(data, credito_total_milhoes)


# 3. CRIAR SERIE COMPLETA

# Sequencia mensal completa
data_minima <- min(df_processado$data, na.rm = TRUE)
data_maxima <- max(df_processado$data, na.rm = TRUE)

datas_completas <- tibble(
  data = seq(data_minima, data_maxima, by = "month")
)

df_processado <- datas_completas |>
  left_join(df_processado, by = "data") |>
  arrange(data)

cat("Serie temporal criada: de", as.character(data_minima),
    "a", as.character(data_maxima), "\n")


# 4. RESULTADOS
cat("Total de linhas processadas:", nrow(df_processado), "\n")
cat("Periodo: de", as.character(min(df_processado$data)),
    "a", as.character(max(df_processado$data)), "\n")

# Verificacao: NA's
dados_faltantes <- df_processado |>
  summarise(
    Total_NA = sum(is.na(credito_total_milhoes)),
    Percentual_NA = round(sum(is.na(credito_total_milhoes)) / n() * 100, 2)
  )

cat("\nValores faltantes:", dados_faltantes$Total_NA, "\n")
cat("Percentual de Valores Faltantes:", dados_faltantes$Percentual_NA, "% \n")

# Verificacao: zeros
dados_zerados <- df_processado |>
  summarise(
    Total_Zero = sum(credito_total_milhoes == 0, na.rm = TRUE),
    Percentual_Zero = round(sum(credito_total_milhoes == 0, na.rm = TRUE) / n() * 100, 2)
  )

cat("\nValores iguais a zero:", dados_zerados$Total_Zero, "\n")
cat("Percentual de zeros:", dados_zerados$Percentual_Zero, "% \n")

# Estatisticas - Credito
cat("\nEstatisticas - Credito Total (R$ milhoes):\n")
print(df_processado |>
  summarise(
    Minimo = min(credito_total_milhoes, na.rm = TRUE),
    Maximo = max(credito_total_milhoes, na.rm = TRUE),
    Media = mean(credito_total_milhoes, na.rm = TRUE),
    Mediana = median(credito_total_milhoes, na.rm = TRUE),
    Desvio_Padrao = sd(credito_total_milhoes, na.rm = TRUE)
  ) |>
  round(2)
)


# 5. EXPORTAR EM FORMATO PARQUET

# Caminho da saida
arquivo_saida <- file.path(dir_saida, "df_credito_total_processado.parquet")

# Parquet
arrow::write_parquet(
  df_processado,
  arquivo_saida,
  compression = "snappy")

cat("Arquivo salvo em:", arquivo_saida, "\n")
cat("Formato: Parquet (compressao: snappy)\n")
cat("Tamanho:", format(file.size(arquivo_saida) / 1024, digits = 4, nsmall = 2), "KB\n")

# END.
