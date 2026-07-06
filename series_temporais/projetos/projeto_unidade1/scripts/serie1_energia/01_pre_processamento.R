############################################################
# SCRIPT: 01_PRE_PROCESSAMENTO
# Objetivo: Ler dados brutos, agregar diariamente e criar 
# série completa com colunas traduzidas
# Formato saída: PARQUET
############################################################

# Lib's
use("readxl", "dplyr", "tidyr", "purrr", "arrow")


# CONFIGURAÇÃO DE DIRETÓRIOS

# Caminho base do projeto
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade1"

# Diretórios - Entrada/Saída
dir_entrada <- file.path(caminho_base, "dataset/df_energia_bruto")
dir_saida  <- file.path(caminho_base, "dataset/df_energia_processado")


# 1. LEITURA + AGREGAÇÃO DIÁRIA

# Periodo
anos <- 2000:2025

dados <- purrr::map_df(anos, function(ano) {
  caminho <- file.path(dir_entrada, paste0("carga_horaria_energia_", ano, ".xlsx"))
  
  # Verificar se arquivo existe
  if (!file.exists(caminho)) {
    cat("Arquivo não encontrado:", caminho, "\n")
    return(NULL)
  }
  
  cat("→ Processando:", ano, "\n")
  
  readxl::read_excel(caminho)  |> 
    mutate(
      din_instante = as.Date(din_instante),
      val_cargaenergiahomwmed = as.numeric(val_cargaenergiahomwmed)
    )  |> 
    group_by(nom_subsistema, din_instante)  |> 
    summarise(
      val_cargaenergiahomwmed = mean(val_cargaenergiahomwmed, na.rm = TRUE),
      .groups = "drop"
    )
})


# 2. ORDENAÇÃO
dados <- dados |> arrange(din_instante)


# 3. CRIAR SÉRIE COMPLETA

# Sequência de datas completa
data_minima <- min(dados$din_instante, na.rm = TRUE)
data_maxima <- max(dados$din_instante, na.rm = TRUE)

datas_completas <- tibble(din_instante = seq(data_minima, data_maxima, by = "day"))

# Lista dos subsistemas
subsistemas <- unique(dados$nom_subsistema)

# Grade completa: (todas as datas x todos os subsistemas)
grade_completa <- expand_grid(
  din_instante = datas_completas$din_instante,
  nom_subsistema = subsistemas
)

cat("Série temporal criada: de", as.character(data_minima), 
    "a", as.character(data_maxima), "\n")


# 4. MERGE E TRADUÇÃO DAS COLUNAS
df_processado <- grade_completa |>
  left_join(dados, by = c("din_instante", "nom_subsistema")) |>
  rename(
    data = din_instante,
    subsistema = nom_subsistema,
    energia_MWmed = val_cargaenergiahomwmed
  ) |>
  arrange(data, subsistema) |>
  select(data, subsistema, energia_MWmed)

# head(df_processado, 5)


# 5. RESULTADOS
cat("Total de linhas processadas:", nrow(df_processado), "\n")
cat("Período: de", as.character(min(df_processado$data)), 
    "a", as.character(max(df_processado$data)), "\n")
cat("Subsistemas:", paste(unique(df_processado$subsistema), collapse = ", "), "\n")

# Verificação: NA's
dados_faltantes <- df_processado |>
  summarise(
    Total_NA = sum(is.na(energia_MWmed)),
    Percentual_NA = round(sum(is.na(energia_MWmed)) / n() * 100, 2)
  )

cat("\nValores faltantes:", dados_faltantes$Total_NA, "\n")
cat("Percentual de Valores Faltantes:",dados_faltantes$Percentual_NA,"% \n")

# Estatísticas - Energia
cat("\nEstatísticas - Energia (MWmed):\n")
print(df_processado |>
  summarise(
    Mínimo = min(energia_MWmed, na.rm = TRUE),
    Máximo = max(energia_MWmed, na.rm = TRUE),
    Média = mean(energia_MWmed, na.rm = TRUE),
    Mediana = median(energia_MWmed, na.rm = TRUE),
    Desvio_Padrão = sd(energia_MWmed, na.rm = TRUE)
  ) |>
  round(2)
)


# 6. EXPORTAR EM FORMATO PARQUET

# Caminho da saida
arquivo_saida <- file.path(dir_saida, "df_energia_processado.parquet")

# Parquet
arrow::write_parquet(
  df_processado,
  arquivo_saida,
  compression = "snappy")

cat("Arquivo salvo em:", arquivo_saida, "\n")
cat("Formato: Parquet (compressão: snappy)\n")
cat("Tamanho:", format(file.size(arquivo_saida) / 1024, digits = 4, nsmall = 2), "KB\n")

# END.