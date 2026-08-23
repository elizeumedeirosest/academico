############################################################
# SCRIPT: 02_VISUALIZACOES
# Série 1 — Energia
############################################################

use("dplyr", "ggplot2", "lubridate", "arrow", "forecast")


# CONFIGURAÇÃO
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade2"

dir_saida    <- file.path(caminho_base, "outputs/serie1_energia")
dir_dataset  <- file.path(caminho_base, "dataset")


# LEITURA DOS DADOS E RESULTADOS
arquivo_energia <- file.path(dir_dataset, "df_energia_processado.parquet")
arquivo_rds     <- file.path(dir_saida, "modelo_sarima_energia.rds")

# 1. Carregar Dados
df_energia <- arrow::read_parquet(arquivo_energia)
dados_sub_energia <- df_energia |>
  filter(subsistema == "SUDESTE") |>
  arrange(data) |>
  drop_na(energia_MWmed)

ts_energia <- ts(dados_sub_energia$energia_MWmed, frequency = 7)

# 2. Carregar Previsões
if (file.exists(arquivo_rds)) {
  res_modelos <- readRDS(arquivo_rds)
  dados_teste <- res_modelos$dados_teste
  
  df_prev <- data.frame(
    data = dados_teste$data,
    real = dados_teste$energia_MWmed,
    prev_sarima = res_modelos$prev_sarima,
    prev_hw = res_modelos$prev_hw
  ) |>
    mutate(
      erro_sarima = real - prev_sarima,
      erro_hw = real - prev_hw
    )
} else {
  df_prev <- NULL
}

# 3. Gráficos Exploratórios

p_hist <- ggplot(dados_sub_energia, aes(x = data, y = energia_MWmed)) +
  geom_line(color = "steelblue") +
  labs(title = "Série Histórica - Energia (Sudeste)", x = "Data", y = "MWmed") +
  meu_tema()
print(p_hist)

p_sub <- forecast::ggsubseriesplot(ts_energia) +
  labs(title = "Gráfico de Subsérie - Energia (Semanal)", x = "Dia da Semana", y = "MWmed") +
  meu_tema()
print(p_sub)

p_decomp <- autoplot(stl(ts_energia, s.window = "periodic")) +
  labs(title = "Decomposição STL - Energia (Sudeste)") +
  meu_tema()
print(p_decomp)

# 4. Gráficos de Previsão vs Real e Diferença
if (!is.null(df_prev)) {
  
  # 4.1 Previsão vs Real
  p_prev <- ggplot(df_prev, aes(x = data)) +
    geom_line(aes(y = real, color = "Real"), size = 1) +
    geom_line(aes(y = prev_sarima, color = "Previsão (SARIMA)"), alpha = 0.8) +
    geom_line(aes(y = prev_hw, color = "Previsão (HW-Aditivo)"), alpha = 0.8) +
    labs(title = "Previsão vs Real - Energia (Sudeste)", x = "Data", y = "MWmed", color = "Modelo") +
    scale_color_manual(values = c("Real" = "black", "Previsão (SARIMA)" = "red", "Previsão (HW-Aditivo)" = "blue")) +
    meu_tema()
  print(p_prev)
  
  # 4.2 Diferença (Real - Previsto)
  p_diff <- ggplot(df_prev, aes(x = data)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 1) +
    geom_line(aes(y = erro_sarima, color = "Erro SARIMA"), alpha = 0.8) +
    geom_line(aes(y = erro_hw, color = "Erro HW-Aditivo"), alpha = 0.8) +
    labs(title = "Erro de Previsão (Real - Previsto) - Energia", x = "Data", y = "Diferença", color = "Modelo") +
    scale_color_manual(values = c("Erro SARIMA" = "red", "Erro HW-Aditivo" = "blue")) +
    meu_tema()
  print(p_diff)
}
