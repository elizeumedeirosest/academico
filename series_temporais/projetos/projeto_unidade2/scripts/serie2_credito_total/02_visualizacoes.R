############################################################
# SCRIPT: 02_VISUALIZACOES
# Série 2 — Crédito Total
############################################################

use("dplyr", "ggplot2", "lubridate", "arrow", "forecast")


# CONFIGURAÇÃO
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade2"

dir_saida    <- file.path(caminho_base, "outputs/serie2_credito")
dir_dataset  <- file.path(caminho_base, "dataset")


# LEITURA DOS DADOS E RESULTADOS
arquivo_credito <- file.path(dir_dataset, "df_credito_total_processado.parquet")
arquivo_rds     <- file.path(dir_saida, "modelo_arima_credito.rds")

# 1. Carregar Dados
df_credito <- arrow::read_parquet(arquivo_credito)
dados_sub_credito <- df_credito |>
  arrange(data) |>
  drop_na(credito_total_milhoes) |>
  filter(credito_total_milhoes > 0)

ano_inicio <- lubridate::year(min(dados_sub_credito$data))
mes_inicio <- lubridate::month(min(dados_sub_credito$data))
ts_credito <- ts(dados_sub_credito$credito_total_milhoes, start = c(ano_inicio, mes_inicio), frequency = 12)

# 2. Carregar Previsões
if (file.exists(arquivo_rds)) {
  res_modelos <- readRDS(arquivo_rds)
  dados_teste <- res_modelos$dados_teste
  
  df_prev <- data.frame(
    data = dados_teste$data,
    real = dados_teste$credito_total_milhoes,
    prev_arima = res_modelos$prev_arima,
    prev_stlf = res_modelos$prev_stlf
  ) |>
    mutate(
      erro_arima = real - prev_arima,
      erro_stlf = real - prev_stlf
    )
} else {
  df_prev <- NULL
}

# 3. Gráficos Exploratórios

p_hist <- ggplot(dados_sub_credito, aes(x = data, y = credito_total_milhoes)) +
  geom_line(color = "forestgreen") +
  labs(title = "Série Histórica - Crédito Total", x = "Data", y = "Milhões R$") +
  meu_tema()
print(p_hist)

p_sub <- forecast::ggsubseriesplot(ts_credito) +
  labs(title = "Gráfico de Subsérie - Crédito Total (Mensal)", x = "Mês", y = "Milhões R$") +
  meu_tema()
print(p_sub)

p_decomp <- autoplot(stl(ts_credito, s.window = "periodic")) +
  labs(title = "Decomposição STL - Crédito Total") +
  meu_tema()
print(p_decomp)

# 4. Gráficos de Previsão vs Real e Diferença
if (!is.null(df_prev)) {
  
  # 4.1 Previsão vs Real
  p_prev <- ggplot(df_prev, aes(x = data)) +
    geom_line(aes(y = real, color = "Real"), size = 1) +
    geom_line(aes(y = prev_arima, color = "Previsão (ARIMA)"), alpha = 0.8) +
    geom_line(aes(y = prev_stlf, color = "Previsão (STLF)"), alpha = 0.8) +
    labs(title = "Previsão vs Real - Crédito Total", x = "Data", y = "Milhões R$", color = "Modelo") +
    scale_color_manual(values = c("Real" = "black", "Previsão (ARIMA)" = "darkred", "Previsão (STLF)" = "blue")) +
    meu_tema()
  print(p_prev)
  
  # 4.2 Diferença (Real - Previsto)
  p_diff <- ggplot(df_prev, aes(x = data)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", size = 1) +
    geom_line(aes(y = erro_arima, color = "Erro ARIMA"), alpha = 0.8) +
    geom_line(aes(y = erro_stlf, color = "Erro STLF"), alpha = 0.8) +
    labs(title = "Erro de Previsão (Real - Previsto) - Crédito Total", x = "Data", y = "Diferença", color = "Modelo") +
    scale_color_manual(values = c("Erro ARIMA" = "darkred", "Erro STLF" = "blue")) +
    meu_tema()
  print(p_diff)
}
