############################################################
# SCRIPT: 01_MODELAGEM
# Série 2 — Crédito Total
# Modelos: ARIMA, STLF (melhor Proj 1)
############################################################


# Lib's
use("arrow", "dplyr", "tidyr", "forecast",
    "Metrics", "purrr", "lubridate", "openxlsx")


# CONFIGURAÇÃO DE DIRETÓRIOS
# Dataset
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade2/dataset/df_credito_total_processado"
arquivo_energia <- file.path(caminho_base, "df_credito_total_processado.parquet")

# Outputs
caminho_saida <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade2/outputs"
dir_saida <- file.path(caminho_saida, "serie2_credito")


# FUNÇÕES AUXILIARES - MÉTRICAS
calcular_mase <- function(real, prev, treino) {
  n <- length(treino)
  d <- sum(abs(diff(treino))) / (n - 1)
  mean(abs(real - prev)) / d
}

calcular_umbrae <- function(real, prev) {
  2 * mean(abs(real - prev) / (abs(real) + abs(prev)))
}

calcular_metricas <- function(real, prev, y_treino) {
  rmse_val  <- Metrics::rmse(real, prev)
  mae_val   <- Metrics::mae(real, prev)
  mape_val  <- Metrics::mape(real, prev)
  smape_val <- mean(2 * abs(real - prev) / (abs(real) + abs(prev)))
  mase_val  <- calcular_mase(real, prev, y_treino)
  umbrae_val<- calcular_umbrae(real, prev)
  c(RMSE = rmse_val, MAE = mae_val, MAPE = mape_val, sMAPE = smape_val, MASE = mase_val, UMBRAE = umbrae_val)
}

prever_rolling_arima <- function(serie_treino, y_teste, modelo_base, freq, nome_modelo) {
  previsoes  <- numeric(length(y_teste))
  serie_hist <- serie_treino
  for (i in seq_along(y_teste)) {
    fit_tmp <- forecast::Arima(serie_hist, model = modelo_base)
    previsoes[i] <- as.numeric(forecast::forecast(fit_tmp, h = 1)$mean)[1]
    serie_hist <- ts(c(as.numeric(serie_hist), y_teste[i]), frequency = freq, start = stats::start(serie_treino))

  }
  previsoes
}

prever_rolling_stlf <- function(serie_treino, y_teste, freq, nome_modelo) {
  previsoes  <- numeric(length(y_teste))
  serie_hist <- serie_treino
  for (i in seq_along(y_teste)) {
    fc_tmp <- forecast::stlf(serie_hist, h = 1)
    previsoes[i] <- as.numeric(fc_tmp$mean)[1]
    serie_hist <- ts(c(as.numeric(serie_hist), y_teste[i]), frequency = freq, start = stats::start(serie_treino))

  }
  previsoes
}


# 1. LEITURA DOS DADOS PROCESSADOS
df_credito <- arrow::read_parquet(arquivo_credito)


# 2. TRATAMENTO DA SÉRIE MODELADA
dados_sub_credito <- df_credito |>
  arrange(data) |>
  drop_na(credito_total_milhoes) |>
  filter(credito_total_milhoes > 0)


# 3. DIVISÃO TEMPORAL: TREINO (até 2020) + TESTE (2021-2025)
ano_corte_teste <- 2021
dados_treino_credito <- dados_sub_credito |> filter(lubridate::year(data) <= 2020)
dados_teste_credito  <- dados_sub_credito |> filter(lubridate::year(data) >= ano_corte_teste)

freq_credito <- 12
ts_treino_credito <- ts(dados_treino_credito$credito_total_milhoes,
                        start = c(lubridate::year(min(dados_treino_credito$data)),
                                  lubridate::month(min(dados_treino_credito$data))),
                        frequency = freq_credito)

y_teste_credito   <- dados_teste_credito$credito_total_milhoes


# 4. AJUSTE DOS MODELOS E CRITÉRIOS DE INFORMAÇÃO
fit_arima <- forecast::auto.arima(ts_treino_credito, seasonal = FALSE, stepwise = TRUE, approximation = FALSE, trace = FALSE)

fit_stlf <- forecast::stlf(ts_treino_credito)

df_criterios <- data.frame(
  Modelo = c("ARIMA", "STLF"),
  AIC = c(fit_arima$aic, fit_stlf$model$aic),
  AICc = c(fit_arima$aicc, fit_stlf$model$aicc),
  BIC = c(fit_arima$bic, fit_stlf$model$bic)
)
print(df_criterios)


# 5. PREVISÃO ROLLING 1-PASSO-A-FRENTE
prev_arima <- prever_rolling_arima(ts_treino_credito, y_teste_credito, fit_arima, freq_credito, "ARIMA")

prev_stlf <- prever_rolling_stlf(ts_treino_credito, y_teste_credito, freq_credito, "STLF")


# 6. MÉTRICAS
y_treino_real <- as.numeric(ts_treino_credito)
metricas_arima <- calcular_metricas(y_teste_credito, prev_arima, y_treino_real)
metricas_stlf  <- calcular_metricas(y_teste_credito, prev_stlf, y_treino_real)

tabela_metricas <- rbind("ARIMA" = metricas_arima, "STLF" = metricas_stlf)
print(round(tabela_metricas, 4))


# 7. SALVAR RESULTADOS
df_metricas_export <- as.data.frame(tabela_metricas)
df_metricas_export <- cbind(Modelo = rownames(df_metricas_export), df_metricas_export)
rownames(df_metricas_export) <- NULL

arquivo_metricas <- file.path(dir_saida, "metricas_modelos.xlsx")
wb2 <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb2, "Metricas")
openxlsx::writeData(wb2, "Metricas", df_metricas_export)
openxlsx::addWorksheet(wb2, "Criterios")
openxlsx::writeData(wb2, "Criterios", df_criterios)
openxlsx::saveWorkbook(wb2, arquivo_metricas, overwrite = TRUE)

arquivo_rds <- file.path(dir_saida, "modelo_arima_credito.rds")
saveRDS(list(dados_sub=dados_sub_credito, dados_treino=dados_treino_credito, dados_teste=dados_teste_credito,
             ts_treino=ts_treino_credito, y_teste_real=y_teste_credito, 
             modelo_arima=fit_arima, prev_arima=prev_arima,
             modelo_stlf=fit_stlf, prev_stlf=prev_stlf,
             tabela_metricas=tabela_metricas, criterios=df_criterios), arquivo_rds)


# END.