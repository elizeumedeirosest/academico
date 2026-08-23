############################################################
# SCRIPT: 01_MODELAGEM
# Série 1 — Energia
# Modelos: SARIMA, HW-Aditivo (melhor Proj 1)
############################################################


# Lib's
use("arrow", "dplyr", "tidyr", "forecast",
    "Metrics", "purrr", "lubridate", "openxlsx")


# CONFIGURAÇÃO DE DIRETÓRIOS
# Dataset
caminho_base_energia <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade2/dataset/df_energia_processado"
arquivo_energia <- file.path(caminho_base, "df_energia_processado.parquet")

# Outputs
caminho_saida <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade2/outputs"
dir_saida_energia <- file.path(caminho_saida, "serie1_energia")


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

prever_rolling_hw_aditivo <- function(serie_treino, y_teste, freq, nome_modelo) {
  previsoes  <- numeric(length(y_teste))
  serie_hist <- serie_treino
  for (i in seq_along(y_teste)) {
    fc_tmp <- forecast::stlf(serie_hist, h = 1, etsmodel = "AAA")
    previsoes[i] <- as.numeric(fc_tmp$mean)[1]
    serie_hist <- ts(c(as.numeric(serie_hist), y_teste[i]), frequency = freq, start = stats::start(serie_treino))

  }
  previsoes
}


# 1. LEITURA DOS DADOS PROCESSADOS
df_energia <- arrow::read_parquet(arquivo_energia)


# 2. FILTRO DO SUBSISTEMA SUDESTE
dados_sub_energia <- df_energia |>
  filter(subsistema == "SUDESTE") |>
  arrange(data) |>
  drop_na(energia_MWmed)


# 3. DIVISÃO TEMPORAL: TREINO (2000-2020) + TESTE (2021-2025)
ano_corte_teste <- 2021
dados_treino_energia <- dados_sub_energia |> filter(lubridate::year(data) <= 2020)
dados_teste_energia  <- dados_sub_energia |> filter(lubridate::year(data) >= ano_corte_teste)
freq_energia <- 7
ts_treino_energia <- ts(dados_treino_energia$energia_MWmed, frequency = freq_energia)
y_teste_energia    <- dados_teste_energia$energia_MWmed


# 4. AJUSTE DOS MODELOS E CRITÉRIOS DE INFORMAÇÃO
fit_sarima <- forecast::auto.arima(ts_treino_energia, seasonal = TRUE, stepwise = TRUE, approximation = TRUE, trace = FALSE)

fit_hw <- forecast::stlf(ts_treino_energia, etsmodel = "AAA")

df_criterios <- data.frame(
  Modelo = c("SARIMA", "HW-Aditivo"),
  AIC = c(fit_sarima$aic, fit_hw$model$aic),
  AICc = c(fit_sarima$aicc, fit_hw$model$aicc),
  BIC = c(fit_sarima$bic, fit_hw$model$bic)
)
print(df_criterios)


# 5. PREVISÃO ROLLING 1-PASSO-A-FRENTE
prev_sarima <- prever_rolling_arima(ts_treino_energia, y_teste_energia, fit_sarima, freq_energia, "SARIMA")

prev_hw <- prever_rolling_hw_aditivo(ts_treino_energia, y_teste_energia, freq_energia, "HW-Aditivo")


# 6. MÉTRICAS
y_treino_real <- as.numeric(ts_treino_energia)
metricas_sarima <- calcular_metricas(y_teste_energia, prev_sarima, y_treino_real)
metricas_hw <- calcular_metricas(y_teste_energia, prev_hw, y_treino_real)

tabela_metricas <- rbind("SARIMA" = metricas_sarima, "HW-Aditivo" = metricas_hw)
print(round(tabela_metricas, 4))


# 7. SALVAR RESULTADOS
df_metricas_export <- as.data.frame(tabela_metricas)
df_metricas_export <- cbind(Modelo = rownames(df_metricas_export), df_metricas_export)
rownames(df_metricas_export) <- NULL

arquivo_metricas <- file.path(dir_saida, "metricas_modelos.xlsx")
wb1 <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb1, "Metricas")
openxlsx::writeData(wb1, "Metricas", df_metricas_export)
openxlsx::addWorksheet(wb1, "Criterios")
openxlsx::writeData(wb1, "Criterios", df_criterios)
openxlsx::saveWorkbook(wb1, arquivo_metricas, overwrite = TRUE)

arquivo_rds <- file.path(dir_saida, "modelo_sarima_energia.rds")
saveRDS(list(dados_sub=dados_sub_energia, dados_treino=dados_treino_energia, dados_teste=dados_teste_energia,
             ts_treino=ts_treino_energia, y_teste_real=y_teste_energia, 
             modelo_sarima=fit_sarima, prev_sarima=prev_sarima,
             modelo_hw=fit_hw, prev_hw=prev_hw,
             tabela_metricas=tabela_metricas, criterios=df_criterios), arquivo_rds)


# END.
