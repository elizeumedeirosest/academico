############################################################
# SCRIPT: 02_MODELAGEM_SERIES_TEMPORAIS
# Objetivo: Comparação de métodos de suavização exponencial
# e STLF para previsão de carga de energia DIARIA
# Modelos: STLF, Holt, Holt-Damped, HW-Aditivo, HW-Multiplicativo
############################################################

# Lib's
use("arrow", "dplyr", "tidyr", "readxl", "forecast",
    "Metrics", "purrr", "lubridate", "openxlsx")


# CONFIGURAÇÃO DE DIRETÓRIOS
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade1"

dir_processado <- file.path(caminho_base, "dataset/df_energia_processado")
dir_saida      <- file.path(caminho_base, "outputs/serie1")


# 1. LEITURA DOS DADOS PROCESSADOS
arquivo_parquet <- file.path(dir_processado, "df_energia_processado.parquet")
df_energia <- arrow::read_parquet(arquivo_parquet)

cat("Dados carregados:", nrow(df_energia), "linhas\n")


# 2. FILTRO DO SUBSISTEMA SUDESTE
subsistema_alvo <- "SUDESTE"

dados_sub <- df_energia |>
  filter(subsistema == subsistema_alvo) |>
  arrange(data) |>
  drop_na(energia_MWmed)

cat("Subsistema filtrado:", subsistema_alvo, "\n")
cat("Período: de", as.character(min(dados_sub$data)),
    "a", as.character(max(dados_sub$data)), "\n")


# 3. SÉRIE TEMPORAL
# msts(c(7,365)) captura sazonalidade semanal e anual simultaneamente
ts_multi <- msts(dados_sub$energia_MWmed,
                 seasonal.periods = c(7, 365))

cat("Série temporal criada: multi-seasonal(7, 365)\n")


# 4. DIVISÃO TEMPORAL: TREINO (2000-2020) + TESTE (2021-2025)
# Divisão sequencial — treino = início até 80%, teste = 20% finais
# Sem aleatoriedade: dados futuros jamais entram no treino
ano_corte_teste <- 2021

dados_treino <- dados_sub |> filter(lubridate::year(data) <= 2020)
dados_teste  <- dados_sub |> filter(lubridate::year(data) >= ano_corte_teste)

n_treino <- nrow(dados_treino)
n_teste  <- nrow(dados_teste)
n_dados  <- nrow(dados_sub)

cat(sprintf("--> Proporção efetiva: treino=%.1f%% | teste=%.1f%%\n",
            100 * n_treino / n_dados,
            100 * n_teste  / n_dados))

ts_treino_multi <- msts(dados_treino$energia_MWmed,
                        seasonal.periods = c(7, 365))

# freq=7 para Holt/Holt-Damped — ets() não suporta frequência > ~24
ts_treino_semanal <- ts(dados_treino$energia_MWmed, frequency = 7)

y_teste_real <- dados_teste$energia_MWmed
horizonte    <- length(y_teste_real)

cat("--> Série dividida:\n")
cat("  - Treino:", n_treino, "observações (2000–2020)\n")
cat("  - Teste: ", n_teste,  "observações (2021–2025)\n")
cat("  - Horizonte de previsão:", horizonte, "dias\n")


# 5. FUNÇÕES AUXILIARES - MÉTRICAS AVANÇADAS

# MASE - Mean Absolute Scaled Error
calcular_mase <- function(real, prev, treino) {
  n <- length(treino)
  d <- sum(abs(diff(treino))) / (n - 1)
  mean(abs(real - prev)) / d
}

# UMBRAE - Unscaled Mean Bounded Relative Absolute Error
calcular_umbrae <- function(real, prev) {
  2 * mean(abs(real - prev) / (abs(real) + abs(prev)))
}

# Entropia (usando distribuição dos erros)
calcular_entropia <- function(real, prev) {
  erros      <- abs(real - prev)
  erros_norm <- erros / sum(erros)
  -sum(erros_norm * log(erros_norm + 1e-10))
}

# Função consolidada de métricas
calcular_metricas <- function(real, prev, y_treino) {
  rmse_val   <- Metrics::rmse(real, prev)
  mae_val    <- Metrics::mae(real, prev)
  mape_val   <- Metrics::mape(real, prev)
  smape_val  <- mean(2 * abs(real - prev) / (abs(real) + abs(prev)))
  mase_val   <- calcular_mase(real, prev, y_treino)
  umbrae_val <- calcular_umbrae(real, prev)
  entropia   <- calcular_entropia(real, prev)
  r2_val     <- cor(real, prev)^2
  
  naive_baseline <- tail(y_treino, 1)
  prev_naive     <- rep(naive_baseline, length(real))
  rmse_naive     <- Metrics::rmse(real, prev_naive)
  theil_u        <- rmse_val / rmse_naive
  
  c(RMSE     = rmse_val,
    MAE      = mae_val,
    MAPE     = mape_val,
    sMAPE    = smape_val,
    MASE     = mase_val,
    UMBRAE   = umbrae_val,
    Entropia = entropia,
    R2       = r2_val,
    Theil_U  = theil_u)
}


# 6. MODELO 1: STLF — ROLLING 1-PASSO-À-FRENTE
# Rolling: atualiza a série com o valor real a cada dia antes de
# prever o seguinte — evita degradação em horizontes longos (~1800 dias)
message("Ajustando STLF (rolling 1-passo-à-frente) ...")

prev_stlf       <- numeric(horizonte)
serie_stlf_hist <- ts_treino_multi

for (i in seq_len(horizonte)) {
  fc_tmp       <- forecast::stlf(serie_stlf_hist, h = 1)
  prev_stlf[i] <- as.numeric(fc_tmp$mean)[1]
  serie_stlf_hist <- msts(c(as.numeric(serie_stlf_hist), y_teste_real[i]),
                          seasonal.periods = c(7, 365))
  if (i %% 100 == 0)
    message(sprintf("  STLF rolling: %d/%d", i, horizonte))
}

message("STLF rolling concluído.")


# 7. MODELO 2: HOLT (TENDÊNCIA LINEAR)
# Holt não modela sazonalidade — previsão direta é válida,
# rolling não agrega ganho e seria muito custoso
message("Ajustando Holt ...")
modelo_holt <- forecast::holt(ts_treino_semanal, h = horizonte)
prev_holt   <- as.numeric(modelo_holt$mean)


# 8. MODELO 3: HOLT-DAMPED (TENDÊNCIA AMORTECIDA)
message("Ajustando Holt-Damped ...")
modelo_holt_damped <- forecast::holt(ts_treino_semanal, h = horizonte, damped = TRUE)
prev_holt_damped   <- as.numeric(modelo_holt_damped$mean)


# 9. MODELO 4: HW-ADITIVO via STLF (etsmodel = "AAA") — ROLLING
# hw() com freq=365 trava ("Frequency too high") — stlf() contorna
# decompondo via STL; rolling pelo mesmo motivo do STLF
message("Ajustando HW-Aditivo (STLF + AAA, rolling 1-passo-à-frente) ...")

prev_hw_aditivo  <- numeric(horizonte)
serie_hwadd_hist <- ts_treino_multi

for (i in seq_len(horizonte)) {
  fc_tmp             <- forecast::stlf(serie_hwadd_hist, h = 1, etsmodel = "AAA")
  prev_hw_aditivo[i] <- as.numeric(fc_tmp$mean)[1]
  serie_hwadd_hist   <- msts(c(as.numeric(serie_hwadd_hist), y_teste_real[i]),
                             seasonal.periods = c(7, 365))
  if (i %% 100 == 0)
    message(sprintf("  HW-Aditivo rolling: %d/%d", i, horizonte))
}

message("HW-Aditivo rolling concluído.")


# 10. MODELO 5: HW-MULTIPLICATIVO via STLF (etsmodel = "MAM") — ROLLING
message("Ajustando HW-Multiplicativo (STLF + MAM, rolling 1-passo-à-frente) ...")

prev_hw_mult     <- numeric(horizonte)
serie_hwmul_hist <- ts_treino_multi

for (i in seq_len(horizonte)) {
  fc_tmp           <- forecast::stlf(serie_hwmul_hist, h = 1, etsmodel = "MAM")
  prev_hw_mult[i]  <- as.numeric(fc_tmp$mean)[1]
  serie_hwmul_hist <- msts(c(as.numeric(serie_hwmul_hist), y_teste_real[i]),
                           seasonal.periods = c(7, 365))
  if (i %% 100 == 0)
    message(sprintf("  HW-Multiplicativo rolling: %d/%d", i, horizonte))
}

message("HW-Multiplicativo rolling concluído.")


# 11. CÁLCULO DE MÉTRICAS
y_treino_real <- as.numeric(ts_treino_multi)

metricas_stlf   <- calcular_metricas(y_teste_real, prev_stlf,        y_treino_real)
metricas_holt   <- calcular_metricas(y_teste_real, prev_holt,        y_treino_real)
metricas_hd     <- calcular_metricas(y_teste_real, prev_holt_damped, y_treino_real)
metricas_hw_add <- calcular_metricas(y_teste_real, prev_hw_aditivo,  y_treino_real)
metricas_hw_mul <- calcular_metricas(y_teste_real, prev_hw_mult,     y_treino_real)

tabela_metricas <- rbind(
  "STLF"              = metricas_stlf,
  "Holt"              = metricas_holt,
  "Holt-Damped"       = metricas_hd,
  "HW-Aditivo"        = metricas_hw_add,
  "HW-Multiplicativo" = metricas_hw_mul
)

cat("\n RESULTADOS - MÉTRICAS \n")
print(round(tabela_metricas, 4))


# 12. TESTES DE DIEBOLD-MARIANO
dm_stlf_holt <- forecast::dm.test(
  (y_teste_real - prev_stlf)^2,
  (y_teste_real - prev_holt)^2,
  alternative = "two.sided")
cat("\nDM: STLF vs Holt\n"); print(dm_stlf_holt)

dm_stlf_hd <- forecast::dm.test(
  (y_teste_real - prev_stlf)^2,
  (y_teste_real - prev_holt_damped)^2,
  alternative = "two.sided")
cat("\nDM: STLF vs Holt-Damped\n"); print(dm_stlf_hd)

dm_stlf_hw_add <- forecast::dm.test(
  (y_teste_real - prev_stlf)^2,
  (y_teste_real - prev_hw_aditivo)^2,
  alternative = "two.sided")
cat("\nDM: STLF vs HW-Aditivo\n"); print(dm_stlf_hw_add)

dm_stlf_hw_mult <- forecast::dm.test(
  (y_teste_real - prev_stlf)^2,
  (y_teste_real - prev_hw_mult)^2,
  alternative = "two.sided")
cat("\nDM: STLF vs HW-Multiplicativo\n"); print(dm_stlf_hw_mult)

dm_hw_mult_add <- forecast::dm.test(
  (y_teste_real - prev_hw_mult)^2,
  (y_teste_real - prev_hw_aditivo)^2,
  alternative = "two.sided")
cat("\nDM: HW-Multiplicativo vs HW-Aditivo\n"); print(dm_hw_mult_add)

dm_holt_hd <- forecast::dm.test(
  (y_teste_real - prev_holt)^2,
  (y_teste_real - prev_holt_damped)^2,
  alternative = "two.sided")
cat("\nDM: Holt vs Holt-Damped\n"); print(dm_holt_hd)

dm_holt_hw_add <- forecast::dm.test(
  (y_teste_real - prev_holt)^2,
  (y_teste_real - prev_hw_aditivo)^2,
  alternative = "two.sided")
cat("\nDM: Holt vs HW-Aditivo\n"); print(dm_holt_hw_add)

dm_holt_hw_mult <- forecast::dm.test(
  (y_teste_real - prev_holt)^2,
  (y_teste_real - prev_hw_mult)^2,
  alternative = "two.sided")
cat("\nDM: Holt vs HW-Multiplicativo\n"); print(dm_holt_hw_mult)

dm_hd_hw_add <- forecast::dm.test(
  (y_teste_real - prev_holt_damped)^2,
  (y_teste_real - prev_hw_aditivo)^2,
  alternative = "two.sided")
cat("\nDM: Holt-Damped vs HW-Aditivo\n"); print(dm_hd_hw_add)

dm_hd_hw_mult <- forecast::dm.test(
  (y_teste_real - prev_holt_damped)^2,
  (y_teste_real - prev_hw_mult)^2,
  alternative = "two.sided")
cat("\nDM: Holt-Damped vs HW-Multiplicativo\n"); print(dm_hd_hw_mult)


# 13. TABELA RESUMO — DIEBOLD-MARIANO (todos os pares)
# Consolida estatística DM, p-valor e decisão a 5% em um único objeto
lista_dm <- list(
  "STLF vs Holt"                     = dm_stlf_holt,
  "STLF vs Holt-Damped"              = dm_stlf_hd,
  "STLF vs HW-Aditivo"               = dm_stlf_hw_add,
  "STLF vs HW-Multiplicativo"        = dm_stlf_hw_mult,
  "HW-Mult vs HW-Aditivo"            = dm_hw_mult_add,
  "Holt vs Holt-Damped"              = dm_holt_hd,
  "Holt vs HW-Aditivo"               = dm_holt_hw_add,
  "Holt vs HW-Multiplicativo"        = dm_holt_hw_mult,
  "Holt-Damped vs HW-Aditivo"        = dm_hd_hw_add,
  "Holt-Damped vs HW-Multiplicativo" = dm_hd_hw_mult
)

tabela_dm <- purrr::map_df(names(lista_dm), function(par) {
  dm <- lista_dm[[par]]
  data.frame(
    Par           = par,
    Estatistica   = round(as.numeric(dm$statistic), 4),
    P_valor       = round(dm$p.value, 4),
    Significativo = ifelse(dm$p.value < 0.05, "Sim", "Não"),
    stringsAsFactors = FALSE
  )
})

cat("\n========== TABELA DIEBOLD-MARIANO ==========\n")
print(tabela_dm)

# Salvar tabela DM em .xlsx
arquivo_dm <- file.path(dir_saida, "diebold_mariano.xlsx")
wb_dm <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb_dm, "Diebold-Mariano")
openxlsx::writeData(wb_dm, "Diebold-Mariano", tabela_dm)
openxlsx::setColWidths(wb_dm, "Diebold-Mariano", cols = 1:4, widths = c(32, 14, 12, 16))
openxlsx::addStyle(wb_dm, "Diebold-Mariano",
                   openxlsx::createStyle(textDecoration = "bold", fgFill = "#4472C4",
                                         fontColour = "white"),
                   rows = 1, cols = 1:4)
openxlsx::saveWorkbook(wb_dm, arquivo_dm, overwrite = TRUE)
cat("Arquivo salvo:", arquivo_dm, "\n")


# 14. RESUMO COMPARATIVO
ranking_rmse <- order(tabela_metricas[, "RMSE"])
ranking_mae  <- order(tabela_metricas[, "MAE"])
ranking_mape <- order(tabela_metricas[, "MAPE"])

cat("\n========== RANKING POR MÉTRICA ==========\n")
cat("\nMelhor RMSE:\n");  print(round(tabela_metricas[ranking_rmse, "RMSE"], 4))
cat("\nMelhor MAE:\n");   print(round(tabela_metricas[ranking_mae,  "MAE"],  4))
cat("\nMelhor MAPE:\n");  print(round(tabela_metricas[ranking_mape, "MAPE"], 4))


# 15. SALVAR RESULTADOS - MÉTRICAS.XLSX
df_metricas_export <- as.data.frame(tabela_metricas)
df_metricas_export <- cbind(Modelo = rownames(df_metricas_export), df_metricas_export)
rownames(df_metricas_export) <- NULL

arquivo_metricas <- file.path(dir_saida, "metricas_modelos.xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Métricas")
openxlsx::writeData(wb, "Métricas", df_metricas_export)
openxlsx::setColWidths(wb, "Métricas", cols = 1:10, widths = 18)
openxlsx::addStyle(wb, "Métricas",
                   openxlsx::createStyle(textDecoration = "bold", fgFill = "#4472C4",
                                         fontColour = "white"),
                   rows = 1, cols = 1:10)
openxlsx::saveWorkbook(wb, arquivo_metricas, overwrite = TRUE)
cat("Arquivo salvo:", arquivo_metricas, "\n")


# 16. SALVAR MODELOS E RESULTADOS EM RDS
arquivo_rds <- file.path(dir_saida, "modelos_series_temporais.rds")

saveRDS(list(
  # Dados
  dados_sub          = dados_sub,
  dados_treino       = dados_treino,
  dados_teste        = dados_teste,
  ts_treino_multi    = ts_treino_multi,
  ts_treino_semanal  = ts_treino_semanal,
  y_teste_real       = y_teste_real,
  
  # Modelos (estáticos)
  modelo_holt        = modelo_holt,
  modelo_holt_damped = modelo_holt_damped,
  
  # Previsões
  prev_stlf          = prev_stlf,
  prev_holt          = prev_holt,
  prev_holt_damped   = prev_holt_damped,
  prev_hw_aditivo    = prev_hw_aditivo,
  prev_hw_mult       = prev_hw_mult,
  
  # Métricas
  tabela_metricas    = tabela_metricas,
  
  # Testes Diebold-Mariano — pares originais
  dm_stlf_holt       = dm_stlf_holt,
  dm_stlf_hd         = dm_stlf_hd,
  dm_stlf_hw_add     = dm_stlf_hw_add,
  dm_stlf_hw_mult    = dm_stlf_hw_mult,
  dm_hw_mult_add     = dm_hw_mult_add,
  
  # Testes Diebold-Mariano — pares adicionais [ADD]
  dm_holt_hd         = dm_holt_hd,
  dm_holt_hw_add     = dm_holt_hw_add,
  dm_holt_hw_mult    = dm_holt_hw_mult,
  dm_hd_hw_add       = dm_hd_hw_add,
  dm_hd_hw_mult      = dm_hd_hw_mult,
  
  # Tabela resumo DM
  tabela_dm          = tabela_dm,
  arquivo_dm         = arquivo_dm), arquivo_rds)

cat("Arquivo salvo:", arquivo_rds, "\n")

# END.
