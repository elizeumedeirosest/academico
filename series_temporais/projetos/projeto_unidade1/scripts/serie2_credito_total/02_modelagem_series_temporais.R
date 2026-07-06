############################################################
# SCRIPT: 02_MODELAGEM_SERIES_TEMPORAIS
# Objetivo: Comparacao de metodos de suavizacao exponencial
# e STLF para previsao de credito total MENSAL
# Modelos: STLF, Holt, Holt-Damped, HW-Aditivo, HW-Multiplicativo
############################################################

# Lib's
use("arrow", "dplyr", "tidyr", "forecast",
    "Metrics", "purrr", "lubridate", "openxlsx")


# CONFIGURACAO DE DIRETORIOS
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade1"

dir_processado <- file.path(caminho_base, "dataset/df_credito_total_processado")
dir_saida      <- file.path(caminho_base, "outputs/serie2")

if (!dir.exists(dir_saida)) {
  dir.create(dir_saida, recursive = TRUE, showWarnings = FALSE)
}


# 1. LEITURA DOS DADOS PROCESSADOS
arquivo_parquet <- file.path(dir_processado, "df_credito_total_processado.parquet")
df_credito <- arrow::read_parquet(arquivo_parquet)

cat("Dados carregados:", nrow(df_credito), "linhas\n")


# 2. TRATAMENTO DA SERIE MODELADA
# A serie possui zeros no inicio do historico; para evitar problemas em
# MAPE e no modelo multiplicativo, a modelagem usa apenas valores positivos.
dados_sub <- df_credito |>
  arrange(data) |>
  drop_na(credito_total_milhoes) |>
  filter(credito_total_milhoes > 0)

cat("Serie filtrada: credito total positivo\n")
cat("Periodo: de", as.character(min(dados_sub$data)),
    "a", as.character(max(dados_sub$data)), "\n")


# 3. SERIE TEMPORAL
# frequency=12 captura sazonalidade mensal
ts_mensal <- ts(dados_sub$credito_total_milhoes,
                start = c(lubridate::year(min(dados_sub$data)),
                          lubridate::month(min(dados_sub$data))),
                frequency = 12)

cat("Serie temporal criada: mensal(frequency = 12)\n")


# 4. DIVISAO TEMPORAL: TREINO (1990-2020) + TESTE (2021-2025)
# Divisao sequencial: dados futuros jamais entram no treino
ano_corte_teste <- 2021

dados_treino <- dados_sub |> filter(lubridate::year(data) <= 2020)
dados_teste  <- dados_sub |> filter(lubridate::year(data) >= ano_corte_teste)

n_treino <- nrow(dados_treino)
n_teste  <- nrow(dados_teste)
n_dados  <- nrow(dados_sub)

cat(sprintf("--> Proporcao efetiva: treino=%.1f%% | teste=%.1f%%\n",
            100 * n_treino / n_dados,
            100 * n_teste  / n_dados))

ts_treino_mensal <- ts(dados_treino$credito_total_milhoes,
                       start = c(lubridate::year(min(dados_treino$data)),
                                 lubridate::month(min(dados_treino$data))),
                       frequency = 12)

y_teste_real <- dados_teste$credito_total_milhoes
horizonte    <- length(y_teste_real)

cat("--> Serie dividida:\n")
cat("  - Treino:", n_treino, "observacoes (1990-2020)\n")
cat("  - Teste: ", n_teste,  "observacoes (2021-2025)\n")
cat("  - Horizonte de previsao:", horizonte, "meses\n")


# 5. FUNCOES AUXILIARES - METRICAS AVANCADAS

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

# Entropia (usando distribuicao dos erros)
calcular_entropia <- function(real, prev) {
  erros      <- abs(real - prev)
  erros_norm <- erros / sum(erros)
  -sum(erros_norm * log(erros_norm + 1e-10))
}

# Funcao consolidada de metricas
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

# Rolling 1-passo-a-frente
prever_rolling <- function(serie_treino, y_teste, metodo, nome_modelo) {
  previsoes  <- numeric(length(y_teste))
  serie_hist <- serie_treino
  
  for (i in seq_along(y_teste)) {
    fc_tmp <- metodo(serie_hist)
    previsoes[i] <- as.numeric(fc_tmp$mean)[1]
    
    serie_hist <- ts(c(as.numeric(serie_hist), y_teste[i]),
                     frequency = frequency(serie_treino),
                     start = start(serie_treino))
    
    if (i %% 12 == 0)
      message(sprintf("  %s rolling: %d/%d", nome_modelo, i, length(y_teste)))
  }
  
  previsoes
}


# 6. MODELO 1: STLF - ROLLING 1-PASSO-A-FRENTE
message("Ajustando STLF (rolling 1-passo-a-frente) ...")

prev_stlf <- prever_rolling(
  serie_treino = ts_treino_mensal,
  y_teste      = y_teste_real,
  metodo       = function(x) forecast::stlf(x, h = 1),
  nome_modelo  = "STLF"
)

message("STLF rolling concluido.")


# 7. MODELO 2: HOLT (TENDENCIA LINEAR)
message("Ajustando Holt ...")
modelo_holt <- forecast::holt(ts_treino_mensal, h = horizonte)
prev_holt   <- as.numeric(modelo_holt$mean)


# 8. MODELO 3: HOLT-DAMPED (TENDENCIA AMORTECIDA)
message("Ajustando Holt-Damped ...")
modelo_holt_damped <- forecast::holt(ts_treino_mensal, h = horizonte, damped = TRUE)
prev_holt_damped   <- as.numeric(modelo_holt_damped$mean)


# 9. MODELO 4: HW-ADITIVO - ROLLING
message("Ajustando HW-Aditivo (rolling 1-passo-a-frente) ...")

prev_hw_aditivo <- prever_rolling(
  serie_treino = ts_treino_mensal,
  y_teste      = y_teste_real,
  metodo       = function(x) forecast::hw(x, h = 1, seasonal = "additive"),
  nome_modelo  = "HW-Aditivo"
)

message("HW-Aditivo rolling concluido.")


# 10. MODELO 5: HW-MULTIPLICATIVO - ROLLING
message("Ajustando HW-Multiplicativo (rolling 1-passo-a-frente) ...")

prev_hw_mult <- prever_rolling(
  serie_treino = ts_treino_mensal,
  y_teste      = y_teste_real,
  metodo       = function(x) forecast::hw(x, h = 1, seasonal = "multiplicative"),
  nome_modelo  = "HW-Multiplicativo"
)

message("HW-Multiplicativo rolling concluido.")


# 11. CALCULO DE METRICAS
y_treino_real <- as.numeric(ts_treino_mensal)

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

cat("\n RESULTADOS - METRICAS \n")
print(round(tabela_metricas, 4))


# 12. TESTES DE DIEBOLD-MARIANO
calcular_dm <- function(prev_1, prev_2, nome_par) {
  dm <- forecast::dm.test(
    (y_teste_real - prev_1)^2,
    (y_teste_real - prev_2)^2,
    alternative = "two.sided")
  cat("\nDM:", nome_par, "\n"); print(dm)
  dm
}

dm_stlf_holt    <- calcular_dm(prev_stlf,        prev_holt,        "STLF vs Holt")
dm_stlf_hd      <- calcular_dm(prev_stlf,        prev_holt_damped, "STLF vs Holt-Damped")
dm_stlf_hw_add  <- calcular_dm(prev_stlf,        prev_hw_aditivo,  "STLF vs HW-Aditivo")
dm_stlf_hw_mult <- calcular_dm(prev_stlf,        prev_hw_mult,     "STLF vs HW-Multiplicativo")
dm_hw_mult_add  <- calcular_dm(prev_hw_mult,     prev_hw_aditivo,  "HW-Multiplicativo vs HW-Aditivo")
dm_holt_hd      <- calcular_dm(prev_holt,        prev_holt_damped, "Holt vs Holt-Damped")
dm_holt_hw_add  <- calcular_dm(prev_holt,        prev_hw_aditivo,  "Holt vs HW-Aditivo")
dm_holt_hw_mult <- calcular_dm(prev_holt,        prev_hw_mult,     "Holt vs HW-Multiplicativo")
dm_hd_hw_add    <- calcular_dm(prev_holt_damped, prev_hw_aditivo,  "Holt-Damped vs HW-Aditivo")
dm_hd_hw_mult   <- calcular_dm(prev_holt_damped, prev_hw_mult,     "Holt-Damped vs HW-Multiplicativo")


# 13. TABELA RESUMO - DIEBOLD-MARIANO (todos os pares)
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
    Significativo = ifelse(dm$p.value < 0.05, "Sim", "Nao"),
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

cat("\n========== RANKING POR METRICA ==========\n")
cat("\nMelhor RMSE:\n");  print(round(tabela_metricas[ranking_rmse, "RMSE"], 4))
cat("\nMelhor MAE:\n");   print(round(tabela_metricas[ranking_mae,  "MAE"],  4))
cat("\nMelhor MAPE:\n");  print(round(tabela_metricas[ranking_mape, "MAPE"], 4))


# 15. SALVAR RESULTADOS - METRICAS.XLSX
df_metricas_export <- as.data.frame(tabela_metricas)
df_metricas_export <- cbind(Modelo = rownames(df_metricas_export), df_metricas_export)
rownames(df_metricas_export) <- NULL

arquivo_metricas <- file.path(dir_saida, "metricas_modelos.xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Metricas")
openxlsx::writeData(wb, "Metricas", df_metricas_export)
openxlsx::setColWidths(wb, "Metricas", cols = 1:10, widths = 18)
openxlsx::addStyle(wb, "Metricas",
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
  ts_treino_multi    = ts_treino_mensal,
  ts_treino_semanal  = ts_treino_mensal,
  y_teste_real       = y_teste_real,
  
  # Modelos (estaticos)
  modelo_holt        = modelo_holt,
  modelo_holt_damped = modelo_holt_damped,
  
  # Previsoes
  prev_stlf          = prev_stlf,
  prev_holt          = prev_holt,
  prev_holt_damped   = prev_holt_damped,
  prev_hw_aditivo    = prev_hw_aditivo,
  prev_hw_mult       = prev_hw_mult,
  
  # Metricas
  tabela_metricas    = tabela_metricas,
  
  # Testes Diebold-Mariano
  dm_stlf_holt       = dm_stlf_holt,
  dm_stlf_hd         = dm_stlf_hd,
  dm_stlf_hw_add     = dm_stlf_hw_add,
  dm_stlf_hw_mult    = dm_stlf_hw_mult,
  dm_hw_mult_add     = dm_hw_mult_add,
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
