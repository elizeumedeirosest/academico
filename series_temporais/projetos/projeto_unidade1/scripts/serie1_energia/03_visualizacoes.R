############################################################
# SCRIPT: 03_VISUALIZACOES
# Objetivo: Gráficos de avaliação dos modelos de previsão
#
# Gráficos gerados:
#   g1.  Série completa (treino + teste) — sem previsões
#   g2.  Real vs Previsto — STLF
#   g3.  Real vs Previsto — Holt
#   g4.  Real vs Previsto — Holt-Damped
#   g5.  Real vs Previsto — HW-Aditivo
#   g6.  Real vs Previsto — HW-Multiplicativo
#   g7.  Resíduos ao longo do tempo por modelo
#   g8.  Distribuição dos erros (histograma + densidade)
#   g9.  Comparativo de métricas em barras (RMSE, MAE, MAPE, R²)
#   g10. Heatmap de métricas normalizadas
#   g11. Heatmap de p-valores — Diebold-Mariano
#   g12. Intervalos de confiança DM + boxplot de d_t
############################################################

# Libs
use("ggplot2", "dplyr", "tidyr", "purrr", "lubridate",
    "patchwork", "scales", "tibble", "shadowtext", "openxlsx")


# CONFIGURAÇÃO
caminho_base <- "C:/Users/Elize/OneDrive/Documentos/Faculdade/Series Temporais/projetos/projeto_unidade1"
dir_saida    <- file.path(caminho_base, "outputs/serie1")
dir_graficos <- file.path(dir_saida, "graficos")

if (!dir.exists(dir_graficos)) {
  dir.create(dir_graficos, recursive = TRUE, showWarnings = FALSE)
}


# LEITURA DOS RESULTADOS
arquivo_rds <- file.path(dir_saida, "modelos_series_temporais.rds")
res         <- readRDS(arquivo_rds)

# Extrair objetos
dados_sub        <- res$dados_sub
dados_treino     <- res$dados_treino
dados_teste      <- res$dados_teste
ts_treino_multi  <- res$ts_treino_multi
y_teste_real     <- res$y_teste_real
tabela_metricas  <- res$tabela_metricas
tabela_dm        <- res$tabela_dm

prev_stlf        <- res$prev_stlf
prev_holt        <- res$prev_holt
prev_holt_damped <- res$prev_holt_damped
prev_hw_aditivo  <- res$prev_hw_aditivo
prev_hw_mult     <- res$prev_hw_mult

# Objetos DM individuais — usados para reconstruir d_t no g12
lista_dm <- list(
  "STLF vs Holt"                     = list(dm = res$dm_stlf_holt,    e1 = (y_teste_real - prev_stlf)^2,        e2 = (y_teste_real - prev_holt)^2),
  "STLF vs Holt-Damped"              = list(dm = res$dm_stlf_hd,      e1 = (y_teste_real - prev_stlf)^2,        e2 = (y_teste_real - prev_holt_damped)^2),
  "STLF vs HW-Aditivo"               = list(dm = res$dm_stlf_hw_add,  e1 = (y_teste_real - prev_stlf)^2,        e2 = (y_teste_real - prev_hw_aditivo)^2),
  "STLF vs HW-Multiplicativo"        = list(dm = res$dm_stlf_hw_mult, e1 = (y_teste_real - prev_stlf)^2,        e2 = (y_teste_real - prev_hw_mult)^2),
  "HW-Mult vs HW-Aditivo"            = list(dm = res$dm_hw_mult_add,  e1 = (y_teste_real - prev_hw_mult)^2,     e2 = (y_teste_real - prev_hw_aditivo)^2),
  "Holt vs Holt-Damped"              = list(dm = res$dm_holt_hd,      e1 = (y_teste_real - prev_holt)^2,        e2 = (y_teste_real - prev_holt_damped)^2),
  "Holt vs HW-Aditivo"               = list(dm = res$dm_holt_hw_add,  e1 = (y_teste_real - prev_holt)^2,        e2 = (y_teste_real - prev_hw_aditivo)^2),
  "Holt vs HW-Multiplicativo"        = list(dm = res$dm_holt_hw_mult, e1 = (y_teste_real - prev_holt)^2,        e2 = (y_teste_real - prev_hw_mult)^2),
  "Holt-Damped vs HW-Aditivo"        = list(dm = res$dm_hd_hw_add,    e1 = (y_teste_real - prev_holt_damped)^2, e2 = (y_teste_real - prev_hw_aditivo)^2),
  "Holt-Damped vs HW-Multiplicativo" = list(dm = res$dm_hd_hw_mult,   e1 = (y_teste_real - prev_holt_damped)^2, e2 = (y_teste_real - prev_hw_mult)^2)
)

n_treino <- nrow(dados_treino)
n_teste  <- nrow(dados_teste)
n_dados  <- nrow(dados_sub)

datas_treino <- dados_treino$data
datas_teste  <- dados_teste$data

# Paleta de cores por modelo
cores_modelos <- c(
  "Real"              = "gray",
  "STLF"              = "royalblue",
  "Holt"              = "darkorange",
  "Holt-Damped"       = "green",
  "HW-Aditivo"        = "firebrick1",
  "HW-Multiplicativo" = "darkblue")

nomes_modelos <- c("STLF", "Holt", "Holt-Damped", "HW-Aditivo", "HW-Multiplicativo")

# DataFrame longo de previsões - TESTE
df_prev <- data.frame(
  data                = datas_teste,
  Real                = y_teste_real,
  STLF                = prev_stlf,
  Holt                = prev_holt,
  `Holt-Damped`       = prev_holt_damped,
  `HW-Aditivo`        = prev_hw_aditivo,
  `HW-Multiplicativo` = prev_hw_mult,
  check.names = FALSE
) |>
  pivot_longer(-data, names_to = "Modelo", values_to = "valor") |>
  mutate(Modelo = factor(Modelo, levels = c("Real", nomes_modelos)))

# DataFrame de resíduos
df_res <- data.frame(
  data                = datas_teste,
  STLF                = y_teste_real - prev_stlf,
  Holt                = y_teste_real - prev_holt,
  `Holt-Damped`       = y_teste_real - prev_holt_damped,
  `HW-Aditivo`        = y_teste_real - prev_hw_aditivo,
  `HW-Multiplicativo` = y_teste_real - prev_hw_mult,
  check.names = FALSE
) |>
  pivot_longer(-data, names_to = "Modelo", values_to = "residuo") |>
  mutate(Modelo = factor(Modelo, levels = nomes_modelos))


# FUNÇÃO AUXILIAR: real vs previsto individual por modelo
# RMSE e R² anotados no canto superior esquerdo do gráfico
plot_real_vs_prev <- function(modelo_nome, prev_vec, cor) {
  
  data.frame(data = datas_teste, real = y_teste_real, previsto = prev_vec) |>
    ggplot(aes(x = data)) +
    geom_line(aes(y = real),
              color = "gray", linewidth = 0.5, alpha = 1) +
    geom_line(aes(y = previsto),
              color = cor, linewidth = 0.6, alpha = 1) +
    labs(title    = paste("Real vs Previsto —", modelo_nome),
         subtitle = "Cinza escuro = real  |  Colorido = previsto pelo modelo",
         x = NULL, y = "Energia (MWmed)") +
    meu_tema(estilo = 2, fonte = "Arial")
}


# 1. GRÁFICO g1: SÉRIE COMPLETA — SEM PREVISÕES
# Treino em cinza claro; teste em preto — apenas a série histórica real
df_serie_completa <- bind_rows(
  data.frame(data = datas_treino, valor = as.numeric(ts_treino_multi), periodo = "Treino"),
  data.frame(data = datas_teste,  valor = y_teste_real, periodo = "Teste"))

g1 <- ggplot(df_serie_completa, aes(x = data, y = valor, color = periodo)) +
  geom_line(linewidth = 0.45) +
  scale_color_manual(values = c("Treino" = "gray", "Teste" = "royalblue"),
                     name = NULL) +
  labs(title    = "Carga de Energia — Série Histórica Completa",
       subtitle = "Cinza = treino (2000–2020)  |  Preto = teste (2021–2025)",
       x = "Ano", y = "Energia (MWmed)") +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(legend.position = "bottom")


# 2–6. GRÁFICOS g2–g6: RECORTE DO TESTE — REAL vs PREVISTO
g2 <- plot_real_vs_prev("STLF", prev_stlf, cores_modelos["STLF"])
g3 <- plot_real_vs_prev("Holt", prev_holt, cores_modelos["Holt"])
g4 <- plot_real_vs_prev("Holt-Damped", prev_holt_damped, cores_modelos["Holt-Damped"])
g5 <- plot_real_vs_prev("HW-Aditivo", prev_hw_aditivo, cores_modelos["HW-Aditivo"])
g6 <- plot_real_vs_prev("HW-Multiplicativo", prev_hw_mult, cores_modelos["HW-Multiplicativo"])


# 7. GRÁFICO g7: RESÍDUOS AO LONGO DO TEMPO
g7 <- ggplot(df_res, aes(x = data, y = residuo, color = Modelo)) +
  geom_line(linewidth = 0.4, alpha = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "black", linewidth = 0.6) +
  facet_wrap(~ Modelo, nrow = 3, scales = "free_y") +
  scale_color_manual(values = cores_modelos[nomes_modelos], guide = "none") +
  labs(title    = "Resíduos ao Longo do Tempo por Modelo",
       subtitle = "Ideal: flutuação aleatória em torno de zero sem padrão visível",
       x = NULL, y = "Resíduo (MWmed)") +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(legend.position = "none")


# 8. GRÁFICO g8: DISTRIBUIÇÃO DOS ERROS (histograma + densidade)
g8 <- ggplot(df_res, aes(x = residuo, fill = Modelo, color = Modelo)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 40, alpha = 0.4, position = "identity") +
  geom_density(linewidth = 0.8, alpha = 0) +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "black", linewidth = 0.7) +
  facet_wrap(~ Modelo, nrow = 2) +
  scale_fill_manual(values  = cores_modelos[nomes_modelos], guide = "none") +
  scale_color_manual(values = cores_modelos[nomes_modelos], guide = "none") +
  labs(title    = "Distribuição dos Erros de Previsão por Modelo",
       subtitle = "Ideal: distribuição centrada em zero e simétrica",
       x = "Resíduo (MWmed)", y = "Densidade") +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(legend.position = "none")


# 9. GRÁFICO g9: COMPARATIVO DE MÉTRICAS EM BARRAS
metricas_plot <- c("RMSE", "MAE", "MAPE", "R2")

df_metricas <- as.data.frame(tabela_metricas) |>
  rownames_to_column("Modelo") |>
  filter(Modelo %in% nomes_modelos) |>
  select(Modelo, all_of(metricas_plot)) |>
  pivot_longer(
    -Modelo,
    names_to = "Metrica",
    values_to = "valor") |>
  mutate(
    Metrica = factor(Metrica, levels = metricas_plot)) |>
  group_by(Metrica) |>
  mutate(
    rank_val = case_when(
      Metrica == "R2" ~ rank(-valor),
      TRUE            ~ rank(valor)),
    top3 = rank_val <= 3,
    ordem = case_when(
      Metrica == "R2" ~ valor,
      TRUE            ~ -valor),
    cor_barra = ifelse(top3, cores_modelos[Modelo], "gray75"),
    label = case_when(
      Metrica == "RMSE" ~ sprintf("%.2f", valor),
      Metrica == "MAE"  ~ sprintf("%.2f", valor),
      Metrica == "MAPE" ~ sprintf("%.2f%%", valor * 100),
      Metrica == "R2"   ~ sprintf("%.1f%%", valor * 100))) |>
  ungroup()

g9 <- ggplot(
  df_metricas,
  aes(x = reorder(Modelo, ordem), y = valor, fill = cor_barra)) +
  geom_col(width = 0.7) +
  # Rótulos para modelos fora do top-3
  geom_text(
    data = subset(df_metricas, !top3),
    aes(label = label),
    position = position_stack(vjust = 0.5),
    size = 3.5,
    color = "black") +
  # Rótulos para o top-3
  shadowtext::geom_shadowtext(
    data = subset(df_metricas, top3),
    aes(label = label),
    position = position_stack(vjust = 0.5),
    size = 4,
    fontface = "bold",
    color = "white",
    bg.colour = "black",
    bg.r = 0.09) +
  scale_fill_identity() +
  facet_wrap(~ Metrica, scales = "free", nrow = 2) +
  coord_flip(clip = "off") +
  labs(
    title = "Comparativo de Métricas por Modelo",
    subtitle = paste(
      "Colorido = top-3 em cada métrica", "|", "Cinza = demais modelos"), x = NULL, y = NULL) +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(legend.position = "none", panel.grid.major.y = element_blank())


# 10. GRÁFICO g10: HEATMAP DE MÉTRICAS NORMALIZADAS
# Normaliza 0-1: menor erro → score alto (verde); R² mantém direto
metricas_heatmap <- c("RMSE", "MAE", "MAPE", "sMAPE", "MASE",
                      "UMBRAE", "Theil_U", "R2")

df_heat <- as.data.frame(tabela_metricas) |>
  rownames_to_column("Modelo") |>
  filter(Modelo %in% nomes_modelos) |>
  select(Modelo, all_of(metricas_heatmap)) |>
  pivot_longer(-Modelo, names_to = "Metrica", values_to = "valor") |>
  group_by(Metrica) |>
  mutate(
    valor_norm = case_when(
      Metrica == "R2" ~ (valor - min(valor)) / (max(valor) - min(valor) + 1e-10),
      TRUE            ~ 1 - (valor - min(valor)) / (max(valor) - min(valor) + 1e-10)
    )
  ) |>
  ungroup() |>
  mutate(
    Modelo  = factor(Modelo,  levels = rev(nomes_modelos)),
    Metrica = factor(Metrica, levels = metricas_heatmap)
  )

g10 <- ggplot(df_heat, aes(x = Metrica, y = Modelo, fill = valor_norm)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = round(valor, 3)), size = 3, fontface = "bold") +
  scale_fill_gradient2(
    low      = "#D73027",
    mid      = "#FFFFBF",
    high     = "#1A9850",
    midpoint = 0.5,
    name     = "Score\n(verde = melhor)"
  ) +
  labs(title    = "Heatmap de Métricas — Todas as Métricas Normalizadas",
       subtitle = "Verde = melhor desempenho  |  Vermelho = pior desempenho",
       x = NULL, y = NULL) +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1, face = "bold"),
        axis.text.y = element_text(face = "bold"))


# 11. GRÁFICO g11: INTERVALOS DE CONFIANÇA DM
# DataFrame de IC
df_dm_ic <- purrr::map_df(names(lista_dm), function(par) {
  obj        <- lista_dm[[par]]
  dm         <- obj$dm
  d          <- obj$e1 - obj$e2
  diff_media <- mean(d)
  se         <- sd(d) / sqrt(length(d))
  t_crit     <- qt(0.975, df = length(d) - 1)

  data.frame(
    Par           = par,
    diff_media    = diff_media,
    ic_low        = diff_media - t_crit * se,
    ic_high       = diff_media + t_crit * se,
    p_valor       = dm$p.value,
    significativo = ifelse(dm$p.value < 0.05, "Significativo", "Não significativo"),
    stringsAsFactors = FALSE)}) |>
  arrange(diff_media) |>
  mutate(Par = factor(Par, levels = Par))

g11 <- ggplot(df_dm_ic,
              aes(x = diff_media, y = Par, color = significativo)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "firebrick1", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = ic_low, xmax = ic_high),
                 height = 0.25, linewidth = 0.7) + geom_point(size = 3) +
  scale_color_manual(
    values = c("Significativo"     = "royalblue", "Não significativo" = "black"),
    name = NULL) +
  labs(title    = "Intervalos de Confiança 95% — Teste Diebold-Mariano",
       subtitle = "Intervalos que não cruzam zero indicam diferença significativa a 5%",
       x = "Diferença média dos erros quadráticos",
       y = NULL) +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(legend.position = "bottom",
        axis.text.y     = element_text(face = "bold"))


# 12. GRÁFICO g12: BOXPLOT DE d_t
# DataFrame de d_t
df_dm_box <- purrr::map_df(names(lista_dm), function(par) {
  obj <- lista_dm[[par]]
  data.frame(Par = par, d   = obj$e1 - obj$e2,
    stringsAsFactors = FALSE)}) |>
  mutate(Par = factor(Par, levels = levels(df_dm_ic$Par)))

g12 <- ggplot(df_dm_box, aes(x = d, y = Par)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "firebrick1", linewidth = 0.8) +
  geom_boxplot(fill = "green",
               outlier.size = 0.6,
               outlier.alpha = 0.3,
               linewidth = 0.5) +
  labs(title    = "Distribuição da diferença dos erros quadráticos por Par",
       subtitle = "Caixa à direita de zero indica maior erro do primeiro modelo",
       x = "Diferença dos erros quadráticos (MWmed²)",
       y = NULL) +
  meu_tema(estilo = 2, fonte = "Arial")


# 13. TABELA DESCRITIVA
tabela_descritiva <- dados_sub |>
  summarise(
    Serie = "Carga de Energia - Sudeste",
    Observacoes = n(),
    Data_Inicial = min(data),
    Data_Final = max(data),
    Minimo = min(energia_MWmed, na.rm = TRUE),
    Q1 = quantile(energia_MWmed, 0.25, na.rm = TRUE),
    Media = mean(energia_MWmed, na.rm = TRUE),
    Mediana = median(energia_MWmed, na.rm = TRUE),
    Q3 = quantile(energia_MWmed, 0.75, na.rm = TRUE),
    Maximo = max(energia_MWmed, na.rm = TRUE),
    Desvio_Padrao = sd(energia_MWmed, na.rm = TRUE),
    Coeficiente_Variacao = Desvio_Padrao / Media
  )

arquivo_descritiva <- file.path(dir_saida, "tabela_descritiva.xlsx")
wb_desc <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb_desc, "Descritiva")
openxlsx::writeData(wb_desc, "Descritiva", tabela_descritiva)
openxlsx::setColWidths(wb_desc, "Descritiva", cols = 1:ncol(tabela_descritiva), widths = 18)
openxlsx::saveWorkbook(wb_desc, arquivo_descritiva, overwrite = TRUE)
cat("Arquivo salvo:", arquivo_descritiva, "\n")


# 14. BOXPLOT DESCRITIVO POR MES
meses_pt <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun",
              "Jul", "Ago", "Set", "Out", "Nov", "Dez")

df_box_mes <- dados_sub |>
  mutate(mes = factor(month(data), levels = 1:12, labels = meses_pt))

g13 <- ggplot(df_box_mes, aes(x = mes, y = energia_MWmed)) +
  geom_boxplot(fill = "royalblue", alpha = 0.45,
               outlier.alpha = 0.25, outlier.size = 0.5) +
  labs(title = "Distribuicao Mensal da Carga de Energia",
       subtitle = "Boxplot por mes para avaliar variacao sazonal ao longo do ano",
       x = "Mes", y = "Energia (MWmed)") +
  meu_tema(estilo = 2, fonte = "Arial")


# 15. RECORTE DE UM ANO COMPLETO
ano_recorte <- 2024
df_recorte <- dados_sub |> filter(year(data) == ano_recorte)

g14 <- ggplot(df_recorte, aes(x = data, y = energia_MWmed)) +
  geom_line(color = "royalblue", linewidth = 0.5) +
  labs(title = paste("Recorte da Serie de Energia -", ano_recorte),
       subtitle = "Visualizacao anual para destacar oscilacoes de curto prazo",
       x = "Data", y = "Energia (MWmed)") +
  meu_tema(estilo = 2, fonte = "Arial")


# 16. DIAGNOSTICO DO MELHOR MODELO
melhor_modelo <- rownames(tabela_metricas)[which.min(tabela_metricas[, "RMSE"])]

lista_prev <- list(
  "STLF" = prev_stlf,
  "Holt" = prev_holt,
  "Holt-Damped" = prev_holt_damped,
  "HW-Aditivo" = prev_hw_aditivo,
  "HW-Multiplicativo" = prev_hw_mult
)

residuo_melhor <- y_teste_real - lista_prev[[melhor_modelo]]

df_res_melhor <- data.frame(
  data = datas_teste,
  residuo = residuo_melhor
)

g15 <- ggplot(df_res_melhor, aes(x = data, y = residuo)) +
  geom_line(color = "royalblue", linewidth = 0.45) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(title = paste("Residuos ao Longo do Tempo -", melhor_modelo),
       subtitle = "Diagnostico temporal do modelo com menor RMSE",
       x = NULL, y = "Residuo (MWmed)") +
  meu_tema(estilo = 2, fonte = "Arial")

acf_melhor <- stats::acf(residuo_melhor, lag.max = 60, plot = FALSE, na.action = na.pass)
df_acf <- data.frame(
  lag = as.numeric(acf_melhor$lag),
  acf = as.numeric(acf_melhor$acf)
) |>
  filter(lag > 0)

limite_acf <- 1.96 / sqrt(length(residuo_melhor))

g16 <- ggplot(df_acf, aes(x = lag, y = acf)) +
  geom_col(fill = "royalblue", width = 0.7) +
  geom_hline(yintercept = c(-limite_acf, limite_acf),
             linetype = "dashed", color = "firebrick1") +
  geom_hline(yintercept = 0, color = "black") +
  labs(title = paste("ACF dos Residuos -", melhor_modelo),
       subtitle = "Linhas tracejadas indicam limite aproximado de significancia",
       x = "Defasagem", y = "Autocorrelacao") +
  meu_tema(estilo = 2, fonte = "Arial")

df_ljung <- data.frame(lag = 1:30) |>
  mutate(
    p_valor = purrr::map_dbl(lag, ~ stats::Box.test(residuo_melhor, lag = .x,
                                                     type = "Ljung-Box")$p.value),
    decisao = ifelse(p_valor < 0.05, "Autocorrelacao", "Sem evidencia")
  )

arquivo_ljung <- file.path(dir_saida, "ljung_box.xlsx")
wb_ljung <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb_ljung, "Ljung-Box")
openxlsx::writeData(wb_ljung, "Ljung-Box", df_ljung)
openxlsx::saveWorkbook(wb_ljung, arquivo_ljung, overwrite = TRUE)
cat("Arquivo salvo:", arquivo_ljung, "\n")

g17 <- ggplot(df_ljung, aes(x = lag, y = p_valor, color = decisao)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0.05, linetype = "dashed", color = "firebrick1") +
  scale_color_manual(values = c("Autocorrelacao" = "firebrick1",
                                "Sem evidencia" = "royalblue"), name = NULL) +
  labs(title = paste("Teste de Ljung-Box -", melhor_modelo),
       subtitle = "P-valores por defasagem para os residuos do melhor modelo",
       x = "Defasagem", y = "P-valor") +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(legend.position = "bottom")


# 17. ERRO MEDIO POR MES - TODOS OS MODELOS
todos_modelos <- nomes_modelos

df_erro_mes <- purrr::map_df(todos_modelos, function(mod) {
  data.frame(
    data = datas_teste,
    Modelo = mod,
    erro_abs = abs(y_teste_real - lista_prev[[mod]])
  )
}) |>
  mutate(mes = factor(month(data), levels = 1:12, labels = meses_pt)) |>
  group_by(Modelo, mes) |>
  summarise(MAE_medio = mean(erro_abs, na.rm = TRUE), .groups = "drop") |>
  mutate(
    Modelo = factor(Modelo, levels = todos_modelos),
    destaque = Modelo == melhor_modelo
  )

g18 <- ggplot() +
  geom_line(data = df_erro_mes,
            aes(x = as.numeric(mes), y = MAE_medio, color = Modelo,
                linewidth = destaque, alpha = destaque)) +
  geom_point(data = df_erro_mes,
             aes(x = as.numeric(mes), y = MAE_medio, color = Modelo,
                 alpha = destaque),
             size = 2.2) +
  scale_x_continuous(breaks = seq_along(meses_pt), labels = meses_pt) +
  scale_color_manual(values = cores_modelos[todos_modelos], name = NULL) +
  scale_linewidth_manual(values = c("TRUE" = 1.1, "FALSE" = 0.55), guide = "none") +
  scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.55), guide = "none") +
  labs(title = "Erro Medio por Mes entre Modelos",
       subtitle = paste("Linha destacada = menor RMSE global:", melhor_modelo),
       x = "Mes", y = "MAE medio (MWmed)") +
  meu_tema(estilo = 2, fonte = "Arial") +
  theme(legend.position = "bottom")


# SALVAR GRÁFICOS
salvar <- function(grafico, nome, largura = 14, altura = 7) {
  caminho <- file.path(dir_graficos, paste0(nome, ".tiff"))
  ggsave(caminho, plot = grafico,
         width = largura, height = altura, dpi = 150, bg = "white")
  cat("Salvo:", caminho, "\n")}

salvar(g1,  "g01_serie_completa",           largura = 16, altura = 6)
salvar(g2,  "g02_real_vs_prev_stlf",        largura = 14, altura = 5)
salvar(g3,  "g03_real_vs_prev_holt",        largura = 14, altura = 5)
salvar(g4,  "g04_real_vs_prev_holt_damped", largura = 14, altura = 5)
salvar(g5,  "g05_real_vs_prev_hw_aditivo",  largura = 14, altura = 5)
salvar(g6,  "g06_real_vs_prev_hw_mult",     largura = 14, altura = 5)
salvar(g7,  "g07_residuos_tempo",           largura = 14, altura = 10)
salvar(g8,  "g08_distribuicao_erros",       largura = 14, altura = 8)
salvar(g9,  "g09_comparativo_metricas",     largura = 13, altura = 8)
salvar(g10, "g10_heatmap_metricas",         largura = 12, altura = 6)
salvar(g11, "g11_intervalos_dm", largura = 14, altura = 7) 
salvar(g12, "g12_boxplot_dm", largura = 14, altura = 7)
salvar(g13, "g13_boxplot_mensal", largura = 14, altura = 6)
salvar(g14, "g14_recorte_um_ano", largura = 14, altura = 5)
salvar(g15, "g15_residuos_melhor_modelo", largura = 14, altura = 5)
salvar(g16, "g16_acf_residuos_melhor_modelo", largura = 12, altura = 5)
salvar(g17, "g17_ljung_box_melhor_modelo", largura = 12, altura = 5)
salvar(g18, "g18_ganho_erro_mensal", largura = 14, altura = 6)


# END.
