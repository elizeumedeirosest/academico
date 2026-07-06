# =============================================================================
# SCRIPT - ANÁLISE DE SÉRIES TEMPORAIS: CARGA DE ENERGIA (2020)
# Disciplina: Séries Temporais
# Dataset: Carga horária de energia elétrica (ONS) — ano de 2020
# =============================================================================
# Autor: Elizeu S. de Medeiros
# Data: 04/06/2026
#
# Descrição:
#   - Importa e organiza o dataset de carga horária de energia (formato long)
#   - Realiza análise exploratória inicial (EDA)
#   - Trata variáveis (tipos, nomes e estrutura temporal)
#   - Constrói séries temporais para análise
#   - Identifica padrões de:
#       1. Tendência
#       2. Sazonalidade
#   - Aplica o operador diferença para remoção de tendência
#   - Compara série original vs diferenciada
#   - Gera visualizações gráficas das séries
# =============================================================================


# Library's
use("readxl", "dplyr", "ggplot2", "lubridate", "fpp3")

# Diretório
setwd("~/Faculdade/Series Temporais/dataset/energia")

# Dataset
df_energia_2020 <- read_excel("carga_horaria_energia_2020.xlsx")

# Tratamento dos dados
df_energia_2020 <- df_energia_2020 |> 
  rename(
    subsistema = nom_subsistema,
    data_hora = din_instante,
    carga = val_cargaenergiahomwmed
  ) |> 
  mutate(
    subsistema = as.factor(subsistema)
  ) |> 
  select(-id_subsistema)

# EDA
skimr::skim(df_energia_2020)

# Filtrar série (Sudeste)
serie_sudeste <- df_energia_2020 |> 
  filter(subsistema == "SUDESTE") |> 
  arrange(data_hora)

# =============================================================================
# AGREGAÇÃO MENSAL
# =============================================================================
serie_mensal <- serie_sudeste |> 
  mutate(
    mes = yearmonth(data_hora),
    mes_label = format(data_hora, "%b")
  ) |> 
  group_by(mes, mes_label) |> 
  summarise(carga = mean(carga), .groups = "drop") |> 
  arrange(mes) |> 
  mutate(mes_label = factor(mes_label, levels = unique(mes_label))) |> 
  as_tsibble(index = mes)

# =============================================================================
# VISUALIZAÇÃO - SÉRIE COMPLETA (MENSAL)
# =============================================================================
g1 <- ggplot(serie_mensal, aes(x = mes_label, y = carga,  group = 1)) +
  geom_line(color = "firebrick1", linewidth = 1) +
  labs(
    title = "Série temporal (MENSAL) - Período COMPLETO (2020)",
    x = "Período (2020)",
    y = "Carga de Energia (MW médio)"
  ) + meu_tema(fonte = "LM Sans")

g1

# =============================================================================
# RECORTE: MÊS DE MARÇO
# =============================================================================
serie_marco_diaria <- serie_sudeste |> 
  filter(data_hora >= as.POSIXct("2020-03-01"),
         data_hora <= as.POSIXct("2020-03-31 23:59:59")) |> 
  mutate(data = as.Date(data_hora)) |> 
  group_by(data) |> 
  summarise(carga = mean(carga), .groups = "drop")

g2 <- ggplot(serie_marco_diaria, aes(x = data, y = carga)) +
  geom_line(color = "royalblue", linewidth = 0.9) +
  labs(
    title = "Série temporal (DIÁRIA) - Mês de Março",
    x = "Período",
    y = "Carga de Energia (MW médio)"
  ) + 
  meu_tema(fonte = "LM Sans")

g2


# TRES ULTIMOS GRAFICOS
serie_dia_tri <- serie_sudeste |>
  mutate(
    data = as.Date(data_hora),
    dia = lubridate::day(data),
    trimestre = lubridate::quarter(data),
    tri = factor(trimestre, levels = 1:4,
                 labels = c("T1", "T2", "T3", "T4"))
  ) |>
  group_by(tri, dia) |>
  summarise(carga = mean(carga), .groups = "drop")

# SEASON
g3 <- ggplot(serie_dia_tri,
             aes(x = dia, y = carga,
                 group = tri, color = tri)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Padrão diário por trimestre (2020)",
    x = "Dia do mês",
    y = "Carga de Energia",
    color = "Trimestre"
  ) +
  meu_tema(fonte = "LM Sans")

g3

# SUBSERIES
serie_plot <- serie_sudeste |>
  mutate(
    data = as.Date(data_hora),
    mes_nome = format(data, "%b"),
    dia = lubridate::day(data)
  ) |>
  group_by(mes_nome, dia) |>
  summarise(carga = mean(carga), .groups = "drop")

media_mes <- serie_plot |>
  group_by(mes_nome) |>
  summarise(media = mean(carga), .groups = "drop")

g4 <- ggplot(serie_plot, aes(x = dia, y = carga)) +
  geom_line(color = "gray60") +
  geom_point(size = 1) +
  facet_wrap(~ mes_nome, scales = "free_y") +
  geom_hline(data = media_mes,
             aes(yintercept = media),
             color = "red") +
  labs(
    title = "Subseries (por mês)",
    x = "Dia do mês",
    y = "Carga"
  ) +
  meu_tema(fonte = "LM Sans")

g4

# LAG
serie_lag <- serie_plot |>
  arrange(data) |>
  mutate(lag1 = dplyr::lag(carga, 1))

g5 <- ggplot(serie_lag, aes(x = lag1, y = carga)) +
  geom_point(color = "firebrick1") +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Lag 1", x = "Carga (t-1)", y = "Carga (t)") +
  meu_tema(fonte = "LM Sans")

g5

cat("--> FIM DO SCRIPT! <--\n")
