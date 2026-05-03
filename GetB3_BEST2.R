# ANÁLISE TÉCNICA COMPLETA COM CANDLESTICK ========================================
# Pacotes necessários ------------------------------------------------------------
# install.packages(c("yfR", "ggplot2", "dplyr", "TTR", "gridExtra", "scales", "tidyquant"))
library(yfR)         # Obtenção de dados
library(ggplot2)     # Visualização gráfica
library(dplyr)       # Manipulação de dados
library(TTR)         # Indicadores técnicos
library(gridExtra)   # Layout de gráficos
library(scales)      # Formatação de eixos
library(tidyquant)   # Gráficos de candlestick

# Configurações ------------------------------------------------------------------
symbol <- "WEGE3.SA"   # Ativo analisado
start_date <- Sys.Date() - 365  # 1 ano de dados
end_date <- Sys.Date()

# 1. Obtenção de dados históricos ------------------------------------------------
dados <- yf_get(
  tickers = symbol,
  first_date = start_date,
  last_date = end_date
)

# 2. Processamento e cálculo de indicadores --------------------------------------
dados_analise <- dados %>%
  arrange(ref_date) %>%
  mutate(
    # Médias Móveis (Tendência)
    SMA_9 = SMA(price_close, n = 9),     # Média Curta (9 dias)
    SMA_21 = SMA(price_close, n = 21),   # Média Longa (21 dias)
    
    # Volume Direcional
    Volume_Color = ifelse(price_close > price_open, 
                          "Compra Forte", "Venda Forte"), # Força do movimento
    
    # Momentum (MACD)
    MACD = MACD(price_close, nFast = 12, nSlow = 26, nSig = 9), # Convergência de médias
    MACD_line = MACD[, "macd"],
    MACD_signal = MACD[, "signal"],
    Histograma_MACD = MACD_line - MACD_signal,
    
    # Força Relativa (RSI)
    RSI = RSI(price_close, n = 14)       # Oscilador de momentum
  ) %>%
  na.omit()

# 3. Construção dos Gráficos -----------------------------------------------------

# Gráfico de Candlestick com Médias Móveis
p_candle <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_ribbon(aes(ymin = SMA_9, ymax = SMA_21, fill = SMA_9 > SMA_21), 
              alpha = 0.2, show.legend = FALSE) +
  geom_candlestick(aes(open = price_open, high = price_high,
                       low = price_low, close = price_close),
                   colour_up = "#1a9850", colour_down = "#d73027",
                   fill_up = "#1a9850", fill_down = "#d73027",
                   size = 0.6) +
  geom_line(aes(y = SMA_9, color = "MM9"), linewidth = 0.8, alpha = 0.8) +
  geom_line(aes(y = SMA_21, color = "MM21"), linewidth = 0.8, alpha = 0.8) +
  scale_color_manual(
    name = "Médias Móveis",
    values = c("MM9" = "#4575b4", "MM21" = "#fdae61"),
    guide = guide_legend(override.aes = list(alpha = 1))
  ) +
  scale_fill_manual(values = c("TRUE" = "#e0f3f8", "FALSE" = "#fee090")) +
  labs(title = paste("Candlestick -", symbol),
       subtitle = paste("Período:", start_date, "a", end_date),
       x = "", y = "Preço (R$)") +
  theme_minimal() +
  theme(legend.position = "top")

# Gráfico de Volume Direcional
p_volume <- ggplot(dados_analise, aes(x = ref_date, y = volume/1e6, fill = Volume_Color)) +
  geom_bar(stat = "identity", width = 0.7) +
  scale_fill_manual(
    name = "Força do Volume",
    values = c("Compra Forte" = "#1a9850", "Venda Forte" = "#d73027"),
    labels = c("Compra Dominante", "Venda Dominante")
  ) +
  labs(x = "", y = "Volume (mi)") +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  theme_minimal()

# Gráfico MACD com Histograma
p_macd <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_bar(aes(y = Histograma_MACD, fill = Histograma_MACD > 0), 
           stat = "identity", width = 0.3) +
  geom_line(aes(y = MACD_line, color = "MACD"), linewidth = 0.7) +
  geom_line(aes(y = MACD_signal, color = "Sinal"), linewidth = 0.7) +
  scale_color_manual(
    name = "Linhas MACD",
    values = c("MACD" = "#2b83ba", "Sinal" = "#d7191c")
  ) +
  scale_fill_manual(values = c("TRUE" = "#abdda4", "FALSE" = "#fdae61")) +
  labs(x = "", y = "MACD") +
  theme_minimal()

# Gráfico RSI com Zonas
p_rsi <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_line(aes(y = RSI, color = "RSI"), linewidth = 0.7) +
  geom_hline(yintercept = c(30, 70), linetype = "dashed", color = "gray40") +
  geom_ribbon(aes(ymin = 30, ymax = 70), fill = "#ffffbf", alpha = 0.2) +
  annotate("text", x = min(dados_analise$ref_date), y = 75, 
           label = "Sobrecompra", color = "#d7191c", size = 3) +
  annotate("text", x = min(dados_analise$ref_date), y = 25, 
           label = "Sobrevenda", color = "#1a9641", size = 3) +
  scale_color_manual(values = c("RSI" = "#762a83")) +
  labs(x = "Data", y = "RSI") +
  ylim(0, 100) +
  theme_minimal()

# 4. Análise Técnica Automatizada ------------------------------------------------
ultimo <- tail(dados_analise, 1)

# Critérios Técnicos
sinais <- list(
  MACD = ultimo$MACD_line > ultimo$MACD_signal,
  RSI = between(ultimo$RSI, 40, 70),
  Tendencia = ultimo$SMA_9 > ultimo$SMA_21,
  Volume = ultimo$Volume_Color == "Compra Forte",
  Candle = ultimo$price_close > ultimo$price_open
)

# Classificação Final
pontuacao <- sum(unlist(sinais))
recomendacao <- case_when(
  pontuacao >= 4 ~ "COMPRA FORTE 📈",
  pontuacao == 3 ~ "COMPRA MODERADA ⬆️",
  pontuacao == 2 ~ "NEUTRO ⏸️",
  pontuacao == 1 ~ "VENDA MODERADA ⬇️",
  pontuacao == 0 ~ "VENDA FORTE 📉"
)

# 5. Exibição dos Resultados -----------------------------------------------------
grid.arrange(
  p_candle, p_volume, p_macd, p_rsi,
  ncol = 1,
  heights = c(3, 1, 1, 1)
)

cat("\n\u001b[36m============= ANÁLISE TÉCNICA CONSOLIDADA =============\u001b[0m\n")
cat("\n\u001b[34m[Indicadores Chave]\u001b[0m")
cat("\n Preço Fechamento:", sprintf("R$ %.2f", ultimo$price_close))
cat("\n MM9/MM21:", sprintf("%.2f / %.2f", ultimo$SMA_9, ultimo$SMA_21),
    ifelse(sinais$Tendencia, "(Tendência ↑)", "(Tendência ↓)"))
cat("\n MACD:", sprintf("%.3f (Sinal: %.3f)", ultimo$MACD_line, ultimo$MACD_signal),
    ifelse(sinais$MACD, "\u001b[32m↑\u001b[0m", "\u001b[31m↓\u001b[0m"))
cat("\n RSI:", sprintf("%.1f", ultimo$RSI), 
    case_when(
      ultimo$RSI > 70 ~ "(Sobrecompra)",
      ultimo$RSI < 30 ~ "(Sobrevenda)",
      TRUE ~ "(Neutro)"
    ))
cat("\n Volume:", sprintf("%.1f mi", ultimo$volume/1e6),
    ifelse(sinais$Volume, "\u001b[32mComprador\u001b[0m", "\u001b[31mVendedor\u001b[0m"))

cat("\n\n\u001b[34m[Recomendação Técnica]\u001b[0m")
cat("\n ", recomendacao, "(", pontuacao, "/5 sinais positivos)\n")