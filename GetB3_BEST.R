# Análise Técnica de Ações com R --------------------------------------------------
# Objetivo: Identificar sinais de compra/venda com base em indicadores técnicos
# Ativo analisado: WEGE3.SA (WEG S.A.)
# Indicadores utilizados: Preço, Volume, MACD, RSI e Médias Móveis

# Carregar bibliotecas ----------------------------------------------------------
library(yfR)       # Obtenção de dados históricos
library(ggplot2)   # Visualização gráfica
library(dplyr)     # Manipulação de dados
library(TTR)       # Indicadores técnicos
library(gridExtra) # Combinação de gráficos
library(scales)    # Formatação de escalas

# 1. Obtenção de dados históricos -----------------------------------------------
symbol <- "PMAM3.SA"       # Ticker na B3 (sufixo .SA para Yahoo Finance)
start_date <- Sys.Date() - 365  # 1 ano de dados
end_date <- Sys.Date()

dados <- yf_get(           # Busca dados do Yahoo Finance
  tickers = symbol,
  first_date = start_date,
  last_date = end_date
)

# 2. Cálculo de indicadores técnicos --------------------------------------------
dados_analise <- dados %>%
  arrange(ref_date) %>%
  mutate(
    # Volume: Comparação fechamento vs abertura para identificar força compradora/vendedora
    # (>0 = Compra Forte: fechamento acima da abertura)
    Volume_Color = ifelse(price_close > price_open, "Compra Forte", "Venda Forte"),
    
    # Médias Móveis: Tendência de curto (9 períodos) vs longo prazo (21 períodos)
    # SMA9 > SMA21 = Tendência de alta
    SMA_9 = SMA(price_close, n = 9),
    SMA_21 = SMA(price_close, n = 21),
    
    # MACD: Convergência/Divergência de Médias Móveis
    # Sinal de compra: Linha MACD cruza acima do sinal
    MACD = MACD(price_close, nFast = 12, nSlow = 26, nSig = 9),
    
    # RSI: Índice de Força Relativa
    # >70 = sobrecomprado, <30 = sobrevendido
    RSI = RSI(price_close, n = 14)
  ) %>%
  mutate(
    MACD_line = MACD[, "macd"],
    MACD_signal = MACD[, "signal"],
    Histograma_MACD = MACD_line - MACD_signal
  ) %>%
  na.omit()

# 3. Visualização gráfica -------------------------------------------------------
# Gráfico de Preço com Tendência
p_preco <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_ribbon(aes(ymin = SMA_9, ymax = SMA_21, fill = SMA_9 > SMA_21), alpha = 0.3) +
  geom_line(aes(y = price_close, color = "Preço"), linewidth = 0.8) +
  geom_line(aes(y = SMA_9, color = "MM9"), linewidth = 0.6, linetype = "dotted") +
  geom_line(aes(y = SMA_21, color = "MM21"), linewidth = 0.6, linetype = "dotted") +
  scale_color_manual(values = c("Preço" = "black", "MM9" = "blue", "MM21" = "red")) +
  scale_fill_manual(values = c("TRUE" = "lightgreen", "FALSE" = "salmon")) +
  labs(title = paste("Análise Técnica -", symbol), x = "", y = "Preço (R$)") +
  theme_minimal()

# Gráfico de Volume com Força Compradora/Vendedora
p_volume <- ggplot(dados_analise, aes(x = ref_date, y = volume, fill = Volume_Color)) +
  geom_bar(stat = "identity", width = 0.7) +
  scale_fill_manual(values = c("Compra Forte" = "darkgreen", "Venda Forte" = "darkred")) +
  labs(x = "", y = "Volume") +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  theme_minimal()

# Gráfico MACD com Histograma
p_macd <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_bar(aes(y = Histograma_MACD, fill = Histograma_MACD > 0), stat = "identity", width = 0.3) +
  geom_line(aes(y = MACD_line, color = "MACD"), linewidth = 0.7) +
  geom_line(aes(y = MACD_signal, color = "Sinal"), linewidth = 0.7) +
  scale_color_manual(values = c("MACD" = "darkorange", "Sinal" = "purple")) +
  scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "darkred")) +
  labs(x = "", y = "MACD") +
  theme_minimal()

# Gráfico RSI com Zonas Críticas
p_rsi <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_line(aes(y = RSI, color = "RSI"), linewidth = 0.7) +
  geom_hline(yintercept = c(30, 70), linetype = "dashed", color = "red") +
  geom_ribbon(aes(ymin = 30, ymax = 70), fill = "gray90", alpha = 0.3) +
  annotate("text", x = min(dados_analise$ref_date), y = 75, label = "Sobrecompra", color = "darkred", size = 3) +
  annotate("text", x = min(dados_analise$ref_date), y = 25, label = "Sobrevenda", color = "darkgreen", size = 3) +
  scale_color_manual(values = c("RSI" = "darkblue")) +
  labs(x = "Data", y = "RSI") +
  ylim(0, 100) +
  theme_minimal()

# 4. Análise Técnica Final ------------------------------------------------------
ultimo <- tail(dados_analise, 1)

# Critérios Técnicos:
sinal_macd <- ultimo$MACD_line > ultimo$MACD_signal       # MACD acima do sinal = positivo
sinal_rsi <- between(ultimo$RSI, 40, 70)                # RSI entre 40-70 = zona neutra/alta
sinal_media <- ultimo$SMA_9 > ultimo$SMA_21             # MM curta acima da longa = tendência alta
sinal_volume <- ultimo$Volume_Color == "Compra Forte"   # Volume de compra predominante

# Pontuação dos Sinais
pontuacao <- sum(sinal_macd, sinal_rsi, sinal_media, sinal_volume)

# Determinar Recomendação
recomendacao <- case_when(
  pontuacao >= 3 ~ "COMPRA: Forte convergência de sinais técnicos positivos",
  pontuacao == 2 ~ "NEUTRA: Sinais mistos, aguardar confirmação",
  pontuacao <= 1 ~ "VENDA: Predomínio de sinais negativos",
  TRUE ~ "INDETERMINADO"
)

# 5. Exibir Resultados ----------------------------------------------------------
grid.arrange(p_preco, p_volume, p_macd, p_rsi, ncol = 1, heights = c(2, 1, 1, 1))

cat("\n\n=== ANÁLISE TÉCNICA FINAL ===")
cat("\nAtivo:", symbol)
cat("\nÚltimo Fechamento:", ultimo$price_close)
cat("\nSMA9/SMA21:", round(ultimo$SMA_9,2), "/", round(ultimo$SMA_21,2))
cat("\nMACD Status:", ifelse(sinal_macd, "Positivo (MACD > Sinal)", "Negativo (MACD < Sinal)"))
cat("\nRSI Atual:", round(ultimo$RSI,1), "-", ifelse(ultimo$RSI > 70, "Sobrecompra",
                                                     ifelse(ultimo$RSI < 30, "Sobrevenda", "Neutro")))
cat("\nVolume Recente:", ifelse(sinal_volume, "Compra Forte", "Venda Forte"))
cat("\nPontuação Técnica:", pontuacao, "/4")
cat("\nRecomendação:", recomendacao, "\n")