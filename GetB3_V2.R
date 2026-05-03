# Instalar pacotes necessários (se necessário)
# install.packages(c("yfR", "ggplot2", "dplyr", "TTR", "gridExtra", "scales"))

# Carregar bibliotecas
library(yfR)
library(ggplot2)
library(dplyr)
library(TTR)
library(gridExtra)
library(scales)

# 1. Obter dados históricos
symbol <- "WEGE3.SA"
start_date <- Sys.Date() - 365
end_date <- Sys.Date()

dados <- yf_get(
  tickers = symbol,
  first_date = start_date,
  last_date = end_date
)

# 2. Processar dados
dados_analise <- dados %>%
  arrange(ref_date) %>%
  mutate(
    buyer_seller = ifelse(price_close > lag(price_close), "Comprador", "Vendedor"),
    SMA_9 = SMA(price_close, n = 9),
    SMA_21 = SMA(price_close, n = 21),
    Volume_Color = ifelse(price_close > price_open, "Compra Forte", "Venda Forte"),
    MACD = MACD(price_close, nFast = 12, nSlow = 26, nSig = 9),
    RSI = RSI(price_close, n = 14)
  ) %>%
  mutate(
    MACD_line = MACD[, "macd"],
    MACD_signal = MACD[, "signal"],
    Histograma_MACD = MACD_line - MACD_signal
  ) %>%
  na.omit()

# 3. Criar gráficos
p_preco <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_ribbon(aes(ymin = SMA_9, ymax = SMA_21, fill = SMA_9 > SMA_21), alpha = 0.3) +
  geom_line(aes(y = price_close, color = "Preço"), linewidth = 0.8) +
  geom_line(aes(y = SMA_9, color = "MM9"), linewidth = 0.6, linetype = "dotted") +
  geom_line(aes(y = SMA_21, color = "MM21"), linewidth = 0.6, linetype = "dotted") +
  scale_color_manual(values = c("Preço" = "black", "MM9" = "blue", "MM21" = "red")) +
  scale_fill_manual(values = c("TRUE" = "lightgreen", "FALSE" = "salmon")) +
  labs(title = paste("Análise WEGE3 -", Sys.Date()), x = "", y = "Preço (R$)") +
  theme_minimal()

p_volume <- ggplot(dados_analise, aes(x = ref_date, y = volume, fill = Volume_Color)) +
  geom_bar(stat = "identity", width = 0.7) +
  scale_fill_manual(values = c("Compra Forte" = "darkgreen", "Venda Forte" = "darkred")) +
  labs(x = "", y = "Volume") +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  theme_minimal()

p_macd <- ggplot(dados_analise, aes(x = ref_date)) +
  geom_bar(aes(y = Histograma_MACD, fill = Histograma_MACD > 0), stat = "identity", width = 0.3) +
  geom_line(aes(y = MACD_line, color = "MACD"), linewidth = 0.7) +
  geom_line(aes(y = MACD_signal, color = "Sinal"), linewidth = 0.7) +
  scale_color_manual(values = c("MACD" = "darkorange", "Sinal" = "purple")) +
  scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "darkred")) +
  labs(x = "", y = "MACD") +
  theme_minimal()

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

# 4. Exibir gráficos (VERSÃO CORRIGIDA)
grid.arrange(
  p_preco,
  p_volume,
  p_macd,
  p_rsi,
  ncol = 1,
  heights = c(2, 1, 1, 1)
)