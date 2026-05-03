# Instalar pacotes necessários (se necessário)
# install.packages(c("BatchGetSymbols", "ggplot2", "dplyr", "TTR", "gridExtra"))

# Carregar bibliotecas
library(BatchGetSymbols)
library(ggplot2)
library(dplyr)
library(TTR)
library(gridExtra)

# 1. Obter dados históricos da WEGE3 (Yahoo Finance)
symbol <- "WEGE3.SA" # .SA para ativos brasileiros
start_date <- Sys.Date() - 180
end_date <- Sys.Date()

# Baixar dados
dados_weg <- BatchGetSymbols(
  tickers = symbol,
  first.date = start_date,
  last.date = end_date,
  thresh.bad.data = 0.5
)[[2]]

# 2. Calcular indicadores técnicos
dados_weg <- dados_weg %>%
  arrange(ref.date) %>%
  mutate(
    SMA_20 = SMA(price.close, n = 20),
    MACD = MACD(price.close, nFast = 12, nSlow = 26, nSig = 9),
    RSI = RSI(price.close, n = 14)
  ) %>%
  mutate(
    MACD_line = MACD[, "macd"],
    MACD_signal = MACD[, "signal"]
  ) %>%
  select(-MACD) %>%
  na.omit()

# 3. Criar gráficos (mesmo código anterior)
p_preco <- ggplot(dados_weg, aes(x = ref.date)) +
  geom_line(aes(y = price.close, color = "Preço"), size = 0.8) +
  geom_line(aes(y = SMA_20, color = "SMA 20"), size = 0.8) +
  scale_color_manual(values = c("Preço" = "blue", "SMA 20" = "red")) +
  labs(title = "WEGE3 - Preço e SMA 20", x = "", y = "Preço (R$)") +
  theme_minimal()

p_macd <- ggplot(dados_weg, aes(x = ref.date)) +
  geom_line(aes(y = MACD_line, color = "MACD"), size = 0.8) +
  geom_line(aes(y = MACD_signal, color = "Sinal"), size = 0.8) +
  geom_bar(aes(y = MACD_line - MACD_signal), 
           stat = "identity", width = 0.2, fill = "gray") +
  labs(x = "", y = "MACD") +
  theme_minimal()

p_rsi <- ggplot(dados_weg, aes(x = ref.date)) +
  geom_line(aes(y = RSI, color = "RSI"), size = 0.8) +
  geom_hline(yintercept = c(30, 70), linetype = "dashed", color = "red") +
  labs(x = "Data", y = "RSI") +
  ylim(0, 100) +
  theme_minimal()

# Exibir gráficos combinados
grid.arrange(p_preco, p_macd, p_rsi, ncol = 1, heights = c(2, 1, 1))