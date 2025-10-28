# -------------------------------------------------------------------------
# SCRIPT PARA ANÁLISE E PREVISÃO DA INFLAÇÃO (IPCA) COM MODELO ARMA/ARIMA
# -------------------------------------------------------------------------


# PASSO 1: CARREGAR OS PACOTES
# -------------------------------------------------------------------------
# O 'rbcb' busca os dados. 'tidyverse' para manipulação e gráficos.
# 'forecast' é o pacote principal para modelagem de séries temporais.
# 'tseries' contém testes estatísticos como o de estacionariedade.
# Se necessário, instale-os:
# install.packages(c("rbcb", "tidyverse", "forecast", "tseries", "lubridate"))

library(rbcb)
library(tidyverse)
library(forecast)
library(tseries)
library(lubridate)


# PASSO 2: EXTRAIR E PREPARAR OS DADOS DA INFLAÇÃO (IPCA)
# -------------------------------------------------------------------------
# Código 433: IPCA - Variação mensal. Vamos pegar dados desde 2002.
cat("Buscando dados do IPCA no Banco Central...\n")
ipca_raw <- rbcb::get_series(433, start_date = "2002-01-01")

# O modelo precisa de um objeto de série temporal (`ts`).
# Vamos criar um, especificando a data de início e a frequência (12 = mensal).
ipca_ts <- ts(ipca_raw$`433`,
              start = c(2002, 1),
              frequency = 12)

cat("Dados extraídos e convertidos para formato de série temporal.\n")


# PASSO 3: ANÁLISE EXPLORATÓRIA
# -------------------------------------------------------------------------
# Vamos visualizar a série para entender seus padrões.
cat("Plotando a série histórica do IPCA...\n")
autoplot(ipca_ts) +
  labs(
    title = "Inflação Mensal (IPCA) no Brasil",
    x = "Ano",
    y = "Variação Percentual (%)",
    caption = "Fonte: Banco Central do Brasil"
  ) +
  theme_minimal()


# PASSO 4: VERIFICAR ESTACIONARIEDADE
# -------------------------------------------------------------------------
# Modelos ARMA exigem que a série seja estacionária (média e variância constantes).
# Vamos usar o Teste Aumentado de Dickey-Fuller (ADF).
# Hipótese Nula (H0): A série NÃO é estacionária (possui raiz unitária).
# Se o p-valor for < 0.05, rejeitamos H0 e consideramos a série estacionária.
cat("\nRealizando Teste de Estacionariedade (ADF)...\n")
adf.test(ipca_ts)

# O resultado provavelmente mostrará um p-valor baixo, indicando que a série
# da inflação em si é estacionária, então não precisaremos diferenciá-la.
# Se não fosse, o auto.arima() faria a diferenciação necessária.


# PASSO 5: IDENTIFICAÇÃO E AJUSTE DO MODELO ARMA/ARIMA
# -------------------------------------------------------------------------
# Em vez de analisar manualmente os gráficos ACF/PACF, usaremos a função
# auto.arima(). Ela testa diferentes combinações de p, d, q e seleciona
# o melhor modelo com base no critério de informação (AICc).
cat("\nAjustando o melhor modelo ARIMA automaticamente...\n")
modelo_ipca <- auto.arima(ipca_ts, trace = TRUE)

# Exibir o resumo do melhor modelo encontrado
cat("\n--- Resumo do Modelo Selecionado ---\n")
print(summary(modelo_ipca))


# PASSO 6: DIAGNÓSTICO DO MODELO
# -------------------------------------------------------------------------
# Um bom modelo deve ter resíduos que se parecem com "ruído branco"
# (sem padrões ou autocorrelação).
# A função checkresiduals() nos dá um diagnóstico completo.
cat("\nVerificando os resíduos do modelo...\n")
checkresiduals(modelo_ipca)
# Interpretação:
# 1. Gráfico de resíduos: devem parecer aleatórios em torno de zero.
# 2. ACF dos resíduos: nenhuma barra deve passar significativamente da linha azul.
# 3. Teste de Ljung-Box: queremos um p-valor ALTO (> 0.05), indicando que
#    não há autocorrelação significativa nos resíduos.


# PASSO 7: REALIZAR A PREVISÃO
# -------------------------------------------------------------------------
# Vamos usar o modelo ajustado para prever os próximos 12 meses.
cat("\nRealizando a previsão para os próximos 12 meses...\n")
previsao_ipca <- forecast(modelo_ipca, h = 12)

# Exibir os valores previstos
print(previsao_ipca)


# PASSO 8: VISUALIZAR A PREVISÃO
# -------------------------------------------------------------------------
# O autoplot() do pacote forecast cria um gráfico excelente da série
# original junto com a previsão e os intervalos de confiança.
cat("\nPlotando o gráfico da previsão...\n")
autoplot(previsao_ipca) +
  labs(
    title = "Previsão da Inflação (IPCA) para os Próximos 12 Meses",
    x = "Ano",
    y = "Variação Percentual (%)",
    caption = "Modelo ARIMA ajustado com a função auto.arima()"
  ) +
  theme_minimal()
