
# ============================================================================
# ANÁLISE DE SUBNOTIFICAÇÃO DE CRIMES CIBERNÉTICOS
# Método: Regressão Binomial Negativa
# Benchmark: Santa Catarina (SC)
# VERSÃO ATUALIZADA
# ============================================================================

# Carregar bibliotecas necessárias
library(readxl)
library(MASS)        
library(dplyr)
library(tidyr)
library(ggplot2)
library(writexl)     

# ============================================================================
# 1. CARREGAR OS DADOS
# ============================================================================

# Caminhos dos arquivos ATUALIZADOS
caminho_sc <- "/Users/a.carolinafarias/Desktop/PLANILHAS/1/SC_DADOS_CONSOLIDADOS_1.xlsx"
caminho_sp <- "/Users/a.carolinafarias/Desktop/PLANILHAS/1/SP_DADOS_CONSOLIDADOS_1.xlsx"

# Ler dados
dados_sc <- read_excel(caminho_sc)
dados_sp <- read_excel(caminho_sp)

# Visualizar estrutura
cat("=== DADOS DE SANTA CATARINA ===\n")
print(head(dados_sc))
print(str(dados_sc))

cat("\n=== DADOS DE SÃO PAULO ===\n")
print(head(dados_sp))
print(str(dados_sp))

# ============================================================================
# 2. PREPARAÇÃO DOS DADOS
# ============================================================================

cat("\n=== PREPARANDO DADOS ===\n")

# IMPORTANTE: 
# - PIX foi instituído em 2020/2021
# - IPs maliciosos têm cobertura parcial
# 

# Função para preparar dados
preparar_dados <- function(df, nome_estado) {
  df_limpo <- df %>%
    filter(!is.na(QTD_BO) & !is.na(PCT_EDU_SUPERIOR) & !is.na(POPULACAO)) %>%
    filter(POPULACAO > 0) %>%
    mutate(
      # Tratamento PIX (NA para anos sem PIX)
      QTD_PIX = ifelse(is.na(QTD_PIX), 0, QTD_PIX),
      TEM_PIX = ifelse(ANO >= 2021, 1, 0),
      
      # Tratamento TAXA_URBANIZACAO (manter NA se ausente)
      TAXA_URBANIZACAO = ifelse(is.na(TAXA_URBANIZACAO), NA, TAXA_URBANIZACAO),
      
      # Tratamento IPs MALICIOSOS (substituir NA por 0)
      QTD_IPS_MALICIOSOS = ifelse(is.na(QTD_IPS_MALICIOSOS), 0, QTD_IPS_MALICIOSOS),
      TEM_IP_DADOS = ifelse(QTD_IPS_MALICIOSOS > 0, 1, 0),
      
      # Variáveis derivadas
      PIX_PER_CAPITA = QTD_PIX / POPULACAO,
      BO_PER_10MIL = (QTD_BO / POPULACAO) * 10000,
      IPS_PER_10MIL = (QTD_IPS_MALICIOSOS / POPULACAO) * 10000,
      
      # Transformações logarítmicas
      LOG_POPULACAO = log(POPULACAO + 1),
      LOG_PIX = log(QTD_PIX + 1),
      LOG_IPS = log(QTD_IPS_MALICIOSOS + 1)
    )
  
  # Estatísticas
  cat("\n--- Estatísticas de", nome_estado, "---\n")
  cat("Total de observações:", nrow(df_limpo), "\n")
  cat("Anos disponíveis:", paste(sort(unique(df_limpo$ANO)), collapse = ", "), "\n")
  cat("Observações sem PIX (2019-2020):", sum(df_limpo$ANO %in% c(2019, 2020)), "\n")
  cat("Observações com PIX (2021+):", sum(df_limpo$ANO >= 2021), "\n")
  cat("Taxa Urbanização - NAs:", sum(is.na(df_limpo$TAXA_URBANIZACAO)), "\n")
  cat("IPs Maliciosos - Zeros (sem dados):", sum(df_limpo$QTD_IPS_MALICIOSOS == 0), "\n")
  cat("IPs Maliciosos - Com dados:", sum(df_limpo$QTD_IPS_MALICIOSOS > 0), "\n")
  
  return(df_limpo)
}

dados_sc_limpo <- preparar_dados(dados_sc, "SANTA CATARINA")
dados_sp_limpo <- preparar_dados(dados_sp, "SÃO PAULO")

# Remover observações com TAXA_URBANIZACAO NA (necessário para o modelo)
dados_sc_modelo <- dados_sc_limpo %>% filter(!is.na(TAXA_URBANIZACAO))
dados_sp_modelo <- dados_sp_limpo %>% filter(!is.na(TAXA_URBANIZACAO))

cat("\n--- Dados finais para modelagem ---\n")
cat("SC - Observações válidas:", nrow(dados_sc_modelo), "\n")
cat("SP - Observações válidas:", nrow(dados_sp_modelo), "\n")

# ============================================================================
# 3. TREINAR MODELO EM SANTA CATARINA (BENCHMARK)
# ============================================================================

cat("\n=== TREINAMENTO DO MODELO (SANTA CATARINA) ===\n")

# Modelo COMPLETO de Regressão Binomial Negativa
# Incluindo as NOVAS variáveis: TAXA_URBANIZACAO e LOG_IPS (IPs maliciosos)
modelo_bnr <- glm.nb(
  QTD_BO ~ PCT_EDU_SUPERIOR + 
    LOG_PIX + 
    LOG_POPULACAO + 
    TAXA_URBANIZACAO + 
    LOG_IPS + 
    TEM_PIX + 
    factor(ANO),
  data = dados_sc_modelo
)

# Resumo do modelo
cat("\n--- RESUMO DO MODELO ---\n")
print(summary(modelo_bnr))

# Métricas de ajuste
cat("\n--- MÉTRICAS DE AJUSTE ---\n")
cat("Parâmetro Theta (dispersão):", modelo_bnr$theta, "\n")
cat("AIC:", AIC(modelo_bnr), "\n")
cat("BIC:", BIC(modelo_bnr), "\n")
cat("Log-Likelihood:", logLik(modelo_bnr), "\n")

# Análise de significância das variáveis
cat("\n--- SIGNIFICÂNCIA DAS VARIÁVEIS ---\n")
coef_summary <- summary(modelo_bnr)$coefficients
vars_significativas <- rownames(coef_summary)[coef_summary[, "Pr(>|z|)"] < 0.05]
cat("Variáveis significativas (p < 0.05):\n")
print(vars_significativas)

# ============================================================================
# 4. PREVER CRIMES ESPERADOS EM SÃO PAULO
# ============================================================================

cat("\n=== PREVISÃO PARA SÃO PAULO ===\n")

# Fazer previsões
dados_sp_modelo$CRIMES_PREVISTOS <- predict(
  modelo_bnr, 
  newdata = dados_sp_modelo, 
  type = "response"
)

# Calcular subnotificação
dados_sp_resultado <- dados_sp_modelo %>%
  mutate(
    CRIMES_REGISTRADOS = QTD_BO,
    SUBNOTIFICACAO_ABSOLUTA = CRIMES_PREVISTOS - CRIMES_REGISTRADOS,
    TAXA_SUBNOTIFICACAO = ((CRIMES_PREVISTOS - CRIMES_REGISTRADOS) / CRIMES_PREVISTOS) * 100,
    # Ajustar valores negativos (casos onde há mais registros que o previsto)
    TAXA_SUBNOTIFICACAO = ifelse(TAXA_SUBNOTIFICACAO < 0, 0, TAXA_SUBNOTIFICACAO)
  )

# ============================================================================
# 5. RESULTADOS AGREGADOS
# ============================================================================

cat("\n=== RESULTADOS GLOBAIS - SÃO PAULO ===\n")

# Total por ano
resultados_ano <- dados_sp_resultado %>%
  group_by(ANO) %>%
  summarise(
    Total_Registrados = sum(CRIMES_REGISTRADOS),
    Total_Previstos = round(sum(CRIMES_PREVISTOS)),
    Subnotificacao_Absoluta = round(sum(SUBNOTIFICACAO_ABSOLUTA)),
    Taxa_Subnotificacao_Media = round(mean(TAXA_SUBNOTIFICACAO, na.rm = TRUE), 1),
    Municipios_Analisados = n()
  )

print(resultados_ano)

# Total consolidado
cat("\n--- RESULTADO CONSOLIDADO (TODOS OS ANOS) ---\n")
total_registrados <- sum(dados_sp_resultado$CRIMES_REGISTRADOS)
total_previstos <- sum(dados_sp_resultado$CRIMES_PREVISTOS)
total_subnotificacao <- total_previstos - total_registrados
taxa_media_subnot <- mean(dados_sp_resultado$TAXA_SUBNOTIFICACAO, na.rm = TRUE)

cat("Total de Crimes Registrados:", total_registrados, "\n")
cat("Total de Crimes Previstos:", round(total_previstos), "\n")
cat("Subnotificação Absoluta Estimada:", round(total_subnotificacao), "\n")
cat("Taxa Média de Subnotificação:", round(taxa_media_subnot, 1), "%\n")
cat("Taxa Global de Subnotificação:", 
    round((total_subnotificacao / total_previstos) * 100, 1), "%\n")

# ============================================================================
# 6. ANÁLISE POR MUNICÍPIO
# ============================================================================

cat("\n=== TOP 10 MUNICÍPIOS COM MAIOR SUBNOTIFICAÇÃO ===\n")

top_municipios <- dados_sp_resultado %>%
  group_by(MUNICIPIO) %>%
  summarise(
    Registrados = sum(CRIMES_REGISTRADOS),
    Previstos = round(sum(CRIMES_PREVISTOS)),
    Subnotificacao = round(sum(SUBNOTIFICACAO_ABSOLUTA)),
    Taxa_Subnot = round(mean(TAXA_SUBNOTIFICACAO, na.rm = TRUE), 1),
    Populacao_Media = round(mean(POPULACAO)),
    Taxa_Urbanizacao_Media = round(mean(TAXA_URBANIZACAO, na.rm = TRUE), 1)
  ) %>%
  arrange(desc(Subnotificacao)) %>%
  head(10)

print(top_municipios)

# ============================================================================
# 7. ANÁLISE DO IMPACTO DAS NOVAS VARIÁVEIS
# ============================================================================

cat("\n=== ANÁLISE DO IMPACTO DAS VARIÁVEIS ===\n")

# Coeficientes do modelo
coefs <- coef(modelo_bnr)

cat("\n--- Impacto das variáveis (coeficientes) ---\n")
cat("Taxa de Urbanização:", round(coefs["TAXA_URBANIZACAO"], 4), "\n")
cat("IPs Maliciosos (LOG):", round(coefs["LOG_IPS"], 4), "\n")
cat("Educação Superior:", round(coefs["PCT_EDU_SUPERIOR"], 4), "\n")
cat("PIX (LOG):", round(coefs["LOG_PIX"], 4), "\n")
cat("População (LOG):", round(coefs["LOG_POPULACAO"], 4), "\n")

# Interpretar coeficientes
cat("\n--- INTERPRETAÇÃO (efeito multiplicativo) ---\n")
cat("1% aumento em Urbanização → ", 
    round((exp(coefs["TAXA_URBANIZACAO"]) - 1) * 100, 2), "% de mudança nos crimes\n")
cat("1 unidade aumento em LOG_IPS → ", 
    round((exp(coefs["LOG_IPS"]) - 1) * 100, 2), "% de mudança nos crimes\n")

# ============================================================================
# 8. VISUALIZAÇÕES
# ============================================================================

# Gráfico 1: Evolução temporal
grafico_evolucao <- ggplot(resultados_ano, aes(x = ANO)) +
  geom_line(aes(y = Total_Registrados, color = "Registrados"), linewidth = 1.2) +
  geom_line(aes(y = Total_Previstos, color = "Previstos"), linewidth = 1.2) +
  geom_point(aes(y = Total_Registrados, color = "Registrados"), size = 3) +
  geom_point(aes(y = Total_Previstos, color = "Previstos"), size = 3) +
  scale_color_manual(values = c("Registrados" = "#E74C3C", "Previstos" = "#3498DB")) +
  labs(
    title = "Evolução dos Crimes Cibernéticos em Pernambuco",
    subtitle = "Comparação entre crimes registrados e previstos (modelo com urbanização e IPs maliciosos)",
    x = "Ano",
    y = "Quantidade de Crimes",
    color = "Categoria"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom"
  )

print(grafico_evolucao)

# Gráfico 2: Taxa de subnotificação por ano
grafico_taxa <- ggplot(resultados_ano, aes(x = ANO, y = Taxa_Subnotificacao_Media)) +
  geom_col(fill = "#E67E22", alpha = 0.8) +
  geom_text(aes(label = paste0(Taxa_Subnotificacao_Media, "%")), 
            vjust = -0.5, fontface = "bold") +
  labs(
    title = "Taxa Média de Subnotificação por Ano",
    subtitle = "São Paulo",
    x = "Ano",
    y = "Taxa de Subnotificação (%)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

print(grafico_taxa)

# Gráfico 3: Relação Urbanização vs Subnotificação
grafico_urbanizacao <- dados_sp_resultado %>%
  group_by(MUNICIPIO) %>%
  summarise(
    Taxa_Urbanizacao = mean(TAXA_URBANIZACAO, na.rm = TRUE),
    Taxa_Subnot = mean(TAXA_SUBNOTIFICACAO, na.rm = TRUE)
  ) %>%
  ggplot(aes(x = Taxa_Urbanizacao, y = Taxa_Subnot)) +
  geom_point(alpha = 0.6, size = 3, color = "#9B59B6") +
  geom_smooth(method = "lm", se = TRUE, color = "#3498DB") +
  labs(
    title = "Relação: Taxa de Urbanização vs Taxa de Subnotificação",
    subtitle = "Municípios de São Paulo",
    x = "Taxa de Urbanização (%)",
    y = "Taxa de Subnotificação (%)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14))

print(grafico_urbanizacao)

# ============================================================================
# 9. EXPORTAR RESULTADOS EM EXCEL
# ============================================================================

cat("\n=== EXPORTANDO RESULTADOS ===\n")

# Criar lista de dataframes para exportar
lista_resultados <- list(
  "Detalhado" = dados_sp_resultado %>%
    select(MUNICIPIO, ANO, POPULACAO, TAXA_URBANIZACAO, QTD_IPS_MALICIOSOS,
           PCT_EDU_SUPERIOR, QTD_PIX, QTD_BO, CRIMES_PREVISTOS, 
           SUBNOTIFICACAO_ABSOLUTA, TAXA_SUBNOTIFICACAO),
  
  "Por_Ano" = resultados_ano,
  
  "Top_Municipios" = top_municipios,
  
  "Resumo_Geral" = data.frame(
    Indicador = c("Total Crimes Registrados", "Total Crimes Previstos", 
                  "Subnotificação Absoluta", "Taxa Média Subnotificação (%)",
                  "Taxa Global Subnotificação (%)", "Total de Observações"),
    Valor = c(total_registrados, round(total_previstos), 
              round(total_subnotificacao), round(taxa_media_subnot, 1),
              round((total_subnotificacao / total_previstos) * 100, 1),
              nrow(dados_sp_resultado))
  )
)

# Exportar para Excel com múltiplas abas
write_xlsx(lista_resultados, "RESULTADOS_SUBNOTIFICACAO_SP_COMPLETO_1.xlsx")

cat("✓ Arquivo exportado: RESULTADOS_SUBNOTIFICACAO_PE_COMPLETO.xlsx\n")
cat("  (Contém 4 abas: Detalhado, Por_Ano, Top_Municipios, Resumo_Geral)\n")

# ============================================================================
# 10. DIAGNÓSTICO DO MODELO
# ============================================================================

cat("\n=== DIAGNÓSTICO DO MODELO ===\n")

# Gráficos de diagnóstico
par(mfrow = c(2, 2))
plot(modelo_bnr)
par(mfrow = c(1, 1))

cat("\n=== ANÁLISE CONCLUÍDA COM SUCESSO ===\n")
cat("Modelo treinado com as novas variáveis:\n")
cat("✓ TAXA_URBANIZACAO\n")
cat("✓ QTD_IPS_MALICIOSOS (transformado em LOG_IPS)\n")
cat("✓ Todas as variáveis anteriores mantidas\n")
