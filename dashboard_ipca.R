# Dashboard IPCA - Visualizações

# Carregue os pacotes necessários
library(ggplot2)
library(dplyr)
library(slider)

# Carregue a base processada, se necessário (ajuste o caminho conforme sua necessidade)
# Exemplo: dados_ipca <- readRDS('dados_ipca.rds')
# Ou: dados_ipca <- read.csv('dados_ipca.csv')

# Agrupar apenas por grupo e data (sem metodologia)
dados_dashboard <- dados_ipca %>%
  group_by(data, grupo_padronizado) %>%
  summarise(
    variacao = sum(variacao, na.rm = TRUE),
    contribuicao_pp = sum(contribuicao_pp, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(grupo_padronizado, data) %>%
  group_by(grupo_padronizado) %>%
  mutate(
    variacao_anual = slide_dbl(variacao, ~ prod(1 + .x, na.rm = TRUE) - 1, .before = 11, .complete = TRUE),
    contribuicao_anual = slide_dbl(contribuicao_pp, ~ sum(.x, na.rm = TRUE), .before = 11, .complete = TRUE)
  ) %>%
  ungroup()

# Headline: valores mais recentes do IPCA geral
geral <- dados_dashboard %>% filter(grupo_padronizado == "Índice Geral")
valor_mais_recente <- geral %>% filter(data == max(data, na.rm = TRUE))
cat("Headline IPCA Geral\n")
cat("Mês:", valor_mais_recente$data_formatada, "\n")
cat("Variação mensal (%):", round(valor_mais_recente$variacao * 100, 2), "\n")
cat("Variação anual (%):", round(valor_mais_recente$variacao_anual * 100, 2), "\n\n")

# Gráfico: Variação mensal dos grupos
ggplot(dados_dashboard, aes(x = data, y = variacao * 100, color = grupo_padronizado)) +
  geom_line(size = 1) +
  theme_minimal() +
  labs(title = "Variação mensal dos grupos do IPCA", x = "Data", y = "Variação mensal (%)", color = "Grupo")

# Gráfico: Variação anual dos grupos
ggplot(dados_dashboard, aes(x = data, y = variacao_anual * 100, color = grupo_padronizado)) +
  geom_line(size = 1) +
  theme_minimal() +
  labs(title = "Variação anual dos grupos do IPCA (12 meses)", x = "Data", y = "Variação anual (%)", color = "Grupo")

# Gráfico: Contribuição mensal dos grupos
ggplot(dados_dashboard %>% filter(grupo_padronizado != "Índice Geral"),
       aes(x = data, y = contribuicao_pp, fill = grupo_padronizado)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  labs(title = "Contribuição mensal dos grupos para o IPCA (p.p.)", x = "Data", y = "Contribuição mensal (p.p.)", fill = "Grupo")

# Gráfico: Contribuição anual dos grupos
ggplot(dados_dashboard %>% filter(grupo_padronizado != "Índice Geral"),
       aes(x = data, y = contribuicao_anual, fill = grupo_padronizado)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  labs(title = "Contribuição anual dos grupos para o IPCA (p.p., 12 meses)", x = "Data", y = "Contribuição anual (p.p.)", fill = "Grupo")

# Gráfico 2: Variação acumulada em 12 meses (exemplo para Alimentação e bebidas)
ggplot(
  dados_ipca %>% filter(grupo_padronizado == "Alimentação e bebidas"),
  aes(x = data, y = variacao_12m * 100, color = metodologia)
) +
  geom_line(size = 1) +
  theme_minimal() +
  labs(title = "Variação acumulada em 12 meses - Alimentação e bebidas", x = "Data", y = "Variação 12 meses (%)", color = "Metodologia")

# Gráfico 3: Comparação das metodologias
ggplot(dados_ipca, aes(x = data, y = variacao, color = metodologia, linetype = metodologia)) +
  geom_line() +
  facet_wrap(~descricao, scales = "free_y") +
  theme_minimal() +
  labs(title = "Variação mensal dos grupos do IPCA - POF 2008 vs 2018", x = "Data", y = "Variação (%)", color = "Metodologia") 