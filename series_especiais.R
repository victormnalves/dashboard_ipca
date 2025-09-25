# =====================
# 1. Instalação e carregamento dos pacotes necessários
# =====================
required_packages <- c("dplyr", "tidyr")
lapply(required_packages, function(pkg) {
  if (!require(pkg, character.only = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
})

# =====================
# 2. Funções utilitárias
# =====================
# Função para reponderar pesos e recalcular contribuições
reponderar_contribuicoes <- function(df, group_vars) {
  df %>%
    group_by(across(all_of(group_vars))) %>%
    mutate(
      peso_reweighted = peso / sum(peso, na.rm = TRUE),
      peso_dessaz_reweighted = peso_dessaz / sum(peso_dessaz, na.rm = TRUE),
      contribuicao_mensal_reweighted = variacao_mensal * peso_reweighted,
      contribuicao_dessaz_mensal_reweighted = variacao_dessaz_mensal * peso_dessaz_reweighted
    ) %>%
    ungroup()
}

# =====================
# 3. Criação dos dataframes menores
# =====================
# Contribuição dos grupos, subgrupos e itens para o headline
contribuicao_headline <- ipca_completo %>%
  filter(tipo_nivel %in% c("headline", "grupo", "subgrupo", "item", "subitem")) %>%
  group_by(mes_data, tipo_nivel, codigo_grupo, nome_grupo, codigo_subgrupo, nome_subgrupo, 
           codigo_item, nome_item, codigo_subitem, nome_subitem) %>%
  summarise(
    variacao_mensal = first(variacao_mensal),
    variacao_acumulada_no_ano = first(variacao_acumulada_no_ano),
    variacao_acumulada_em_12_meses = first(variacao_acumulada_em_12_meses),
    peso = sum(peso, na.rm = TRUE),
    variacao_dessaz_mensal = first(variacao_dessaz_mensal),
    variacao_dessaz_acumulada_no_ano = first(variacao_dessaz_acumulada_no_ano),
    peso_dessaz = sum(peso_dessaz, na.rm = TRUE),
    contribuicao_mensal = sum(contribuicao_mensal, na.rm = TRUE),
    contribuicao_dessaz_mensal = sum(contribuicao_dessaz_mensal, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mes_data, tipo_nivel, codigo_grupo, codigo_subgrupo, codigo_item, codigo_subitem)

# Contribuição dos subgrupos e itens para seu respectivo grupo
contribuicao_grupo <- ipca_completo %>%
  filter(tipo_nivel %in% c("subgrupo", "item", "subitem")) %>%
  reponderar_contribuicoes(group_vars = c("mes_data", "codigo_grupo")) %>%
  group_by(mes_data, codigo_grupo, nome_grupo, codigo_subgrupo, nome_subgrupo, 
           codigo_item, nome_item, codigo_subitem, nome_subitem) %>%
  summarise(
    variacao_mensal = first(variacao_mensal),
    variacao_acumulada_no_ano = first(variacao_acumulada_no_ano),
    variacao_acumulada_em_12_meses = first(variacao_acumulada_em_12_meses),
    peso_reweighted = sum(peso_reweighted, na.rm = TRUE),
    variacao_dessaz_mensal = first(variacao_dessaz_mensal),
    variacao_dessaz_acumulada_no_ano = first(variacao_dessaz_acumulada_no_ano),
    peso_dessaz_reweighted = sum(peso_dessaz_reweighted, na.rm = TRUE),
    contribuicao_mensal_reweighted = sum(contribuicao_mensal_reweighted, na.rm = TRUE),
    contribuicao_dessaz_mensal_reweighted = sum(contribuicao_dessaz_mensal_reweighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mes_data, codigo_grupo, codigo_subgrupo, codigo_item, codigo_subitem)

# Contribuição dos itens para seu respectivo subgrupo
contribuicao_subgrupo <- ipca_completo %>%
  filter(tipo_nivel %in% c("item", "subitem")) %>%
  reponderar_contribuicoes(group_vars = c("mes_data", "codigo_subgrupo")) %>%
  group_by(mes_data, codigo_grupo, nome_grupo, codigo_subgrupo, nome_subgrupo, 
           codigo_item, nome_item, codigo_subitem, nome_subitem) %>%
  summarise(
    variacao_mensal = first(variacao_mensal),
    variacao_acumulada_no_ano = first(variacao_acumulada_no_ano),
    variacao_acumulada_em_12_meses = first(variacao_acumulada_em_12_meses),
    peso_reweighted = sum(peso_reweighted, na.rm = TRUE),
    variacao_dessaz_mensal = first(variacao_dessaz_mensal),
    variacao_dessaz_acumulada_no_ano = first(variacao_dessaz_acumulada_no_ano),
    peso_dessaz_reweighted = sum(peso_dessaz_reweighted, na.rm = TRUE),
    contribuicao_mensal_reweighted = sum(contribuicao_mensal_reweighted, na.rm = TRUE),
    contribuicao_dessaz_mensal_reweighted = sum(contribuicao_dessaz_mensal_reweighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(mes_data, codigo_grupo, codigo_subgrupo, codigo_item, codigo_subitem)

