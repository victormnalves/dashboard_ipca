# =====================
# 1. Instalação e carregamento dos pacotes necessários
# =====================
required_packages <- c("sidrar", "dplyr", "janitor", "stringr", "tidyr", "stringi", "lubridate")
lapply(required_packages, function(pkg) {
  if (!require(pkg, character.only = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
})

# =====================
# 2. Funções utilitárias
# =====================
# Download de dados SIDRA ano a ano
baixar_sidra_ano_a_ano <- function(x, anos, ...) {
  bind_rows(lapply(anos, function(ano) {
    get_sidra(x = x, period = paste0(ano, "01-", ano, "12"), ...)
  }))
}

# Filtro robusto de variáveis
filtrar_variavel <- function(df, nome_variavel) {
  nome_variavel_ascii <- stringi::stri_trans_general(nome_variavel, "Latin-ASCII")
  df %>%
    mutate(variavel_ascii = stringi::stri_trans_general(variavel, "Latin-ASCII")) %>%
    filter(tolower(variavel_ascii) == tolower(nome_variavel_ascii)) %>%
    select(-variavel_ascii)
}

# Filtro, seleção e preparação de dados
filtrar_e_preparar <- function(df, nome_variavel) {
  filtrar_variavel(df, nome_variavel) %>%
    select(variavel, valor, mes_codigo, mes, 
           geral_grupo_subgrupo_item_e_subitem_codigo, 
           geral_grupo_subgrupo_item_e_subitem, 
           any_of("hierarquia_superior")) %>%
    mutate(valor = as.numeric(valor) / 100) %>%  # Assuming valor is in percentage
    distinct()
}

# Conversão de mês para data
converter_mes_para_data <- function(df) {
  df %>%
    mutate(
      mes_data = dmy(paste("01", mes), locale = "pt_BR.UTF-8"),
      ano = year(mes_data),
      mes_num = month(mes_data),
      mes_nome = month(mes_data, label = TRUE, abbr = FALSE, locale = "pt_BR.UTF-8")
    )
}

# Extração de níveis hierárquicos
extrair_niveis_hierarquicos <- function(df) {
  df %>%
    mutate(
      n_digitos = nchar(geral_grupo_subgrupo_item_e_subitem_codigo),
      tipo_nivel = case_when(
        geral_grupo_subgrupo_item_e_subitem_codigo == "7169" ~ "headline",
        n_digitos == 1 ~ "grupo",
        n_digitos == 2 ~ "subgrupo",
        n_digitos == 4 ~ "item",
        n_digitos == 7 ~ "subitem",
        TRUE ~ "outro"
      ),
      codigo_grupo = substr(geral_grupo_subgrupo_item_e_subitem_codigo, 1, 1),
      codigo_subgrupo = substr(geral_grupo_subgrupo_item_e_subitem_codigo, 1, 2),
      codigo_item = substr(geral_grupo_subgrupo_item_e_subitem_codigo, 1, 4),
      codigo_subitem = substr(geral_grupo_subgrupo_item_e_subitem_codigo, 1, 7)
    )
}

# Adiciona nomes dos níveis hierárquicos
adicionar_nomes_hierarquicos <- function(df) {
  # Create reference table with all levels, including headline
  ref_niveis <- df %>%
    select(codigo = geral_grupo_subgrupo_item_e_subitem_codigo,
           nome = geral_grupo_subgrupo_item_e_subitem) %>%
    mutate(nome = str_replace(nome, "^[0-9]+\\.", "")) %>%
    distinct()
  
  # Manually assign known group and subgroup names based on hierarchy
  df <- df %>%
    mutate(
      nome_grupo = case_when(
        codigo_grupo == "7" ~ "Alimentação e bebidas",  # Example based on image
        TRUE ~ ref_niveis$nome[match(codigo_grupo, ref_niveis$codigo)]
      ),
      nome_subgrupo = case_when(
        codigo_subgrupo == "71" ~ "Alimentação no domicílio",  # Example based on image
        TRUE ~ ref_niveis$nome[match(codigo_subgrupo, ref_niveis$codigo)]
      ),
      nome_item = ref_niveis$nome[match(codigo_item, ref_niveis$codigo)],
      nome_subitem = ref_niveis$nome[match(codigo_subitem, ref_niveis$codigo)]
    )
  
  # Special handling for headline
  df <- df %>%
    mutate(
      nome_grupo = if_else(tipo_nivel == "headline", "Índice geral", nome_grupo),
      nome_subgrupo = if_else(tipo_nivel == "headline", NA_character_, nome_subgrupo)
    )
  
  return(df)
}

# =====================
# 3. Download das bases IPCA e IPCA dessazonalizado (2012-2025)
# =====================
anos <- 2012:2025
ipca <- bind_rows(
  baixar_sidra_ano_a_ano(x = 1419, anos = 2012:2019, variable = "all", geo = "Brazil", classific = "all", category = "all"),
  baixar_sidra_ano_a_ano(x = 7060, anos = 2020:2025, variable = "all", geo = "Brazil", classific = "all", category = "all")
) %>% clean_names()

ipca_dessazonalizado <- bind_rows(
  baixar_sidra_ano_a_ano(x = 1420, anos = 2012:2019, variable = "all", geo = "Brazil", classific = "all", category = "all"),
  baixar_sidra_ano_a_ano(x = 7061, anos = 2020:2025, variable = "all", geo = "Brazil", classific = "all", category = "all")
) %>% clean_names()

# =====================
# 4. Processamento das bases finais
# =====================
processar_base <- function(df, variaveis, prefixo = "IPCA") {
  id_cols <- c("mes_codigo", "mes", "geral_grupo_subgrupo_item_e_subitem_codigo", 
               "geral_grupo_subgrupo_item_e_subitem")
  if ("hierarquia_superior" %in% names(df)) {
    id_cols <- c(id_cols, "hierarquia_superior")
  }
  
  bind_rows(lapply(variaveis, function(var) filtrar_e_preparar(df, var))) %>%
    pivot_wider(
      id_cols = all_of(id_cols),
      names_from = variavel,
      values_from = valor,
      values_fn = first
    ) %>%
    converter_mes_para_data() %>%
    mutate(
      tipo_nivel = case_when(
        geral_grupo_subgrupo_item_e_subitem_codigo == "7169" ~ "headline",
        nchar(geral_grupo_subgrupo_item_e_subitem_codigo) == 1 ~ "grupo",
        nchar(geral_grupo_subgrupo_item_e_subitem_codigo) == 2 ~ "subgrupo",
        nchar(geral_grupo_subgrupo_item_e_subitem_codigo) == 4 ~ "item",
        nchar(geral_grupo_subgrupo_item_e_subitem_codigo) == 7 ~ "subitem",
        TRUE ~ "outro"
      )
    ) %>%
    extrair_niveis_hierarquicos() %>%
    adicionar_nomes_hierarquicos() %>%
    clean_names()
}

# IPCA normal
ipca_variaveis <- c("IPCA - Variação mensal", "IPCA - Variação acumulada no ano",
                    "IPCA - Variação acumulada em 12 meses", "IPCA - Peso mensal")
ipca_final_wide <- processar_base(ipca, ipca_variaveis) %>%
  rename(
    variacao_mensal = starts_with("ipca_variacao_mensal"),
    variacao_acumulada_no_ano = starts_with("ipca_variacao_acumulada_no_ano"),
    variacao_acumulada_em_12_meses = starts_with("ipca_variacao_acumulada_em_12_meses"),
    peso = starts_with("ipca_peso_mensal")
  )

# IPCA dessazonalizado
ipca_dessaz_variaveis <- c("IPCA dessazonalizado - Variação mensal",
                           "IPCA dessazonalizado - Variação acumulada no ano",
                           "IPCA dessazonalizado - Peso mensal")
ipca_dessaz_final_wide <- processar_base(ipca_dessazonalizado, ipca_dessaz_variaveis, "IPCA dessazonalizado") %>%
  rename(
    variacao_dessaz_mensal = starts_with("ipca_dessazonalizado_variacao_mensal"),
    variacao_dessaz_acumulada_no_ano = starts_with("ipca_dessazonalizado_variacao_acumulada_no_ano"),
    peso_dessaz = starts_with("ipca_dessazonalizado_peso_mensal")
  )

# =====================
# 5. Base completa com contribuições
# =====================
ipca_completo <- ipca_final_wide %>%
  left_join(
    ipca_dessaz_final_wide %>%
      select(mes_data, geral_grupo_subgrupo_item_e_subitem_codigo, 
             any_of("hierarquia_superior"), variacao_dessaz_mensal, 
             variacao_dessaz_acumulada_no_ano, peso_dessaz),
    by = c("mes_data", "geral_grupo_subgrupo_item_e_subitem_codigo", 
           if ("hierarquia_superior" %in% names(ipca_final_wide)) "hierarquia_superior")
  ) %>%
  mutate(
    contribuicao_mensal = variacao_mensal * peso,
    contribuicao_dessaz_mensal = variacao_dessaz_mensal * peso_dessaz
  ) %>%
  # Reorganize columns for analytical clarity
  select(
    mes_data, ano, mes_num, mes_nome,
    tipo_nivel, geral_grupo_subgrupo_item_e_subitem_codigo,
    codigo_grupo, nome_grupo, codigo_subgrupo, nome_subgrupo, 
    codigo_item, nome_item, codigo_subitem, nome_subitem,
    variacao_mensal, variacao_acumulada_no_ano, variacao_acumulada_em_12_meses, 
    peso, contribuicao_mensal,
    variacao_dessaz_mensal, variacao_dessaz_acumulada_no_ano, 
    peso_dessaz, contribuicao_dessaz_mensal
  )
