# app.R - Dashboard Shiny IPCA Interativo
library(shiny)
library(ggplot2)
library(dplyr)
library(slider)
library(plotly)

dados_ipca <- ipca_completo

# Processamento para dashboard
processar_dashboard <- function(dados_ipca) {
  dados_dashboard <- dados_ipca %>%
    filter(tipo_nivel %in% c("headline", "grupo")) %>%
    mutate(
      nome_grupo = ifelse(is.na(nome_grupo), "Índice geral", nome_grupo)
    ) %>%
    group_by(mes_data, nome_grupo) %>%
    summarise(
      variacao_mensal = first(variacao_mensal),
      variacao_dessaz_mensal = first(variacao_dessaz_mensal),
      variacao_acumulada_no_ano = first(variacao_acumulada_no_ano),
      variacao_dessaz_acumulada_no_ano = first(variacao_dessaz_acumulada_no_ano),
      peso = sum(peso, na.rm = TRUE),
      contribuicao_mensal = sum(contribuicao_mensal, na.rm = TRUE),
      contribuicao_dessaz_mensal = sum(contribuicao_dessaz_mensal, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(nome_grupo, mes_data) %>%
    group_by(nome_grupo) %>%
    mutate(
      variacao_anual = slide_dbl(variacao_mensal, ~ prod(1 + .x, na.rm = TRUE) - 1, .before = 11, .complete = TRUE),
      contribuicao_anual = slide_dbl(contribuicao_mensal, ~ sum(.x, na.rm = TRUE), .before = 11, .complete = TRUE)
    ) %>%
    ungroup()
  dados_dashboard
}

ui <- fluidPage(
  titlePanel("Dashboard IPCA - Shiny Interativo"),
  fluidRow(
    column(12,
           h3("Headline IPCA Geral"),
           verbatimTextOutput("headline")
    )
  ),
  tabsetPanel(
    tabPanel("Variação Mensal",
             sidebarLayout(
               sidebarPanel(
                 selectInput("grupo_var_mensal", "Selecione o grupo:", choices = NULL),
                 dateRangeInput("range_var_mensal", "Selecione o período:", start = NULL, end = NULL)
               ),
               mainPanel(plotlyOutput("plot_var_mensal"))
             )
    ),
    tabPanel("Variação Anual",
             sidebarLayout(
               sidebarPanel(
                 selectInput("grupo_var_anual", "Selecione o grupo:", choices = NULL),
                 dateRangeInput("range_var_anual", "Selecione o período:", start = NULL, end = NULL)
               ),
               mainPanel(plotlyOutput("plot_var_anual"))
             )
    ),
    tabPanel("Contribuição Mensal",
             sidebarLayout(
               sidebarPanel(
                 dateRangeInput("range_contrib_mensal", "Selecione o período:", start = NULL, end = NULL)
               ),
               mainPanel(plotlyOutput("plot_contrib_mensal"))
             )
    ),
    tabPanel("Contribuição Anual",
             sidebarLayout(
               sidebarPanel(
                 dateRangeInput("range_contrib_anual", "Selecione o período:", start = NULL, end = NULL)
               ),
               mainPanel(plotlyOutput("plot_contrib_anual"))
             )
    )
  )
)

server <- function(input, output, session) {
  req(exists("ipca_completo"))
  dados_dashboard <- processar_dashboard(ipca_completo)
  
  # Atualiza choices dos selects e datas iniciais
  observe({
    grupos <- sort(unique(dados_dashboard$nome_grupo))
    updateSelectInput(session, "grupo_var_mensal", choices = grupos, selected = "Índice geral")
    updateSelectInput(session, "grupo_var_anual", choices = grupos, selected = "Índice geral")
    datas <- range(dados_dashboard$mes_data, na.rm = TRUE)
    updateDateRangeInput(session, "range_var_mensal", start = datas[1], end = datas[2])
    updateDateRangeInput(session, "range_var_anual", start = datas[1], end = datas[2])
    updateDateRangeInput(session, "range_contrib_mensal", start = datas[1], end = datas[2])
    updateDateRangeInput(session, "range_contrib_anual", start = datas[1], end = datas[2])
  })
  
  # Headline
  output$headline <- renderPrint({
    geral <- dados_dashboard %>% filter(nome_grupo == "Índice geral")
    valor_mais_recente <- geral %>% filter(mes_data == max(mes_data, na.rm = TRUE))
    cat(
      "Mês:", format(valor_mais_recente$mes_data, "%B %Y"), "\n",
      "Variação mensal (%):", round(valor_mais_recente$variacao_mensal * 100, 2), "\n",
      "Variação anual (%):", round(valor_mais_recente$variacao_anual * 100, 2), "\n"
    )
  })
  
  # Gráfico: Variação Mensal
  output$plot_var_mensal <- renderPlotly({
    req(input$grupo_var_mensal, input$range_var_mensal)
    df <- dados_dashboard %>%
      filter(nome_grupo == input$grupo_var_mensal,
             mes_data >= input$range_var_mensal[1], mes_data <= input$range_var_mensal[2]) %>%
      pivot_longer(cols = c(variacao_mensal, variacao_dessaz_mensal), 
                   names_to = "tipo", values_to = "variacao") %>%
      mutate(tipo = ifelse(tipo == "variacao_mensal", "Não Dessazonalizado", "Dessazonalizado"))
    
    p <- ggplot(df, aes(x = mes_data, y = variacao * 100, color = tipo, 
                        text = paste0("Data: ", format(mes_data, "%B %Y"), "<br>Variação: ", round(variacao * 100, 2), "%"))) +
      geom_line(size = 1) +
      theme_minimal() +
      labs(title = paste("Variação Mensal -", input$grupo_var_mensal), 
           x = "Data", y = "Variação mensal (%)", color = "Tipo")
    ggplotly(p, tooltip = "text") %>% layout(showlegend = TRUE)
  })
  
  # Gráfico: Variação Anual
  output$plot_var_anual <- renderPlotly({
    req(input$grupo_var_anual, input$range_var_anual)
    df <- dados_dashboard %>%
      filter(nome_grupo == input$grupo_var_anual,
             mes_data >= input$range_var_anual[1], mes_data <= input$range_var_anual[2]) %>%
      pivot_longer(cols = c(variacao_acumulada_no_ano, variacao_dessaz_acumulada_no_ano), 
                   names_to = "tipo", values_to = "variacao") %>%
      mutate(tipo = ifelse(tipo == "variacao_acumulada_no_ano", "Não Dessazonalizado", "Dessazonalizado"))
    
    p <- ggplot(df, aes(x = mes_data, y = variacao * 100, color = tipo, 
                        text = paste0("Data: ", format(mes_data, "%B %Y"), "<br>Variação: ", round(variacao * 100, 2), "%"))) +
      geom_line(size = 1) +
      theme_minimal() +
      labs(title = paste("Variação Anual -", input$grupo_var_anual), 
           x = "Data", y = "Variação anual (%)", color = "Tipo")
    ggplotly(p, tooltip = "text") %>% layout(showlegend = TRUE)
  })
  
  # Gráfico: Contribuição Mensal
  output$plot_contrib_mensal <- renderPlotly({
    req(input$range_contrib_mensal)
    df <- dados_dashboard %>%
      filter(nome_grupo != "Índice geral",
             mes_data >= input$range_contrib_mensal[1], mes_data <= input$range_contrib_mensal[2]) %>%
      pivot_longer(cols = c(contribuicao_mensal, contribuicao_dessaz_mensal), 
                   names_to = "tipo", values_to = "contribuicao") %>%
      mutate(tipo = ifelse(tipo == "contribuicao_mensal", "Não Dessazonalizado", "Dessazonalizado"))
    
    p <- ggplot(df, aes(x = mes_data, y = contribuicao * 100, fill = nome_grupo, 
                        text = paste0("Data: ", format(mes_data, "%B %Y"), "<br>Contribuição: ", round(contribuicao * 100, 2), "%"))) +
      geom_bar(stat = "identity", position = "dodge") +
      theme_minimal() +
      labs(title = "Contribuição Mensal dos Grupos para o IPCA (%)", 
           x = "Data", y = "Contribuição mensal (%)", fill = "Grupo")
    ggplotly(p, tooltip = "text")
  })
  
  # Gráfico: Contribuição Anual
  output$plot_contrib_anual <- renderPlotly({
    req(input$range_contrib_anual)
    df <- dados_dashboard %>%
      filter(nome_grupo != "Índice geral",
             mes_data >= input$range_contrib_anual[1], mes_data <= input$range_contrib_anual[2]) %>%
      pivot_longer(cols = c(contribuicao_anual), 
                   names_to = "tipo", values_to = "contribuicao") %>%
      mutate(tipo = "Estimativa Anual")
    
    p <- ggplot(df, aes(x = mes_data, y = contribuicao * 100, fill = nome_grupo, 
                        text = paste0("Data: ", format(mes_data, "%B %Y"), "<br>Contribuição: ", round(contribuicao * 100, 2), "%"))) +
      geom_bar(stat = "identity", position = "dodge") +
      theme_minimal() +
      labs(title = "Contribuição Anual dos Grupos para o IPCA (%)", 
           x = "Data", y = "Contribuição anual (%)", fill = "Grupo")
    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui, server)
