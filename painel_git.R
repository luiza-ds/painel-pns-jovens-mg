library(shiny)
library(dplyr)
library(ggplot2)
library(data.table)
library(DT)

# =========================================================================
# PASSO 1: CARREGAR OS DADOS JÁ PROCESSADOS
# =========================================================================
# O painel agora lê o ficheiro PEQUENO e PRÉ-PROCESSADO, que foi gerado
# pelo seu script 'preparacao.R'.
FICHEIRO_DE_DADOS <- "dados_pns_mg_jovens.csv"

# 1. Carrega os dados já filtrados e renomeados
dados_renomeados <- fread(FICHEIRO_DE_DADOS)

# 2. DECODIFICA os valores de um conjunto selecionado de variáveis para o painel
dados_painel <- dados_renomeados %>%
  mutate(
    Sexo = case_when(sexo == 1 ~ "Homem", sexo == 2 ~ "Mulher"),
    Cor_Raca = case_when(cor_raca == 1 ~ "Branca", cor_raca == 2 ~ "Preta", cor_raca == 4 ~ "Parda", cor_raca == 5 ~ "Indígena"),
    Area = case_when(area_censitaria == 1 ~ "Urbana", area_censitaria == 2 ~ "Rural"),
    Internet = case_when(acesso_internet == 1 ~ "Com Acesso", acesso_internet == 2 ~ "Sem Acesso"),
    Plano_de_Saude = case_when(plano_saude == 1 ~ "Sim", plano_saude == 2 ~ "Não"),
    Autoavaliação_Saude = case_when(como_avalia_sua_saude == 1 ~ "Muito boa", como_avalia_sua_saude == 2 ~ "Boa", como_avalia_sua_saude == 3 ~ "Regular", como_avalia_sua_saude == 4 ~ "Ruim", como_avalia_sua_saude == 5 ~ "Muito ruim"),
    Sentiu_Deprimido = case_when(sentiu_deprimido == 1 ~ "Nunca", sentiu_deprimido == 2 ~ "Raramente", sentiu_deprimido == 3 ~ "Às vezes", sentiu_deprimido == 4 ~ "Na maioria das vezes", sentiu_deprimido == 5 ~ "Sempre"),
    Uso_Tabaco = case_when(uso_tabaco == 1 ~ "Sim", uso_tabaco == 2 ~ "Não")
  )

# 3. Define as variáveis que o usuário poderá escolher no painel
opcoes_variaveis <- c(
  "Sexo" = "Sexo",
  "Cor ou Raça" = "Cor_Raca",
  "Tipo de Área (Urbana/Rural)" = "Area",
  "Acesso à Internet" = "Internet",
  "Possui Plano de Saúde" = "Plano_de_Saude",
  "Autoavaliação da Saúde" = "Autoavaliação_Saude",
  "Frequência de Sentimento Depressivo" = "Sentiu_Deprimido",
  "Usa Tabaco" = "Uso_Tabaco"
)

# =========================================================================
# PASSO 2: DEFINIR A INTERFACE DO USUÁRIO (UI)
# =========================================================================
ui <- fluidPage(
  titlePanel("Painel Exploratório: Perfil dos Jovens de Minas Gerais"),
  sidebarLayout(
    sidebarPanel(
      h3("Controles de Análise"),
      selectInput("var_x", "Escolha a variável para o Eixo X:", choices = opcoes_variaveis, selected = "Area"),
      selectInput("var_y", "Escolha a variável para as Cores:", choices = opcoes_variaveis, selected = "Internet")
    ),
    mainPanel(
      plotOutput("grafico_principal", height = "500px"),
      hr(),
      h4("Tabela de Resumo (Contagem)"),
      DT::dataTableOutput("tabela_resumo")
    )
  )
)

# =========================================================================
# PASSO 3: DEFINIR O COMPORTAMENTO DO SERVIDOR (SERVER)
# =========================================================================
server <- function(input, output) {
  
  # Prepara os dados reativamente, com base nas escolhas do usuário
  dados_reagentes <- reactive({
    dados_painel %>%
      filter(!is.na(.data[[input$var_x]]) & !is.na(.data[[input$var_y]]))
  })
  
  # Renderiza o Gráfico Principal
  output$grafico_principal <- renderPlot({
    ggplot(dados_reagentes(), aes(x = .data[[input$var_x]], fill = .data[[input$var_y]])) +
      geom_bar(position = "fill") +
      scale_y_continuous(labels = scales::percent_format()) +
      scale_fill_brewer(palette = "Set1") +
      labs(
        title = paste("Relação entre", names(opcoes_variaveis[opcoes_variaveis == input$var_x]), 
                      "e", names(opcoes_variaveis[opcoes_variaveis == input$var_y])),
        x = names(opcoes_variaveis[opcoes_variaveis == input$var_x]),
        y = "Proporção",
        fill = names(opcoes_variaveis[opcoes_variaveis == input$var_y])
      ) +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # Renderiza a Tabela de Resumo
  output$tabela_resumo <- DT::renderDataTable({
    tabela <- dados_reagentes() %>%
      count(.data[[input$var_x]], .data[[input$var_y]], name = "Contagem")
    
    names(tabela) <- c(
      names(opcoes_variaveis[opcoes_variaveis == input$var_x]),
      names(opcoes_variaveis[opcoes_variaveis == input$var_y]),
      "Contagem"
    )
    
    DT::datatable(tabela, options = list(pageLength = 5, searching = FALSE))
  })
}

# =========================================================================
# PASSO 4: EXECUTAR O APLICATIVO SHINY
# =========================================================================
shinyApp(ui = ui, server = server)

