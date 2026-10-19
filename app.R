#
# Pirâmides populacionais para o Brasil, UFs e municípios, 1980 a 2025.
#
library(shiny)
library(dplyr)
source("funcoes.R")


listamun <- read.csv2("dados/tb_municip.csv") |> 
  mutate(munic_res = as.character(munres),
         mun_nome = as.factor(nomepad)) |> 
  select(munic_res, mun_nome) |> 
  ufbr2()
  # merge(ufbr())
  
# Define UI for application that draws uma pirâmide populacional
ui <- fluidPage(

# Application title
   # titlePanel("A transição demográfica brasileira"),
h3("Pirâmides populacionais brasileiras"),
strong("Desenha pirâmides populacionais para o Brasil, Distritos Federais e Municípios para anos selecionados de 1980 a 2025."),
br(),
em("Fonte de dados:"), "arquivos .DBF com a população brasileira disponibilizados pelo DATASUS (em",
a("Acesso à informação >> Serviços >> Transferência de arquivos >> Base populacional", href="http://www2.datasus.gov.br/DATASUS/index.php?area=0901&item=1&acao=35&pad=31655"),
"ou ",
a("aqui", href="http://datasus.saude.gov.br/informacoes-de-saude/servicos2/transferencia-de-arquivos"),  
").",
br(),

# Sidebar with a slider input for seleção da população 
   # tags$style("{ height: 820px;margin-bottom: 550px }"), # define a extensão da lista de opções no menu
   sidebarLayout(
      sidebarPanel(
        selectInput("pop", "População:",
                    choices = c('Brasil', 'Estado', 'Munic\u00edpio')),
        conditionalPanel(
          condition = "input.pop == 'Estado'",
          selectInput("uf", "Estado:",
                      choices = levels(listamun$uf_sigla))),
        conditionalPanel(
          condition = "input.pop == 'Munic\u00edpio'",
          p("Digite uma sequência de letras do munic\u00edpio de interesse"),
          selectInput("mun", "Munic\u00edpio:",
                      choices = levels(listamun$mun_nome)),
          p(em("A seleção de munic\u00edpios antes de sua criação resulta em erro"))),
        selectInput("ano", "Ano:",
                     choices = 2025:1980# sort(levels(listamun$ANO), decreasing = T)
                    ),
        downloadButton('downloadData', 'Download'),
        p("Baixe um arquivo .csv com a tabela de dados.")),
      
      # Painel de resultados
      mainPanel(
        tabsetPanel(
          tabPanel("Gráfico", plotOutput("piramide")),
          tabPanel("Tabela", tableOutput("tabela")),
          # tabPanel("Banco", tableOutput("banco"))
        )
      )
   )
)

# Define server 
server <- function(input, output) {

# Seleção da população
  ano = reactive({
    csapAIH::popbr(input$ano) |> 
      merge(listamun)
  })
  
  tabela = reactive({
    if(input$pop == 'Brasil') ano()
    else if(input$pop == 'Estado'){
      ano() %>%
        filter(uf_sigla == input$uf) %>% 
        droplevels()
    } else if(input$pop == 'Munic\u00edpio'){
      droplevels(
        ano() %>% 
          filter(mun_nome == input$mun)
        # subset(populacao[listamun$mun_nome == input$mun, ], ANO == input$ano)
        )
      }
 })
  
 tabres <- reactive({
   tabela() %>%
     group_by(sexo, fxetar5) %>%
     summarise(populacao = sum(populacao)) %>%
     ungroup() %>%
     tidyr::pivot_wider(names_from = sexo, values_from = populacao)
 })


  local = reactive({
    if(input$pop == 'Brasil'){
      local = input$pop
    }
    else
      if(input$pop == 'Estado'){
        local = input$uf
      }
    else
      if(input$pop == 'Munic\u00edpio'){
        local = paste(levels(tabela()$mun_nome), ', ', levels(tabela()$uf_sigla), sep='')
      }
  })
  
#   output$banco = renderTable({
#     # if(input$pop == 'Brasil'){
#     #   rbind( head(populacao), paste("..."), tail(populacao) )
#     # }
#     # else
#     #   # tabela()
#       rbind( head(tabela), 
#              paste("..."),
#              tail(tabela )
#       )
#     })
#   
  output$tabela = renderTable({
    # head(tabela(), 20)
    # levels(tabela()$fxetar5)
    # tabela() |> names()
    # tabela()
    tabres()
    # ano() |> str()
    # # x = as.data.frame(with(tabela(), xtabs(populacao ~ fxetar5 + sexo)))
    # x = cbind(#"Faixa etária"=levels(x$FXETARIA),
    #           masc=x[x$sexo=="masc",3],
    #           fem=x[x$sexo=="fem",3])
    # x = cbind("Faixa et\u00e1ria"=c(levels(populacao$fxetar5), 'Total'), addmargins(x))
    })

  output$piramide <- renderPlot({
    plot_pir(pop = tabela(),
             ano = input$ano,
             local = unique(local()))
  })

  # Salvar o banco
  output$downloadData <- downloadHandler(
    filename = function() { paste0("pop", local(), input$ano, '.csv', sep='') },
      # "piramide.csv",
    content = function(file) {
      # x = as.data.frame(with(tabela(), xtabs(POPULACAO ~ fxetar5 + SEXO)))
      # x = cbind(#"Faixa etária"=levels(x$FXETARIA),
      #   masc=x[x$SEXO==1,3],
      #   fem=x[x$SEXO==2,3])
      # dados = cbind("Faixa etária"=c(levels(populacao$fxetar5), 'Total'), addmargins(x))
      dados = with(tabela(), xtabs(populacao ~ fxetar5 + sexo))
      colnames(dados) = c('masc', 'fem')
      write.csv2(dados, file)
    }
  )
}

# Run the application 
shinyApp(ui = ui, server = server)

