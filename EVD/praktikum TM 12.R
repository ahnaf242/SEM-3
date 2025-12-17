library(shiny)
library(shinydashboard)

ui <- dashboardPage(
  dashboardHeader(title = "Dashboard Kelompok 49/51"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Data", tabName = "data"),
      menuItem("Visualisasi", tabName = "visualisasi"),
      menuItem("Interpretasi", tabName = "interpretasi")
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "data",
              fluidRow(
                box(
                  fileInput("file", h3("Masukkan Dataset"))
                )
                
              )
      ),
      
      tabItem(tabName = "visualisasi",
              fluidRow(
                box(plotOutput("data_plot1", height = 200)),
                
                box(
                  title = "Masukkan",
                  sliderInput("slider1", "banyak observasi", 1, 5000, 20)
                )
                ),
              
              fluidRow(
                box(plotOutput("data_plot2", height = 200)),
                
                box(
                  title = "Masukkan",
                  sliderInput("slider2", "banyak observasi", 1, 5000, 20)
                )
              )
              )
      )
    )
  )

server <- function(input, output) {
  df <- reactive({
    req(input$file)
    read.csv(input$file$datapath)
  })
  
  output$data_plot1 <- renderPlot({
    histdata <- df()
    histdata1 <- histdata$Price
    data1 <- histdata1[seq_len(input$slider1)]
    hist(data1 , main = "histogram dari harga rumah")
    
  })
  
  output$data_plot2 <- renderPlot({
    scatterdata <- df()
    scatterdata1 <- scatterdata$Price
    scatterdata2 <- scatterdata$SquareFeet
    data12 <- scatterdata1[seq_len(input$slider2)]
    data22 <- scatterdata2[seq_len(input$slider2)]
    plot(data12, data22, main = "plot dari harga rumah dan luas rumah", xlab = "harga rumah", ylab = "luas rumah")
    
  })
}

shinyApp(ui = ui, server = server)