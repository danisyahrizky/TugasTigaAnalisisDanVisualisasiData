library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)

ui <- fluidPage(
  titlePanel("Aplikasi Cuaca"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Grafik"),
      
      selectInput("var_x", "X axis :",
                  choices = names(Tugas_3_weather)),
      
      selectInput("var_y", "Y axis :",
                  choices = names(select_if(Tugas_3_weather, is.numeric)),
                  selected = "MaxTemp"),
      
      selectInput("Jenis_Plot", "Plot Visual :",
                  choices = c("Scatter Plot", 
                              "Line Plot", 
                              "Bar Plot", 
                              "Box Plot", 
                              "Tabel Data")),
      
      selectInput("var_color", "Color by :",
                  choices = c("None", "RainToday", "RainTomorrow", "WindGustDir"),
                  selected = "None")
      
    ),
    
    mainPanel(
      uiOutput("main_content")
    )
  )
)

server <- function(input, output) {
  
  output$main_content <- renderUI({
    if(input$Jenis_Plot == "Tabel Data") {
      DTOutput("tabel_cuaca")
    } else {
      plotlyOutput("plot_cuaca", height = "500px")
    }
  })
  
  output$plot_cuaca <- renderPlotly({
    
    # Membuat plot dasar
    p <- ggplot(Tugas_3_weather, aes(x = .data[[input$var_x]], 
                                     y = .data[[input$var_y]])) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      labs(title = paste(input$var_y, "vs", input$var_x))
    
    # Logika Pewarnaan
    if(input$var_color != "None") {
      p <- p + aes(color = .data[[input$var_color]], fill = .data[[input$var_color]])
    }
    
    # Logika Jenis Plot
    if (input$Jenis_Plot == "Scatter Plot") {
      p <- p + geom_point(alpha = 0.7)
    } else if (input$Jenis_Plot == "Line Plot") {
      p <- p + geom_line(group=1) + geom_point()
    } else if (input$Jenis_Plot == "Bar Plot") {
      p <- p + geom_bar(stat = "identity")
    } else if (input$Jenis_Plot == "Box Plot") {
      p <- p + geom_boxplot()
    }
    
    ggplotly(p)
  })
  
  output$tabel_cuaca <- renderDT({
    datatable(Tugas_3_weather, options = list(scrollX = TRUE))
  })
}

shinyApp(ui, server)
