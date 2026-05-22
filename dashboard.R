# Загрузка библиотек
library(shiny)
library(ggplot2)
library(DT)

# Загрузка данных
df_clean <- readRDS("/home/pavel/RStudio/df_clean.rds")

# Интерфейс
ui <- fluidPage(
  titlePanel("Predictive Maintenance Monitor"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("type_filter", "Тип оборудования:",
                  choices = c("Все", "L", "M", "H"), 
                  selected = "Все"),
      sliderInput("wear_filter", "Износ инструмента (мин):",
                  min = 0, max = 250, value = c(0, 250)),
      hr(),
      h4("Легенда:"),
      p("🔵 Исправно"), 
      p("🔴 Отказ")
    ),
    
    mainPanel(
      # Блок с KPI (используем стандартные infoBox из shinydashboard или простые карточки)
      fluidRow(
        column(6, 
               div(style = "background-color: #337ab7; color: white; padding: 20px; border-radius: 10px; text-align: center;",
                   h3("Единиц оборудования"),
                   h2(textOutput("total_boxes"), style = "margin: 0;")
               )
        ),
        column(6,
               div(style = "background-color: #5cb85c; color: white; padding: 20px; border-radius: 10px; text-align: center;",
                   h3("Доля отказов"),
                   h2(textOutput("failure_rate"), style = "margin: 0;")
               )
        )
      ),
      br(),
      plotOutput("scatter_plot", height = "500px"),
      br(),
      plotOutput("wear_hist", height = "300px"),
      br(),
      DTOutput("risk_table")
    )
  )
)

# Сервер
server <- function(input, output) {
  
  filtered_data <- reactive({
    data <- df_clean
    if(input$type_filter != "Все") {
      data <- data[data$Type == input$type_filter, ]
    }
    data <- data[data$Tool_wear >= input$wear_filter[1] & 
                   data$Tool_wear <= input$wear_filter[2], ]
    data
  })
  
  output$total_boxes <- renderText({
    nrow(filtered_data())
  })
  
  output$failure_rate <- renderText({
    rate <- mean(filtered_data()$Target == 1) * 100
    paste0(round(rate, 2), "%")
  })
  
  output$scatter_plot <- renderPlot({
    ggplot(filtered_data(), aes(x = Rot_speed, y = Torque, color = as.factor(Target))) +
      geom_point(alpha = 0.6, size = 2) +
      scale_color_manual(values = c("steelblue", "red"), 
                         labels = c("Исправно", "Отказ"),
                         name = "Состояние") +
      labs(title = "Карта рисков: Скорость vs Крутящий момент",
           x = "Скорость вращения (об/мин)",
           y = "Крутящий момент (Нм)") +
      theme_minimal() +
      theme(legend.position = "bottom")
  })
  
  output$wear_hist <- renderPlot({
    ggplot(filtered_data(), aes(x = Tool_wear, fill = as.factor(Target))) +
      geom_histogram(alpha = 0.7, bins = 30, position = "identity") +
      scale_fill_manual(values = c("steelblue", "red"),
                        labels = c("Исправно", "Отказ"),
                        name = "Состояние") +
      labs(title = "Распределение износа инструмента",
           x = "Износ инструмента (мин)", 
           y = "Количество") +
      theme_minimal() +
      theme(legend.position = "bottom")
  })
  
  output$risk_table <- renderDT({
    datatable(
      filtered_data()[, c("UDI", "Type", "Rot_speed", "Torque", "Tool_wear", "Target")],
      colnames = c("ID", "Тип", "Скорость", "Момент", "Износ", "Отказ"),
      options = list(pageLength = 10, language = list(url = '//cdn.datatables.net/plug-ins/1.10.11/i18n/Russian.json')),
      rownames = FALSE
    ) %>%
      formatStyle("Target",
                  backgroundColor = styleEqual(c(0, 1), c("#dff0d8", "#f2dede")))
  })
}

# Запуск приложения
shinyApp(ui = ui, server = server)