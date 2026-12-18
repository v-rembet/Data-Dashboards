library(shiny)
library(plotly)

# 1. Data inlezen en samenvoegen
data1 <- read.csv("C:/Users/moham/OneDrive/Desktop/data dashboard/Caffeine_vs_Stress_Data (1) (2).csv") 
data2 <- read.csv("C:/Users/moham/OneDrive/Desktop/data dashboard/synthetic_coffee_health_10000.csv")

data1$Caffeine_afgerond <- round(data1$Caffeine_Intake_mg)
data2$Caffeine_afgerond <- round(data2$Caffeine_mg)

koppel <- merge(data1, data2, by = "Caffeine_afgerond", all = TRUE)
names(koppel)[names(koppel) == "Stress_Level.x"] <- "Stress_Score"

# 2. De voorkant van de app (knoppen en grafiekvenster)
ui <- fluidPage(
  titlePanel("Cafeine Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("keuze", "Kies grafiek:",
                  c("1. Verdeling Cafeine" = "hist",
                    "2. Cafeine vs. Slaap" = "slaap",
                    "3. Cafeine vs. Stress" = "stress")),
      sliderInput("aantal", "Extra punten (> 400 mg):", 0, 150, 60),
      sliderInput("spreiding", "Spreiding rond de lijn:", 0, 2, 0.8, step = 0.1)
    ),
    mainPanel(
      plotlyOutput("grafiek", height = "450px")
    )
  )
)

# 3. De achterkant van de app (grafieken tekenen)
server <- function(input, output) {
  output$grafiek <- renderPlotly({
    
    # Grafiek 1: Histogram
    if (input$keuze == "hist") {
      plot_ly(koppel, x = ~Caffeine_afgerond, type = "histogram")
      
      # Grafiek 2: Slaap
    } else if (input$keuze == "slaap") {
      plot_ly(koppel, x = ~Caffeine_afgerond, y = ~Sleep_Hours, type = "scatter", mode = "markers")
      
      # Grafiek 3: Stress + voorspelling na 400 mg
    } else {
      model <- lm(Stress_Score ~ Caffeine_afgerond + I(Caffeine_afgerond^2), data = koppel)
      x_lijn <- data.frame(Caffeine_afgerond = seq(0, 800, 10))
      
      set.seed(123)
      nieuwe_x <- data.frame(Caffeine_afgerond = runif(input$aantal, 405, 800))
      y_pred <- predict(model, nieuwe_x) + rnorm(input$aantal, 0, input$spreiding)
      
      plot_ly() %>%
        add_markers(data = koppel, x = ~Caffeine_afgerond, y = ~Stress_Score, name = "Echt") %>%
        add_lines(x = x_lijn$Caffeine_afgerond, y = predict(model, x_lijn), name = "Lijn") %>%
        add_markers(x = nieuwe_x$Caffeine_afgerond, y = y_pred, name = "Geschat (>400)")
    }
  })
}

# Start de app
shinyApp(ui, server)

