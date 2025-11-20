library(shiny)
library(randomForest)
library(bslib)

# Load dataset
crop <- read.csv("Crop_recommendation.csv")
crop$label <- as.factor(crop$label)

# Train model
set.seed(123)
rf_model <- randomForest(
  label ~ N + P + K + temperature + humidity + ph + rainfall,
  data = crop, ntree = 200, importance = TRUE
)

# -------------------------------
# SHINY USER INTERFACE (UI)
# -------------------------------

ui <- page_fluid(
  theme = bs_theme(bootswatch = "lux"),
  
  card(
    card_header("🌾 Crop Recommendation System"),
    card_body(
      p("Enter your soil and climate values below:"),
      
      sliderInput("N", "Nitrogen (N):", min = 0, max = 150, value = 80),
      sliderInput("P", "Phosphorus (P):", min = 0, max = 150, value = 40),
      sliderInput("K", "Potassium (K):", min = 0, max = 150, value = 40),
      sliderInput("temperature", "Temperature (°C):", min = 0, max = 50, value = 25),
      sliderInput("humidity", "Humidity (%):", min = 0, max = 100, value = 70),
      sliderInput("ph", "Soil pH:", min = 0, max = 14, value = 6.5),
      sliderInput("rainfall", "Rainfall (mm):", min = 0, max = 500, value = 200),
      
      actionButton("predict", "🌱 Recommend Crop", class = "btn btn-success"),
      br(), br(),
      
      h3(textOutput("result")),
      
      downloadButton("download", "Download Prediction")
    )
  )
)

# -------------------------------
# SERVER LOGIC
# -------------------------------

server <- function(input, output) {
  
  observeEvent(input$predict, {
    new_data <- data.frame(
      N = input$N,
      P = input$P,
      K = input$K,
      temperature = input$temperature,
      humidity = input$humidity,
      ph = input$ph,
      rainfall = input$rainfall
    )
    
    pred <- predict(rf_model, new_data)
    
    output$result <- renderText({
      paste("🌾 Recommended Crop:", pred)
    })
    
    output$download <- downloadHandler(
      filename = function() {
        paste("crop_prediction_", Sys.Date(), ".txt", sep = "")
      },
      content = function(file) {
        writeLines(paste("Recommended Crop:", pred), file)
      }
    )
  })
}

# Run app
shinyApp(ui, server)
