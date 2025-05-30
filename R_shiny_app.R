library(shiny)
library(ggplot2)
library(DT)
ui <- fluidPage(
titlePanel("📊 Product Rating and Price Prediction"),
sidebarLayout(
sidebarPanel(
fileInput("file", "Upload CSV File", accept = ".csv"),
actionButton("add_product", "Add Product Rating"),
conditionalPanel(
condition = "input.add_product % 2 == 1",
textInput("user", "User Name"),
textInput("product", "Product Name"),
numericInput("rating", "Rating (1 to 5)", min = 1, max = 5, value = 3),
numericInput("price", "Current Price (₹)", min = 0, value = 500),
actionButton("submit", "Submit")
),
selectInput("selected_product", "Choose Product for Price Prediction", choices = NULL)
),
mainPanel(
tabsetPanel(
tabPanel("Bar Chart", plotOutput("bar_chart")),
tabPanel("Price Prediction", plotOutput("prediction_line_chart")),
tabPanel("Data Table", dataTableOutput("table"))
)
)
)
)
server <- function(input, output, session) {
values <- reactiveValues(data = NULL)
observeEvent(input$file, {
req(input$file)
values$data <- read.csv(input$file$datapath)
updateSelectInput(session, "selected_product", choices = unique(values$data$Product))
})
observeEvent(input$submit, {
new_row <- data.frame(
User = input$user,
Product = input$product,
Rating = input$rating,
Current_Price = input$price
)
values$data <- rbind(values$data, new_row)
updateSelectInput(session, "selected_product", choices = unique(values$data$Product))
})
dataset <- reactive({
req(values$data)
values$data
})
prediction_result <- reactive({
df <- dataset()
req(nrow(df) > 0)
req(input$selected_product)
df <- df[df$Product == input$selected_product, ]
if (nrow(df) < 2) {
return(NULL)  # Not enough data to model
}
set.seed(123)
df$Price_After_1_Year <- df$Current_Price - (runif(nrow(df), 10, 30) * (5 - df$Rating))
model <- lm(Price_After_1_Year ~ Rating, data = df)
df$Predicted_Price_After_1_Year <- round(predict(model, newdata = df), 2)
df$Predicted_Price_After_1_Year <- pmax(df$Predicted_Price_After_1_Year, 0)
df
})
output$bar_chart <- renderPlot({
df <- dataset()
ggplot(df, aes(x = Product, y = Rating, fill = User)) +
geom_bar(stat = "identity", position = "dodge") +
labs(title = "Product Ratings by User", x = "Product", y = "Rating") +
theme_minimal(base_size = 14)
})
output$prediction_line_chart <- renderPlot({
df <- prediction_result()
req(!is.null(df))
ggplot(df, aes(x = Rating, y = Predicted_Price_After_1_Year)) +
geom_line(color = "royalblue", size = 1.2) +
geom_point(color = "darkorange", size = 3) +
labs(
title = paste("Predicted Price for", input$selected_product),
x = "Rating", y = "Predicted Price After 1 Year (₹)"
) +
theme_minimal(base_size = 14) +
theme(legend.position = "none") +
scale_y_continuous(limits = c(0, max(df$Predicted_Price_After_1_Year) + 50))
})
output$table <- renderDataTable({
dataset()
})
}
shinyApp(ui, server)
