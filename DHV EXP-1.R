# Install packages (Run only once)
# install.packages("ggplot2")
# install.packages("plotly")
# install.packages("shiny")

# Load Libraries
library(ggplot2)
library(plotly)
library(shiny)

# -----------------------------
# Monthly Sales Data
# -----------------------------
sales_data <- data.frame(
  Month = factor(
    c("January", "February", "March", "April", "May"),
    levels = c("January", "February", "March", "April", "May")
  ),
  Sales = c(15000, 18000, 22000, 20000, 23000)
)

# -----------------------------
# Product Sales Data
# -----------------------------
product_data <- data.frame(
  Product = c("Laptop", "Mobile", "Tablet", "Headphones", "Smart Watch"),
  Sales = c(50000, 42000, 28000, 15000, 18000)
)

# -----------------------------
# Advertising Budget Data
# -----------------------------
advertising_data <- data.frame(
  Budget = c(3000, 4000, 5000, 4500, 6000),
  Sales = c(15000, 18000, 22000, 20000, 23000)
)

# ==========================================
# 1. Line Chart
# ==========================================
line_chart <- ggplot(sales_data, aes(x = Month, y = Sales, group = 1)) +
  geom_line(color = "blue", linewidth = 1.2) +
  geom_point(color = "red", size = 3) +
  labs(
    title = "Monthly Sales Trend",
    x = "Month",
    y = "Sales (in $)"
  ) +
  theme_minimal()

print(line_chart)

# ==========================================
# 2. Bar Chart
# ==========================================
bar_chart <- ggplot(product_data, aes(x = Product, y = Sales, fill = Product)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Top-Selling Products",
    x = "Products",
    y = "Sales (in $)"
  ) +
  theme_minimal()

print(bar_chart)

# ==========================================
# 3. Scatter Plot
# ==========================================
scatter_chart <- ggplot(advertising_data, aes(x = Budget, y = Sales)) +
  geom_point(color = "darkgreen", size = 4) +
  labs(
    title = "Advertising Budget vs Monthly Sales",
    x = "Advertising Budget ($)",
    y = "Monthly Sales ($)"
  ) +
  theme_minimal()

print(scatter_chart)

# ==========================================
# Scatter Plot Insight
# ==========================================
cat("\nScatter Plot Insight:\n")
cat("The scatter plot shows a positive relationship between advertising budget and monthly sales.\n")
cat("As the advertising budget increases, monthly sales also tend to increase.\n")
cat("This suggests that higher advertising spending may contribute to higher sales.\n")

# ==========================================
# 4. Interactive Dashboard using Shiny
# ==========================================

ui <- fluidPage(
  
  titlePanel("Monthly Sales Dashboard"),
  
  fluidRow(
    
    column(
      width = 6,
      plotlyOutput("linePlot")
    ),
    
    column(
      width = 6,
      plotlyOutput("barPlot")
    )
    
  )
  
)

server <- function(input, output) {
  
  output$linePlot <- renderPlotly({
    
    ggplotly(
      ggplot(sales_data, aes(x = Month, y = Sales, group = 1)) +
        geom_line(color = "blue", linewidth = 1.2) +
        geom_point(color = "red", size = 3) +
        labs(
          title = "Monthly Sales Trend",
          x = "Month",
          y = "Sales (in $)"
        ) +
        theme_minimal()
    )
  })
  output$barPlot <- renderPlotly({
    
    ggplotly(
      ggplot(product_data, aes(x = Product, y = Sales, fill = Product)) +
        geom_bar(stat = "identity") +
        labs(
          title = "Top-Selling Products",
          x = "Products",
          y = "Sales (in $)"
        ) +
        theme_minimal()
    )
  })
}
# Run Dashboard
shinyApp(ui = ui, server = server)
