# Install packages (Run only once)
# install.packages("ggplot2")
# install.packages("plotly")
# install.packages("shiny")
# install.packages("wordcloud")
# install.packages("tm")
# install.packages("RColorBrewer")


# Load Libraries

library(ggplot2)
library(plotly)
library(shiny)
library(wordcloud)
library(tm)
library(RColorBrewer)



# -----------------------------
# Customer Satisfaction Dataset
# -----------------------------

customer_data <- data.frame(
  Customer_ID = c(1,2,3,4,5),
  Age = c(25,30,35,28,40),
  Satisfaction_Score = c(4,5,3,4,5)
)



# -----------------------------
# Age Group Creation
# -----------------------------

customer_data$Age_Group <- cut(
  customer_data$Age,
  breaks = c(20,30,40,50),
  labels = c("20-30","31-40","41-50")
)



# -----------------------------
# Customer Feedback Data
# -----------------------------

feedback <- c(
  "Excellent service and very happy",
  "Good product quality",
  "Average customer support",
  "Very satisfied with service",
  "Amazing experience and good support"
)



# ==========================================
# 1. Histogram - Customer Age Distribution
# ==========================================


histogram_chart <- ggplot(
  customer_data,
  aes(x = Age)
) +
  geom_histogram(
    bins = 5,
    fill = "skyblue",
    color = "black"
  ) +
  labs(
    title = "Customer Age Distribution",
    x = "Age",
    y = "Frequency"
  ) +
  theme_minimal()


print(histogram_chart)




# ==========================================
# 2. Pie Chart - Satisfaction Distribution
# ==========================================


satisfaction_data <- data.frame(
  Score = c("3","4","5"),
  Count = c(1,2,2)
)


pie_chart <- ggplot(
  satisfaction_data,
  aes(
    x = "",
    y = Count,
    fill = Score
  )
) +
  geom_bar(
    stat = "identity",
    width = 1
  ) +
  coord_polar("y") +
  labs(
    title = "Overall Customer Satisfaction Distribution",
    fill = "Satisfaction Score"
  ) +
  theme_void()


print(pie_chart)




# ==========================================
# 3. Stacked Bar Chart
# ==========================================


stacked_bar_chart <- ggplot(
  customer_data,
  aes(
    x = Age_Group,
    fill = factor(Satisfaction_Score)
  )
) +
  geom_bar() +
  labs(
    title = "Satisfaction Score Distribution by Age Group",
    x = "Age Group",
    y = "Number of Customers",
    fill = "Satisfaction Score"
  ) +
  theme_minimal()


print(stacked_bar_chart)




# ==========================================
# 4. Word Cloud - Customer Sentiments
# ==========================================


feedback_text <- Corpus(
  VectorSource(feedback)
)


feedback_text <- tm_map(
  feedback_text,
  content_transformer(tolower)
)


feedback_text <- tm_map(
  feedback_text,
  removeWords,
  stopwords("english")
)


tdm <- TermDocumentMatrix(feedback_text)


word_matrix <- as.matrix(tdm)


word_frequency <- sort(
  rowSums(word_matrix),
  decreasing = TRUE
)


wordcloud(
  words = names(word_frequency),
  freq = word_frequency,
  min.freq = 1,
  colors = brewer.pal(8,"Dark2"),
  random.order = FALSE
)




# ==========================================
# Interactive Dashboard using Shiny
# ==========================================


ui <- fluidPage(
  
  titlePanel("Customer Feedback Analysis Dashboard"),
  
  
  fluidRow(
    
    column(
      width = 6,
      plotlyOutput("ageHistogram")
    ),
    
    
    column(
      width = 6,
      plotlyOutput("satisfactionPie")
    )
    
  ),
  
  
  fluidRow(
    
    column(
      width = 6,
      plotlyOutput("ageBar")
    ),
    
    
    column(
      width = 6,
      plotOutput("feedbackCloud")
    )
    
  )
  
)



server <- function(input, output){
  
  
  # Histogram
  
  output$ageHistogram <- renderPlotly({
    
    ggplotly(histogram_chart)
    
  })
  
  
  # Pie Chart
  
  output$satisfactionPie <- renderPlotly({
    
    ggplotly(pie_chart)
    
  })
  
  
  # Stacked Bar Chart
  
  output$ageBar <- renderPlotly({
    
    ggplotly(stacked_bar_chart)
    
  })
  
  
  # Word Cloud
  
  output$feedbackCloud <- renderPlot({
    
    wordcloud(
      words = names(word_frequency),
      freq = word_frequency,
      min.freq = 1,
      colors = brewer.pal(8,"Dark2")
    )
    
  })
  
  
}

# Run Dashboard

shinyApp(
  ui = ui,
  server = server
)