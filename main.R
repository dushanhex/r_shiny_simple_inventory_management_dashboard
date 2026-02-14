library(shiny)
library(ggplot2)
library(DT)
library(dplyr)

set.seed(42)
inventory_data <- data.frame(
  Product = c("Laptop", "Mouse", "Keyboard", "Monitor", "Headphones", 
              "Webcam", "USB Cable", "HDMI Cable", "Printer", "Scanner"),
  Category = c("Electronics", "Accessories", "Accessories", "Electronics", "Accessories",
               "Accessories", "Accessories", "Accessories", "Electronics", "Electronics"),
  Current_Stock = c(45, 234, 156, 78, 189, 67, 445, 312, 34, 28),
  Reorder_Level = c(50, 200, 150, 75, 150, 50, 400, 300, 40, 30),
  Unit_Price = c(899.99, 24.99, 79.99, 349.99, 89.99, 
                 129.99, 9.99, 14.99, 249.99, 399.99),
  stringsAsFactors = FALSE
)

# Calculate stock status
inventory_data$Status <- ifelse(
  inventory_data$Current_Stock <= inventory_data$Reorder_Level,
  "Low Stock",
  "Adequate"
)

inventory_data$Stock_Value <- inventory_data$Current_Stock * inventory_data$Unit_Price

# UI
ui <- fluidPage(
  titlePanel("📦 Inventory Management Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Filters"),
      selectInput("category_filter", 
                  "Select Category:",
                  choices = c("All", unique(inventory_data$Category)),
                  selected = "All"),
      
      selectInput("status_filter",
                  "Stock Status:",
                  choices = c("All", "Low Stock", "Adequate"),
                  selected = "All"),
      
      hr(),
      h4("Summary"),
      textOutput("total_products"),
      textOutput("low_stock_count"),
      textOutput("total_value")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Dashboard",
                 br(),
                 fluidRow(
                   column(6, plotOutput("stock_chart")),
                   column(6, plotOutput("category_chart"))
                 ),
                 br(),
                 h4("Inventory Table"),
                 DTOutput("inventory_table")
        ),
        
        tabPanel("Alerts",
                 br(),
                 h3("⚠️ Low Stock Alerts"),
                 DTOutput("alerts_table")
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Reactive filtered data
  filtered_data <- reactive({
    data <- inventory_data
    
    if(input$category_filter != "All") {
      data <- data %>% filter(Category == input$category_filter)
    }
    
    if(input$status_filter != "All") {
      data <- data %>% filter(Status == input$status_filter)
    }
    
    return(data)
  })
  
  # Summary outputs
  output$total_products <- renderText({
    paste("Total Products:", nrow(filtered_data()))
  })
  
  output$low_stock_count <- renderText({
    low_stock <- sum(filtered_data()$Status == "Low Stock")
    paste("Low Stock Items:", low_stock)
  })
  
  output$total_value <- renderText({
    total <- sum(filtered_data()$Stock_Value)
    paste("Total Inventory Value: $", format(round(total, 2), big.mark = ","))
  })
  
  # Stock levels bar chart
  output$stock_chart <- renderPlot({
    data <- filtered_data()
    
    ggplot(data, aes(x = reorder(Product, Current_Stock), 
                     y = Current_Stock, 
                     fill = Status)) +
      geom_bar(stat = "identity") +
      geom_hline(yintercept = 100, linetype = "dashed", color = "red", size = 1) +
      coord_flip() +
      scale_fill_manual(values = c("Low Stock" = "#e74c3c", "Adequate" = "#27ae60")) +
      labs(title = "Current Stock Levels",
           x = "Product",
           y = "Quantity") +
      theme_minimal() +
      theme(legend.position = "bottom")
  })
  
  # Category distribution pie chart
  output$category_chart <- renderPlot({
    data <- filtered_data() %>%
      group_by(Category) %>%
      summarise(Total_Stock = sum(Current_Stock))
    
    ggplot(data, aes(x = "", y = Total_Stock, fill = Category)) +
      geom_bar(stat = "identity", width = 1) +
      coord_polar("y") +
      labs(title = "Stock by Category") +
      theme_minimal() +
      theme(axis.title = element_blank(),
            axis.text = element_blank(),
            panel.grid = element_blank())
  })
  
  # Inventory table
  output$inventory_table <- renderDT({
    data <- filtered_data() %>%
      select(Product, Category, Current_Stock, Reorder_Level, 
             Unit_Price, Stock_Value, Status)
    
    datatable(data, 
              options = list(pageLength = 10),
              rownames = FALSE) %>%
      formatCurrency(c("Unit_Price", "Stock_Value"), "$") %>%
      formatStyle('Status',
                  backgroundColor = styleEqual(
                    c('Low Stock', 'Adequate'),
                    c('#ffcccc', '#ccffcc')
                  ))
  })
  
  # Alerts table
  output$alerts_table <- renderDT({
    alerts <- inventory_data %>%
      filter(Status == "Low Stock") %>%
      mutate(Shortage = Reorder_Level - Current_Stock) %>%
      select(Product, Category, Current_Stock, Reorder_Level, Shortage) %>%
      arrange(desc(Shortage))
    
    datatable(alerts,
              options = list(pageLength = 10),
              rownames = FALSE) %>%
      formatStyle('Shortage',
                  backgroundColor = styleInterval(c(10, 50), 
                                                  c('#ffffcc', '#ffcc99', '#ff9999')))
  })
}

shinyApp(ui = ui, server = server)