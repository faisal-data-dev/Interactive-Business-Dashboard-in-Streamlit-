# ---------------------------------------------------------------------------
# 1. AUTO-INSTALL & LOAD REQUIRED PACKAGES
# This section solves the "could not find function" error by ensuring 
# the shiny library is properly installed and loaded before the app runs.
# ---------------------------------------------------------------------------
required_packages <- c("shiny", "shinydashboard", "dplyr", "plotly", "ggplot2", "tidyr")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# ---------------------------------------------------------------------------
# 2. GENERATE SYNTHETIC DATASET
# Mimics the Global Superstore Dataset[cite: 1]
# ---------------------------------------------------------------------------
set.seed(42)
regions <- c('North America', 'EMEA', 'APAC', 'LATAM')
categories <- c('Technology', 'Furniture', 'Office Supplies')
sub_categories <- c('Phones', 'Chairs', 'Paper', 'Appliances', 'Storage', 'Tables', 'Accessories')
customers <- c('Alice Smith', 'Bob Jones', 'Charlie Brown', 'Diana Prince', 'Evan Wright', 'Frank Castle', 'Gwen Stacy')

n_samples <- 1000
df <- data.frame(
  Order_ID = paste0("CA-2026-", 1000:(1000 + n_samples - 1)),
  Region = sample(regions, n_samples, replace = TRUE),
  Category = sample(categories, n_samples, replace = TRUE),
  Sub_Category = sample(sub_categories, n_samples, replace = TRUE),
  Sales = round(runif(n_samples, 50, 5000), 2),
  Profit = round(runif(n_samples, -500, 1500), 2),
  Customer_Name = sample(customers, n_samples, replace = TRUE)
)

# ---------------------------------------------------------------------------
# 3. DEFINE USER INTERFACE (UI)[cite: 1]
# ---------------------------------------------------------------------------
ui <- dashboardPage(
  dashboardHeader(title = "Global Superstore Dashboard", titleWidth = 350),
  
  # Dashboard Filters (Region, Category, Sub-Category)[cite: 1]
  dashboardSidebar(
    width = 300,
    h4(" Filter Options", style = "padding: 10px; color: white;"),
    selectInput("region", "Select Region", choices = unique(df$Region), selected = unique(df$Region), multiple = TRUE),
    selectInput("category", "Select Category", choices = unique(df$Category), selected = unique(df$Category), multiple = TRUE),
    selectInput("subcategory", "Select Sub-Category", choices = unique(df$Sub_Category), selected = unique(df$Sub_Category), multiple = TRUE)
  ),
  
  # Main Dashboard Body
  dashboardBody(
    # Key Performance Indicators (Total Sales, Profit)[cite: 1]
    fluidRow(
      valueBoxOutput("kpi_sales", width = 4),
      valueBoxOutput("kpi_profit", width = 4),
      valueBoxOutput("kpi_orders", width = 4)
    ),
    
    # Interactive Charts[cite: 1]
    fluidRow(
      box(plotlyOutput("sales_profit_plot"), width = 6, title = "Sales & Profit by Sub-Category", status = "primary", solidHeader = TRUE),
      box(plotlyOutput("top_cust_plot"), width = 6, title = "Top 5 Customers by Sales", status = "success", solidHeader = TRUE)
    )
  )
)

# ---------------------------------------------------------------------------
# 4. DEFINE SERVER LOGIC
# ---------------------------------------------------------------------------
server <- function(input, output) {
  
  # Reactive Data Filtering
  filtered_data <- reactive({
    req(input$region, input$category, input$subcategory) 
    df %>%
      filter(Region %in% input$region,
             Category %in% input$category,
             Sub_Category %in% input$subcategory)
  })
  
  # Render Sales KPI[cite: 1]
  output$kpi_sales <- renderValueBox({
    total_sales <- sum(filtered_data()$Sales, na.rm = TRUE)
    valueBox(
      paste0("$", format(round(total_sales, 2), big.mark = ",")), 
      "Total Sales", icon = icon("credit-card"), color = "light-blue"
    )
  })
  
  # Render Profit KPI[cite: 1]
  output$kpi_profit <- renderValueBox({
    total_profit <- sum(filtered_data()$Profit, na.rm = TRUE)
    valueBox(
      paste0("$", format(round(total_profit, 2), big.mark = ",")), 
      "Total Profit", icon = icon("chart-line"), color = "green"
    )
  })
  
  # Render Order Count KPI
  output$kpi_orders <- renderValueBox({
    total_orders <- nrow(filtered_data())
    valueBox(
      format(total_orders, big.mark = ","), 
      "Total Orders", icon = icon("shopping-cart"), color = "purple"
    )
  })
  
  # Render Sales & Profit Chart (Segment-wise performance)[cite: 1]
  output$sales_profit_plot <- renderPlotly({
    plot_data <- filtered_data() %>%
      group_by(Sub_Category) %>%
      summarise(Sales = sum(Sales), Profit = sum(Profit), .groups = 'drop') %>%
      pivot_longer(cols = c(Sales, Profit), names_to = "Metric", values_to = "Amount")
    
    p <- ggplot(plot_data, aes(x = Sub_Category, y = Amount, fill = Metric)) +
      geom_bar(stat = "identity", position = "dodge") +
      theme_minimal() +
      labs(x = "", y = "Amount ($)") +
      scale_fill_manual(values = c("Sales" = "#3498db", "Profit" = "#2ecc71"))
    
    ggplotly(p) %>% config(displayModeBar = FALSE)
  })
  
  # Render Top 5 Customers Chart[cite: 1]
  output$top_cust_plot <- renderPlotly({
    top_cust <- filtered_data() %>%
      group_by(Customer_Name) %>%
      summarise(Total_Sales = sum(Sales), .groups = 'drop') %>%
      arrange(desc(Total_Sales)) %>%
      head(5)
    
    p <- ggplot(top_cust, aes(x = reorder(Customer_Name, Total_Sales), y = Total_Sales, text = paste("Sales: $", round(Total_Sales, 2)))) +
      geom_bar(stat = "identity", fill = "#f39c12") +
      coord_flip() +
      theme_minimal() +
      labs(x = "", y = "Total Sales ($)")
    
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })
}

# ---------------------------------------------------------------------------
# 5. RUN APPLICATION
# ---------------------------------------------------------------------------
shinyApp(ui, server)
