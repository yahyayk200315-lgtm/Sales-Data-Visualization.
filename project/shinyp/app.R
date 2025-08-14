library(shiny)
library(RMySQL)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(lubridate)

# Database connection
con <- dbConnect(
  RMySQL::MySQL(),
  dbname = "supplement_sales",
  host = "localhost",
  user = "root",
  password = "mysql123"
)

# Read all data with aliased column names to match provided structure
query <- "
  SELECT 
    Sales.sale_date AS Date, 
    Products.product_name AS Product.Name, 
    Products.category AS Category,
    Sales.units_sold AS Units.Sold,
    Sales.price AS Price,
    Sales.revenue AS Revenue,
    Sales.discount AS Discount,
    Sales.units_returned AS Units.Returned,
    Locations.location_name AS Location,
    Platforms.platform_name AS Platform
  FROM Sales
  JOIN Locations ON Sales.location_id = Locations.location_id
  JOIN Platforms ON Sales.platform_id = Platforms.platform_id
  JOIN Products ON Sales.product_id = Products.product_id;
"
sales_data <- dbGetQuery(con, query)

# Diagnose column names
print("Column names in sales_data:")
print(colnames(sales_data))

# Diagnose Date column
print("Sample of Date column:")
print(head(sales_data$Date, 10))
print("Unique values in Date:")
print(unique(head(sales_data$Date, 100)))
print("Any NA or empty values in Date:")
print(sum(is.na(sales_data$Date) | sales_data$Date == ""))

# Convert Date to Date type with robust handling
sales_data$Date <- tryCatch({
  # Try common date formats
  as.Date(sales_data$Date, format = "%Y-%m-%d")  # Standard ISO format
}, warning = function(w) {
  message("Warning in date conversion: ", w$message)
  # Try alternative format
  as.Date(sales_data$Date, format = "%d/%m/%Y")  # DD/MM/YYYY
}, error = function(e) {
  message("Error in date conversion: ", e$message)
  # Try another format or fallback
  as.Date(sales_data$Date, format = "%m/%d/%Y")  # MM/DD/YYYY
})

# Check for conversion issues
if (all(is.na(sales_data$Date))) {
  stop("Date conversion failed for all Date values. Please check the date format.")
} else if (any(is.na(sales_data$Date))) {
  message("Warning: Some Date values could not be converted to dates. Replacing NAs with a default date.")
  sales_data$Date[is.na(sales_data$Date)] <- as.Date("1970-01-01")
}

# UI
ui <- fluidPage(
  titlePanel("💊 Supplement Sales Dashboard"),
  sidebarLayout(
    sidebarPanel(
      selectInput("location", "Location", choices = c("All", unique(sales_data$Location))),
      selectInput("platform", "Platform", choices = c("All", unique(sales_data$Platform))),
      selectInput("product", "Product", choices = c("All", unique(sales_data$Product.Name))),
      selectInput("category", "Category", choices = c("All", unique(sales_data$Category)))
    ),
    mainPanel(
      fluidRow(
        column(6, h4("📦 Total Units Sold"), textOutput("units_sold")),
        column(6, h4("💰 Total Revenue"), textOutput("revenue"))
      ),
      hr(),
      h3("Sales Trends"),
      fluidRow(
        column(6, plotlyOutput("trend_plot")),
        column(6, plotlyOutput("category_pie"))
      ),
      hr(),
      h3("Product and Platform Insights"),
      fluidRow(
        column(6, plotlyOutput("top_products_bar")),
        column(6, plotlyOutput("platform_share"))
      ),
      hr(),
      h3("Location and Category Analysis"),
      fluidRow(
        column(6, plotlyOutput("location_heatmap")),
        column(6, plotlyOutput("category_trend"))
      ),
      hr(),
      h3("Detailed Sales Metrics"),
      fluidRow(
        column(6, plotlyOutput("revenue_by_product")),
        column(6, plotlyOutput("units_by_platform"))
      ),
      hr(),
      h3("Advanced Analytics"),
      fluidRow(
        column(6, plotlyOutput("sales_funnel")),
        column(6, plotlyOutput("monthly_boxplot"))
      ),
      hr(),
      h3("Sales Data Table"),
      DTOutput("sales_table")
    )
  )
)

# Server
server <- function(input, output, session) {
  # Reactive filtered data
  filtered_data <- reactive({
    df <- sales_data
    if (input$location != "All") df <- df %>% filter(Location == input$location)
    if (input$platform != "All") df <- df %>% filter(Platform == input$platform)
    if (input$product != "All") df <- df %>% filter(Product.Name == input$product)
    if (input$category != "All") df <- df %>% filter(Category == input$category)
    df
  })
  
  # Total Units Sold
  output$units_sold <- renderText({
    sum(filtered_data()$Units.Sold, na.rm = TRUE)
  })
  
  # Total Revenue
  output$revenue <- renderText({
    paste0("$", format(sum(filtered_data()$Revenue, na.rm = TRUE), big.mark = ","))
  })
  
  # 1. Weekly Revenue Trend (Line Plot)
  output$trend_plot <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Date) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE))
    
    plot_ly(df, x = ~Date, y = ~Revenue, type = "scatter", mode = "lines+markers",
            line = list(color = "#1f77b4", width = 2),
            marker = list(size = 8)) %>%
      layout(title = "Weekly Revenue Trend",
             xaxis = list(title = "Date", gridcolor = "#e5e5e5"),
             yaxis = list(title = "Revenue ($)", gridcolor = "#e5e5e5"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa",
             font = list(family = "Arial"))
  })
  
  # 2. Category Distribution (Pie Chart)
  output$category_pie <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Category) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE))
    
    plot_ly(df, labels = ~Category, values = ~Revenue, type = "pie",
            marker = list(colors = RColorBrewer::brewer.pal(8, "Set2"))) %>%
      layout(title = "Revenue by Category",
             showlegend = TRUE,
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 3. Top Products by Revenue (Bar Chart)
  output$top_products_bar <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Product.Name) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE)) %>%
      arrange(desc(Revenue)) %>%
      slice_head(n = 10)
    
    plot_ly(df, x = ~reorder(Product.Name, -Revenue), y = ~Revenue, type = "bar",
            marker = list(color = "#ff7f0e")) %>%
      layout(title = "Top 10 Products by Revenue",
             xaxis = list(title = "Product", tickangle = 45),
             yaxis = list(title = "Revenue ($)", gridcolor = "#e5e5e5"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 4. Platform Revenue Share (Donut Chart)
  output$platform_share <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Platform) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE))
    
    plot_ly(df, labels = ~Platform, values = ~Revenue, type = "pie",
            hole = 0.4,
            marker = list(colors = RColorBrewer::brewer.pal(6, "Set3"))) %>%
      layout(title = "Revenue Share by Platform",
             showlegend = TRUE,
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 5. Location Revenue Heatmap
  output$location_heatmap <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Location, Date) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE))
    
    plot_ly(df, x = ~Date, y = ~Location, z = ~Revenue, type = "heatmap",
            colorscale = "Viridis") %>%
      layout(title = "Revenue Heatmap by Location and Date",
             xaxis = list(title = "Date"),
             yaxis = list(title = "Location"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 6. Category Revenue Trend (Stacked Area)
  output$category_trend <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Date, Category) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE))
    
    plot_ly(df, x = ~Date, y = ~Revenue, color = ~Category, type = "scatter",
            mode = "lines", stackgroup = "one",
            line = list(width = 0.5),
            fillcolor = ~RColorBrewer::brewer.pal(8, "Set2")[as.numeric(factor(Category))]) %>%
      layout(title = "Revenue Trend by Category",
             xaxis = list(title = "Date", gridcolor = "#e5e5e5"),
             yaxis = list(title = "Revenue ($)", gridcolor = "#e5e5e5"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 7. Revenue by Product Over Time (Line Plot)
  output$revenue_by_product <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Date, Product.Name) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE)) %>%
      arrange(desc(Revenue)) %>%
      slice_head(n = 5, by = Product.Name)
    
    plot_ly(df, x = ~Date, y = ~Revenue, color = ~Product.Name, type = "scatter",
            mode = "lines+markers",
            marker = list(size = 6)) %>%
      layout(title = "Top 5 Products Revenue Trend",
             xaxis = list(title = "Date", gridcolor = "#e5e5e5"),
             yaxis = list(title = "Revenue ($)", gridcolor = "#e5e5e5"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 8. Units Sold by Platform (Bar Chart)
  output$units_by_platform <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Platform) %>%
      summarise(Units.Sold = sum(Units.Sold, na.rm = TRUE))
    
    plot_ly(df, x = ~Platform, y = ~Units.Sold, type = "bar",
            marker = list(color = "#2ca02c")) %>%
      layout(title = "Units Sold by Platform",
             xaxis = list(title = "Platform", tickangle = 45),
             yaxis = list(title = "Units Sold", gridcolor = "#e5e5e5"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 9. Sales Funnel by Category
  output$sales_funnel <- renderPlotly({
    df <- filtered_data() %>%
      group_by(Category) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE)) %>%
      arrange(desc(Revenue))
    
    plot_ly(df, x = ~Revenue, y = ~Category, type = "funnel",
            marker = list(color = "#d62728")) %>%
      layout(title = "Sales Funnel by Category",
             yaxis = list(title = "Category"),
             xaxis = list(title = "Revenue ($)", gridcolor = "#e5e5e5"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # 10. Monthly Revenue Boxplot
  output$monthly_boxplot <- renderPlotly({
    df <- filtered_data() %>%
      mutate(month = floor_date(Date, "month")) %>%
      group_by(month, Location) %>%
      summarise(Revenue = sum(Revenue, na.rm = TRUE))
    
    plot_ly(df, x = ~month, y = ~Revenue, color = ~Location, type = "box") %>%
      layout(title = "Monthly Revenue Distribution by Location",
             xaxis = list(title = "Month", gridcolor = "#e5e5e5"),
             yaxis = list(title = "Revenue ($)", gridcolor = "#e5e5e5"),
             plot_bgcolor = "#f8f9fa",
             paper_bgcolor = "#f8f9fa")
  })
  
  # Sales Data Table
  output$sales_table <- renderDT({
    filtered_data() %>%
      select(Date, Location, Platform, Product.Name, Category, Units.Sold, Revenue) %>%
      mutate(Revenue = paste0("$", format(Revenue, big.mark = ",")))
  }, options = list(pageLength = 10))
}

# Run the app
shinyApp(ui = ui, server = server)
