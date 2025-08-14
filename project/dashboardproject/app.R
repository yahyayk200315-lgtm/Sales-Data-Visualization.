library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(dplyr)
library(lubridate)
library(scales)
library(DT)
library(tidyr)


con <- dbConnect(
  RMySQL::MySQL(),
  dbname = "supplement_sales",
  host = "localhost",
  user = "root",
  password = "mysql123"
)

# Read all data
query <- "
  SELECT 
    Sales.*, 
    Locations.location_name, 
    Platforms.platform_name, 
    Products.product_name, 
    Products.category
  FROM Sales
  JOIN Locations ON Sales.location_id = Locations.location_id
  JOIN Platforms ON Sales.platform_id = Platforms.platform_id
  JOIN Products ON Sales.product_id = Products.product_id;
"
sales_data <- dbGetQuery(con, query)
# Define UI
ui <- dashboardPage(
  dashboardHeader(title = "Supplement Sales Analytics", titleWidth = 300),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard")),
      menuItem("Raw Data", tabName = "rawdata", icon = icon("table"))
    )),
    dateRangeInput("date_range", "Date Range:",
                   start = min(sales_data$date),
                   end = max(sales_data$date),
                   min = min(sales_data$date),
                   max = max(sales_data$date)),
    selectInput("category_filter", "Category:",
                choices = c("All", unique(sales_data$category)),
                selected = "All"),
    selectInput("product_filter", "Product:",
                choices = c("All", unique(sales_data$product_name)),
                selected = "All"),
    selectInput("location_filter", "Location:",
                choices = c("All", unique(sales_data$location)),
                selected = "All")
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "dashboard",
              fluidRow(
                valueBoxOutput("total_revenue_box", width = 3),
                valueBoxOutput("total_units_box", width = 3),
                valueBoxOutput("avg_return_rate_box", width = 3),
                valueBoxOutput("avg_discount_box", width = 3)
              ),
              fluidRow(
                box(title = "1. Revenue Trend (Weekly)", width = 6, plotlyOutput("revenue_trend")),
                box(title = "2. Units Sold vs Returned", width = 6, plotlyOutput("units_sold_returned"))
              ),
              fluidRow(
                box(title = "3. Top Products by Revenue", width = 6, plotlyOutput("top_products")),
                box(title = "4. Product Return Rates", width = 6, plotlyOutput("return_rates"))
              ),
              fluidRow(
                box(title = "5. Sales by Category", width = 6, plotlyOutput("category_sales")),
                box(title = "6. Location Performance", width = 6, plotlyOutput("location_performance"))
              ),
              fluidRow(
                box(title = "7. Discount Impact Analysis", width = 6, plotlyOutput("discount_impact")),
                box(title = "8. Monthly Sales Heatmap", width = 6, plotlyOutput("monthly_heatmap"))
              ),
              fluidRow(
                box(title = "9. Product Price vs Volume", width = 6, plotlyOutput("price_volume")),
                box(title = "10. Platform Comparison", width = 6, plotlyOutput("platform_comparison"))
              )
      ),
      tabItem(tabName = "rawdata",
              box(width = 12, DT::dataTableOutput("raw_data_table"))
      )
    )
  )
  
  # Define server logic
  server <- function(input, output, session) {
    
    # Reactive data filtering
    filtered_data <- reactive({
      data <- sales_data %>%
        filter(date >= input$date_range[1] & date <= input$date_range[2])
      
      if (input$category_filter != "All") {
        data <- data %>% filter(category == input$category_filter)
      }
      
      if (input$product_filter != "All") {
        data <- data %>% filter(product_name == input$product_filter)
      }
      
      if (input$location_filter != "All") {
        data <- data %>% filter(location == input$location_filter)
      }
      
      data
    })
    
    # Update product choices based on category
    observe({
      products <- if (input$category_filter == "All") {
        unique(sales_data$product_name)
      } else {
        unique(sales_data$product_name[sales_data$category == input$category_filter])
      }
      updateSelectInput(session, "product_filter", choices = c("All", products))
    })
    
    # Value boxes
    output$total_revenue_box <- renderValueBox({
      total <- sum(filtered_data()$revenue, na.rm = TRUE)
      valueBox(
        paste0("$", format(round(total/1000), big.mark = ","), "K"),
        "Total Revenue",
        icon = icon("dollar-sign"),
        color = "green"
      )
    })
    
    output$total_units_box <- renderValueBox({
      units <- sum(filtered_data()$units_sold, na.rm = TRUE)
      valueBox(
        format(units, big.mark = ","),
        "Units Sold",
        icon = icon("boxes"),
        color = "blue"
      )
    })
    
    output$avg_return_rate_box <- renderValueBox({
      rate <- mean(filtered_data()$return_rate, na.rm = TRUE) * 100
      valueBox(
        paste0(round(rate, 1), "%"),
        "Avg Return Rate",
        icon = icon("exchange-alt"),
        color = ifelse(rate > 5, "red", "yellow")
      )
    })
    
    output$avg_discount_box <- renderValueBox({
      discount <- mean(filtered_data()$discount, na.rm = TRUE) * 100
      valueBox(
        paste0(round(discount, 1), "%"),
        "Avg Discount",
        icon = icon("tags"),
        color = "purple"
      )
    })
    
    # Visualization 1: Revenue Trend (Weekly)
    output$revenue_trend <- renderPlotly({
      trend_data <- filtered_data() %>%
        group_by(week_start) %>%
        summarise(revenue = sum(revenue))
      
      p <- ggplot(trend_data, aes(x = week_start, y = revenue, text = paste(
        "Week:", format(week_start, "%b %d, %Y"),
        "<br>Revenue:", dollar(revenue)
      ))) +
        geom_line(color = "#4E79A7", size = 1) +
        geom_point(color = "#4E79A7", size = 2) +
        labs(x = "Week", y = "Revenue") +
        scale_y_continuous(labels = dollar) +
        theme_minimal() +
        theme(plot.background = element_rect(fill = "#F5F5F5"),
              panel.background = element_rect(fill = "#F5F5F5"))
      
      ggplotly(p, tooltip = "text") %>%
        layout(hoverlabel = list(bgcolor = "white"),
               xaxis = list(fixedrange = TRUE),
               yaxis = list(fixedrange = TRUE)) %>%
        config(displayModeBar = FALSE)
    })
    
    # Visualization 2: Units Sold vs Returned
    output$units_sold_returned <- renderPlotly({
      units_data <- filtered_data() %>%
        group_by(date) %>%
        summarise(units_sold = sum(units_sold),
                  units_returned = sum(units_returned)) %>%
        pivot_longer(cols = c(units_sold, units_returned), 
                     names_to = "metric", values_to = "count")
      
      p <- ggplot(units_data, aes(x = date, y = count, color = metric,
                                  text = paste(
                                    "Date:", format(date, "%b %d, %Y"),
                                    "<br>Count:", comma(count),
                                    "<br>Type:", ifelse(metric == "units_sold", "Sold", "Returned")
                                  ))) +
        geom_line(size = 1) +
        scale_color_manual(values = c("units_sold" = "#59A14F", "units_returned" = "#E15759")) +
        labs(x = "Date", y = "Count", color = "") +
        scale_y_continuous(labels = comma) +
        theme_minimal() +
        theme(legend.position = "top",
              plot.background = element_rect(fill = "#F5F5F5"),
              panel.background = element_rect(fill = "#F5F5F5"))
      
      ggplotly(p, tooltip = "text") %>%
        layout(hoverlabel = list(bgcolor = "white"),
               xaxis = list(fixedrange = TRUE),
               yaxis = list(fixedrange = TRUE)) %>%
        config(displayModeBar = FALSE)
    })
    
    # Visualization 3: Top Products by Revenue
    output$top_products <- renderPlotly({
      top_products <- filtered_data() %>%
        group_by(product_name) %>%
        summarise(revenue = sum(revenue)) %>%
        arrange(desc(revenue)) %>%
        head(10)
      
      p <- ggplot(top_products, aes(x = reorder(product_name, revenue), y = revenue,
                                    text = paste(
                                      "Product:", product_name,
                                      "<br>Revenue:", dollar(revenue)
                                    ))) +
        geom_bar(stat = "identity", fill = "#76B7B2") +
        coord_flip() +
        labs(x = "", y = "Revenue") +
        scale_y_continuous(labels = dollar) +
        theme_minimal() +
        theme(plot.background = element_rect(fill = "#F5F5F5"),
              panel.background = element_rect(fill = "#F5F5F5"))
      
      ggplotly(p, tooltip = "text") %>%
        layout(hoverlabel = list(bgcolor = "white"),
               xaxis = list(fixedrange = TRUE),
               yaxis = list(fixedrange = TRUE)) %>%
        config(displayModeBar = FALSE)
    })
    
    shinyApp(ui = ui, server = server)
