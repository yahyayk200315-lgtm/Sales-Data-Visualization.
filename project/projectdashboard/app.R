library(shiny)
library(DBI)
library(RMySQL)
library(dplyr)
library(ggplot2)
library(plotly)
library(lubridate)
library(zoo)
library(tidyr)
library(shinythemes)
library(reshape2)
library(scales)
library(viridis)
library(stringr)
library(rlang)

# Custom theme for consistent styling
custom_theme <- function() {
  theme_minimal(base_size = 14) +
    theme(
      plot.background = element_rect(fill = "#222", color = NA),
      panel.background = element_rect(fill = "#222", color = NA),
      panel.grid.major = element_line(color = "#444"),
      panel.grid.minor = element_line(color = "#333"),
      text = element_text(color = "white"),
      axis.text = element_text(color = "white"),
      axis.title = element_text(color = "white"),
      plot.title = element_text(color = "white", face = "bold"),
      plot.subtitle = element_text(color = "white"),
      legend.background = element_rect(fill = "#222", color = NA),
      legend.text = element_text(color = "white"),
      legend.title = element_text(color = "white"),
      strip.background = element_rect(fill = "#444", color = "#666"),
      strip.text = element_text(color = "white")
    )
}

ui <- navbarPage(
  title = HTML("<span style='color: #00d4ff; font-weight: bold;'>📊 Advanced Sales Analytics</span>"),
  theme = shinytheme("cyborg"),
  
  # Enhanced Time Series Tab
  tabPanel("🕒 Time Series Intelligence",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("📈 Time Series Controls", style = "color: #00d4ff;"),
                      selectInput("platform", "Platform Selection:",
                                  choices = NULL),
                      
                      checkboxInput("smooth", "Apply LOESS Smoothing", TRUE),
                      
                      selectInput("sample_size", "Sample Size:",
                                  choices = c("All", "1000", "2000", "3000"),
                                  selected = "All"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("📊 Quick Stats", style = "color: #00d4ff;"),
                        verbatimTextOutput("quick_stats", placeholder = TRUE),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Trend Analysis",
                               plotlyOutput("enhanced_trend_plot", height = "400px"),
                               plotlyOutput("moving_avg_plot", height = "350px")),
                      tabPanel("Decomposition",
                               plotlyOutput("decomposition_plot", height = "500px"))
                    )
             )
           )
  ),
  
  # Enhanced Insights Tab
  tabPanel("💡 Business Insights",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("🎯 Insight Controls", style = "color: #00d4ff;"),
                      helpText("Enhanced visualizations with modern styling"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("🏆 Top Performers", style = "color: #00d4ff;"),
                        verbatimTextOutput("top_performers"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Distribution Analysis",
                               plotlyOutput("enhanced_boxplot", height = "400px"),
                               plotlyOutput("enhanced_bubble", height = "350px")),
                      tabPanel("Category Performance",
                               plotlyOutput("enhanced_treemap", height = "400px"),
                               plotlyOutput("enhanced_bar_chart", height = "350px"))
                    )
             )
           )
  ),
  
  # Enhanced Supply Chain Tab
  tabPanel("🔗 Supply Chain Analytics",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("⚙️ Supply Chain Metrics", style = "color: #00d4ff;"),
                      helpText("Enhanced supply chain visualization with key performance indicators"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("⚡ KPI Dashboard", style = "color: #00d4ff;"),
                        verbatimTextOutput("supply_kpis"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Efficiency Metrics",
                               plotlyOutput("enhanced_inventory_bar", height = "400px"),
                               plotlyOutput("enhanced_lead_time", height = "350px")),
                      tabPanel("Performance Gauge",
                               plotlyOutput("enhanced_fulfillment_gauge", height = "750px"))
                    )
             )
           )
  ),
  
  # Advanced Analytics Tab
  tabPanel("🔬 Advanced Analytics",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("🧮 Statistical Models", style = "color: #00d4ff;"),
                      
                      selectInput("regression_category", "Select Category:", choices = NULL),
                      
                      selectInput("model_type", "Analysis Type:",
                                  choices = c("Linear Regression" = "linear",
                                              "Polynomial Regression" = "poly")),
                      
                      selectInput("target_variable", "Target Variable:",
                                  choices = c("Revenue" = "revenue",
                                              "Units Sold" = "units_sold",
                                              "Return Rate" = "return_rate")),
                      
                      conditionalPanel(
                        condition = "input.model_type == 'poly'",
                        sliderInput("poly_degree", "Polynomial Degree:",
                                    min = 2, max = 5, value = 2)
                      ),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("📈 Model Performance", style = "color: #00d4ff;"),
                        verbatimTextOutput("model_summary"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Regression Analysis",
                               plotlyOutput("advanced_regression", height = "400px"),
                               plotlyOutput("enhanced_residual_plot", height = "350px"))
                    )
             )
           )
  ),
  
  # Enhanced Correlation Tab
  tabPanel("🔄 Correlation Intelligence",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("🔍 Correlation Analysis", style = "color: #00d4ff;"),
                      
                      selectInput("corr_method", "Correlation Method:",
                                  choices = c("Pearson" = "pearson",
                                              "Spearman" = "spearman",
                                              "Kendall" = "kendall")),
                      
                      helpText("Enhanced correlation matrix with modern styling"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("🎯 Key Correlations", style = "color: #00d4ff;"),
                        verbatimTextOutput("correlation_insights"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Correlation Matrix",
                               plotlyOutput("enhanced_correlation", height = "500px")),
                      tabPanel("Scatter Analysis",
                               plotOutput("enhanced_scatter_matrix", height = "600px"),
                               plotlyOutput("enhanced_revenue_vs_returned", height = "400px"))
                    )
             )
           )
  ),
  
  # 1. iHerb Analytics Tab
  tabPanel("🛒 iHerb Analytics",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("🛒 iHerb Controls", style = "color: #00d4ff;"),
                      
                      dateRangeInput("iherb_date_range", "Date Range:",
                                     start = "2021-01-01", end = "2024-12-31"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("📊 iHerb Summary", style = "color: #00d4ff;"),
                        verbatimTextOutput("iherb_summary"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Revenue & Sales",
                               plotlyOutput("iherb_revenue_time", height = "300px"),
                               plotlyOutput("iherb_units_bar", height = "400px")),
                      tabPanel("Returns & Pricing",
                               plotlyOutput("iherb_return_rate", height = "300px"),
                               plotlyOutput("iherb_avg_price", height = "300px")),
                      tabPanel("Top Products",
                               plotlyOutput("iherb_top_products", height = "400px"),
                               plotlyOutput("iherb_geo_sales", height = "300px"))
                    )
             )
           )
  ),
  
  # 2. Amazon Analytics Tab
  tabPanel("📦 Amazon Analytics",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("📦 Amazon Controls", style = "color: #00d4ff;"),
                      
                      dateRangeInput("amazon_date_range", "Date Range:",
                                     start = "2021-01-01", end = "2024-12-31"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("📊 Amazon Summary", style = "color: #00d4ff;"),
                        verbatimTextOutput("amazon_summary"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Revenue & Sales",
                               plotlyOutput("amazon_revenue_time", height = "300px"),
                               plotlyOutput("amazon_units_bar", height = "400px")),
                      tabPanel("Returns & Pricing",
                               plotlyOutput("amazon_return_rate", height = "300px"),
                               plotlyOutput("amazon_avg_price", height = "300px")),
                      tabPanel("Top Products",
                               plotlyOutput("amazon_top_products", height = "400px"),
                               plotlyOutput("amazon_geo_sales", height = "300px"))
                    )
             )
           )
  ),
  
  # 3. Walmart Analytics Tab
  tabPanel("🏪 Walmart Analytics",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("🏪 Walmart Controls", style = "color: #00d4ff;"),
                      
                      dateRangeInput("walmart_date_range", "Date Range:",
                                     start = "2021-01-01", end = "2024-12-31"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("📊 Walmart Summary", style = "color: #00d4ff;"),
                        verbatimTextOutput("walmart_summary"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Revenue & Sales",
                               plotlyOutput("walmart_revenue_time", height = "300px"),
                               plotlyOutput("walmart_units_bar", height = "400px")),
                      tabPanel("Returns & Pricing",
                               plotlyOutput("walmart_return_rate", height = "300px"),
                               plotlyOutput("walmart_avg_price", height = "300px")),
                      tabPanel("Top Products",
                               plotlyOutput("walmart_top_products", height = "400px"),
                               plotlyOutput("walmart_geo_sales", height = "300px"))
                    )
             )
           )
  ),)
  
  # 4. Statistical Insights Tab
  tabPanel("📊 Statistical Insights",
           fluidRow(
             column(3,
                    wellPanel(
                      style = "background-color: #2d2d2d; border: 1px solid #404040;",
                      h4("📊 Analysis Controls", style = "color: #00d4ff;"),
                      
                      selectInput("stats_platform", "Platform Comparison:",
                                  choices = c("All Platforms", "iHerb vs Amazon", "Amazon vs Walmart", "iHerb vs Walmart"),
                                  selected = "All Platforms"),
                      
                      selectInput("stats_metric", "Primary Metric:",
                                  choices = c("Revenue" = "revenue", "Units Sold" = "units_sold", "Return Rate" = "return_rate"),
                                  selected = "revenue"),
                      
                      hr(style = "border-color: #404040;"),
                      div(
                        h5("📈 Key Statistics", style = "color: #00d4ff;"),
                        verbatimTextOutput("key_statistics"),
                        style = "background-color: #1e1e1e; padding: 10px; border-radius: 5px;"
                      )
                    )
             ),
             column(9,
                    tabsetPanel(
                      tabPanel("Descriptive Stats",
                               plotlyOutput("descriptive_stats_plot", height = "400px"),
                               verbatimTextOutput("descriptive_stats_table")),
                      tabPanel("Category Analysis",
                               plotlyOutput("revenue_by_category", height = "400px"),
                               plotlyOutput("return_rate_analysis", height = "300px")),
                      tabPanel("Trend Analysis",
                               plotlyOutput("monthly_revenue_trends", height = "400px"),
                               plotlyOutput("platform_comparison", height = "300px"))
                    )
             )
           )
  )

server <- function(input, output, session) {
  # Database connection - using `local` to ensure it's not a global variable
  con <- tryCatch({
    dbConnect(
      MySQL(),
      user = "root",
      password = "mysql123",
      dbname = "supplement_sales",
      host = "localhost",
      port = 3306
    )
  }, error = function(e) {
    stop(paste("Failed to connect to database:", e$message))
  })
  
  # Reactive expression for database data (optimised to load once)
  db_data_raw <- reactive({
    query <- "
      SELECT s.Date, s.units_sold, s.revenue, s.units_returned,
             l.location_name, p.platform_name, pr.product_name, pr.category
      FROM Sales s
      JOIN Locations l ON s.location_id = l.location_id
      JOIN Platforms p ON s.platform_id = p.platform_id
      JOIN Products pr ON s.product_id = pr.product_id;
    "
    data <- dbGetQuery(con, query)
    data$Date <- as.Date(data$Date)
    
    data <- data %>%
      mutate(
        period = case_when(
          year(Date) %in% c(2021, 2022) ~ "First Two Years (2021–2022)",
          year(Date) %in% c(2023, 2024) ~ "Next Two Years (2023–2024)",
          TRUE ~ NA_character_
        ),
        return_rate = ifelse(units_sold > 0 & !is.na(units_returned),
                             (units_returned / units_sold) * 100, NA)
      ) %>%
      filter(!is.na(period))
    return(data)
  })
  
  # Reactive expression for sampled database data
  sales_data_sampled <- reactive({
    data <- db_data_raw()
    
    # Apply stratified sampling if not "All"
    if (input$sample_size != "All") {
      sample_size <- as.numeric(input$sample_size)
      data <- data %>%
        group_by(category) %>%
        sample_n(size = min(n(), sample_size), replace = FALSE) %>%
        ungroup()
    }
    return(data)
  })
  
  # Reactive expression for CSV data (loaded once and cleaned)
  csv_data_cleaned <- reactive({
    df <- read.csv("Supplement_Sales_Weekly_Expanded.csv")
    df$Date <- as.Date(df$Date)
    
    df <- df %>%
      rename(
        units_sold = `Units.Sold`,
        units_returned = `Units.Returned`,
        revenue = Revenue,
        category = Category,
        platform_name = Platform # Harmonize column name for ttest
      ) %>%
      mutate(
        units_sold = as.numeric(units_sold),
        units_returned = as.numeric(units_returned),
        revenue = as.numeric(revenue),
        return_rate = ifelse(units_sold > 0 & !is.na(units_returned),
                             (units_returned / units_sold) * 100, NA) # Calculate return_rate here
      ) %>%
      filter(!is.na(units_sold), !is.na(units_returned), !is.na(revenue), !is.na(category))
    return(df)
  })
  
  # Update input choices
  observe({
    platforms <- unique(db_data_raw()$platform_name)
    updateSelectInput(session, "platform", choices = platforms)
  })
  
  observe({
    platforms_csv <- unique(csv_data_cleaned()$platform_name) # Use cleaned CSV data for ttest platforms
    updateSelectInput(session, "ttest_platforms", choices = platforms_csv)
  })
  
  observe({
    categories_csv <- unique(csv_data_cleaned()$category) # Use CSV data for regression categories
    updateSelectInput(session, "regression_category", choices = categories_csv)
  })
  
  # Platform data for time series plots
  platform_data <- reactive({
    req(input$platform)
    sales_data_sampled() %>% # Use sampled data
      filter(platform_name == input$platform) %>%
      group_by(Date, period) %>%
      summarise(revenue = sum(revenue), .groups = "drop")
  })
  
  # Quick statistics output
  output$quick_stats <- renderText({
    req(input$platform)
    df <- sales_data_sampled() %>% filter(platform_name == input$platform)
    
    total_revenue <- sum(df$revenue, na.rm = TRUE)
    avg_return_rate <- mean(df$return_rate, na.rm = TRUE)
    total_units <- sum(df$units_sold, na.rm = TRUE)
    
    paste(
      sprintf("💰 Total Revenue: $%s", format(total_revenue, big.mark = ",", nsmall = 0)),
      sprintf("📦 Total Units: %s", format(total_units, big.mark = ",")),
      sprintf("↩️ Avg Return Rate: %.1f%%", avg_return_rate),
      sprintf("📊 Data Points: %d", nrow(df)),
      sep = "\n"
    )
  })
  
  # Enhanced trend plot
  output$enhanced_trend_plot <- renderPlotly({
    df <- platform_data()
    p <- ggplot(df, aes(x = Date, y = revenue, color = period)) +
      geom_line(alpha = 0.7, size = 1.2) +
      scale_color_viridis_d(option = "plasma") +
      scale_y_continuous(labels = dollar_format()) +
      labs(
        title = paste("Revenue Trends:", input$platform),
        subtitle = "Enhanced visualization with period comparison",
        x = "Date", y = "Revenue"
      ) +
      custom_theme()
    
    if (input$smooth) {
      p <- p + geom_smooth(method = "loess", se = FALSE, size = 1.5, color = "#00d4ff") # Added color for smooth line
    }
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        legend = list(font = list(color = "white")), # Ensure legend text is white
        title = list(font = list(color = "white")), # Ensure title is white
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced moving average
  output$moving_avg_plot <- renderPlotly({
    df <- platform_data() %>%
      arrange(Date) %>%
      group_by(period) %>%
      mutate(moving_avg = zoo::rollmean(revenue, k = 4, fill = NA, align = "right"))
    
    p <- ggplot(df, aes(x = Date, y = moving_avg, color = period)) +
      geom_line(size = 1.2) +
      scale_color_viridis_d(option = "viridis") +
      scale_y_continuous(labels = dollar_format()) +
      labs(
        title = "4-Week Moving Average",
        subtitle = "Smoothed trends with enhanced styling",
        y = "Moving Avg Revenue"
      ) +
      custom_theme()
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        legend = list(font = list(color = "white")),
        title = list(font = list(color = "white")),
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced decomposition
  output$decomposition_plot <- renderPlotly({
    df <- platform_data() %>%
      arrange(Date) %>%
      complete(Date = seq(min(Date), max(Date), by = "week")) %>%
      fill(revenue, .direction = "downup")
    
    # Ensure enough observations for decomposition (at least 2 full periods)
    if (nrow(df) < (2 * 52)) { # 2 years of weekly data needed
      return(plotly_empty() %>% layout(title = "Not enough data for decomposition"))
    }
    
    ts_data <- ts(df$revenue, frequency = 52)
    decomposed <- stl(ts_data, s.window = "periodic")
    
    dframe <- data.frame(
      Date = df$Date,
      Trend = decomposed$time.series[, "trend"],
      Seasonal = decomposed$time.series[, "seasonal"],
      Remainder = decomposed$time.series[, "remainder"]
    )
    
    plot_ly(dframe, x = ~Date) %>%
      add_lines(y = ~Trend, name = "Trend", line = list(color = "#45b7d1", width = 3)) %>%
      add_lines(y = ~Seasonal, name = "Seasonal", line = list(color = "#ff6b6b", width = 2)) %>%
      add_lines(y = ~Remainder, name = "Residual", line = list(color = "#4ecdc4", width = 2)) %>%
      layout(
        title = list(text = "Time Series Decomposition", font = list(color = "white")),
        yaxis = list(title = "Revenue", color = "white", tickfont = list(color = "white"), titlefont = list(color = "white")),
        xaxis = list(color = "white", tickfont = list(color = "white"), titlefont = list(color = "white")),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        font = list(color = "white"),
        legend = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced return rate boxplot
  output$enhanced_boxplot <- renderPlotly({
    df <- csv_data_cleaned() %>%
      filter(!is.na(return_rate), !is.na(category)) %>%
      group_by(category) %>%
      filter(n() > 10) %>% # Ensure enough data points per category
      ungroup()
    
    p <- ggplot(df, aes(x = category, y = return_rate, fill = category)) +
      geom_boxplot(outlier.color = "#ff6b6b", outlier.shape = 16, alpha = 0.8) +
      scale_fill_viridis_d(option = "turbo") +
      labs(
        title = "Return Rate Distribution by Product Category",
        subtitle = "Enhanced visualization with modern styling",
        x = "Category", y = "Return Rate (%)"
      ) +
      custom_theme() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none"
      )
    
    ggplotly(p) %>%
      layout(
        margin = list(b = 100),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        title = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced bubble chart
  output$enhanced_bubble <- renderPlotly({
    df <- db_data_raw() %>% # Using database data for this plot
      group_by(product_name, category) %>%
      summarise(units = sum(units_sold), revenue = sum(revenue), .groups = "drop")
    
    plot_ly(
      df,
      x = ~units, y = ~revenue, type = 'scatter', mode = 'markers',
      size = ~revenue, color = ~category, colors = viridis::viridis(length(unique(df$category))),
      text = ~paste("Product:", product_name,
                    "<br>Category:", category,
                    "<br>Revenue:", scales::dollar(revenue),
                    "<br>Units:", scales::comma(units)),
      hoverinfo = "text",
      marker = list(opacity = 0.8, line = list(color = "white", width = 1))
    ) %>%
      layout(
        title = list(text = "Units vs Revenue by Product", font = list(color = "white")),
        xaxis = list(title = "Units Sold", color = "white", tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(title = "Revenue ($)", color = "white", tickfont = list(color = "white"), titlefont = list(color = "white")),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        font = list(color = "white"),
        legend = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced treemap
  output$enhanced_treemap <- renderPlotly({
    df <- db_data_raw() %>% # Using database data for this plot
      group_by(category, product_name) %>%
      summarise(revenue = sum(revenue), .groups = "drop")
    
    plot_ly(
      type = "treemap",
      labels = df$product_name,
      parents = df$category,
      values = df$revenue,
      textinfo = "label+value+percent entry",
      hovertemplate = "<b>%{label}</b><br>Revenue: $%{value:,.0f}<br>Share: %{percentEntry}<extra></extra>",
      marker = list(colorscale = "Viridis")
    ) %>%
      layout(
        title = list(text = "Category → Product Revenue Treemap", font = list(color = "white")),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        font = list(color = "white")
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced bar chart
  output$enhanced_bar_chart <- renderPlotly({
    df <- db_data_raw() %>% # Using database data for this plot
      group_by(category) %>%
      summarise(total_revenue = sum(revenue), .groups = "drop")
    
    p <- ggplot(df, aes(x = reorder(category, -total_revenue), y = total_revenue, fill = category)) +
      geom_bar(stat = "identity", alpha = 0.9) +
      scale_fill_viridis_d(option = "plasma") +
      scale_y_continuous(labels = dollar_format()) +
      labs(
        title = "Total Revenue by Category",
        subtitle = "Enhanced visualization with modern styling",
        x = "Category", y = "Total Revenue"
      ) +
      custom_theme() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none"
      )
    
    ggplotly(p) %>%
      layout(
        margin = list(b = 100),
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        title = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Top performers (using db data)
  output$top_performers <- renderText({
    df <- db_data_raw()
    top_products <- df %>%
      group_by(product_name) %>%
      summarise(total_revenue = sum(revenue, na.rm = TRUE)) %>%
      arrange(desc(total_revenue)) %>%
      head(3)
    
    paste("Top 3 Products by Revenue:\n",
          paste(top_products$product_name, scales::dollar(top_products$total_revenue), collapse = "\n"),
          sep = "")
  })
  
  # Supply KPIs (dummy data for now)
  output$supply_kpis <- renderText({
    # These are illustrative KPIs and would ideally come from more complex logic
    avg_delivery_time <- round(mean(rnorm(100, 5, 1)), 1) # Dummy average delivery time
    on_time_delivery_rate <- round(mean(rbinom(100, 1, 0.92)) * 100, 1) # Dummy on-time rate
    inventory_turnover <- round(mean(rnorm(100, 6, 0.5)), 1) # Dummy inventory turnover
    
    paste(
      sprintf("⏱️ Avg. Delivery Time: %.1f days", avg_delivery_time),
      sprintf("✅ On-Time Delivery: %.1f%%", on_time_delivery_rate),
      sprintf("🔄 Inventory Turnover: %.1f times", inventory_turnover),
      sep = "\n"
    )
  })
  
  # Enhanced inventory bar - using DB data, assuming 'inventory' relates to monthly revenue
  output$enhanced_inventory_bar <- renderPlotly({
    df <- db_data_raw() %>%
      mutate(month = floor_date(Date, "month")) %>%
      group_by(month, category) %>%
      summarise(total_revenue = sum(revenue), .groups = "drop")
    
    p <- ggplot(df, aes(x = month, y = total_revenue, fill = category)) +
      geom_bar(stat = "identity", alpha = 0.9) +
      scale_fill_viridis_d(option = "turbo") +
      scale_y_continuous(labels = dollar_format()) +
      labs(
        title = "Monthly Revenue by Category",
        subtitle = "Enhanced supply chain visualization",
        x = "Month", y = "Revenue"
      ) +
      custom_theme()
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        title = list(font = list(color = "white")),
        legend = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced lead time - using DB data for more realistic simulation
  output$enhanced_lead_time <- renderPlotly({
    # Simulate lead times based on sales dates
    orders <- db_data_raw() %>%
      filter(!is.na(Date)) %>%
      mutate(
        # Simulate order_date to be before delivery (sales date)
        order_date = Date - sample(1:14, n(), replace = TRUE),
        lead_time = as.numeric(Date - order_date),
        supplier = sample(c("Supplier A", "Supplier B", "Supplier C"), n(), replace = TRUE, prob = c(0.4, 0.3, 0.3))
      )
    
    lead_df <- orders %>%
      group_by(supplier, week = floor_date(order_date, "week")) %>%
      summarise(avg_lead = mean(lead_time), .groups = "drop")
    
    p <- ggplot(lead_df, aes(x = week, y = avg_lead, color = supplier)) +
      geom_line(size = 1.5, alpha = 0.8) +
      geom_point(size = 2, alpha = 0.7) +
      scale_color_viridis_d(option = "plasma") +
      labs(
        title = "Weekly Average Lead Time by Supplier",
        subtitle = "Enhanced trend analysis with modern styling",
        x = "Week", y = "Lead Time (days)"
      ) +
      custom_theme()
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        title = list(font = list(color = "white")),
        legend = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced fulfillment gauge - remains a dummy
  output$enhanced_fulfillment_gauge <- renderPlotly({
    set.seed(123)
    fulfilled_orders <- sample(800:950, 1)
    total_orders <- 1000
    rate <- fulfilled_orders / total_orders * 100
    
    plot_ly(
      domain = list(x = c(0, 1), y = c(0, 1)),
      value = rate,
      title = list(text = "Fulfillment Rate", font = list(color = "white", size = 20)),
      type = "indicator",
      mode = "gauge+number",
      gauge = list(
        axis = list(range = list(NULL, 100), tickcolor = "white", tickfont = list(color = "white")),
        bar = list(color = "#45b7d1"),
        steps = list(
          list(range = c(0, 60), color = "#ff6b6b"),
          list(range = c(60, 85), color = "#ffd93d"),
          list(range = c(85, 100), color = "#6bcf7f")
        ),
        threshold = list(
          line = list(color = "white", width = 4),
          thickness = 0.75,
          value = 90
        )
      )
    ) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        font = list(color = "white")
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Advanced regression analysis
  output$advanced_regression <- renderPlotly({
    df_filtered <- csv_data_cleaned() %>%
      filter(category == input$regression_category) # Filter by selected category
    req(nrow(df_filtered) > 1)
    req(input$target_variable)
    
    target_sym <- rlang::sym(input$target_variable)
    
    p <- ggplot(df_filtered, aes(x = units_sold, y = !!target_sym)) + # No color by category here for simpler regression
      geom_point(alpha = 0.6, size = 2, color = "#45b7d1")
    
    if (input$model_type == "linear") {
      p <- p + geom_smooth(method = "lm", se = TRUE, alpha = 0.3, size = 1.2, color = "#ff6b6b")
    } else if (input$model_type == "poly") {
      req(input$poly_degree)
      p <- p + geom_smooth(method = "lm", formula = y ~ poly(x, input$poly_degree),
                           se = TRUE, alpha = 0.3, size = 1.2, color = "#ff6b6b")
    }
    
    p <- p +
      scale_x_continuous(labels = scales::comma_format()) +
      scale_y_continuous(labels = scales::comma_format()) +
      labs(
        title = paste("Advanced Regression Analysis -", stringr::str_to_title(input$model_type)),
        subtitle = paste("Target:", stringr::str_to_title(gsub("_", " ", input$target_variable)),
                         "for category:", input$regression_category),
        x = "Units Sold",
        y = stringr::str_to_title(gsub("_", " ", input$target_variable))
      ) +
      custom_theme() # Use custom_theme here
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        title = list(font = list(color = "white")),
        legend = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Model summary for advanced regression
  output$model_summary <- renderText({
    df_filtered <- csv_data_cleaned() %>%
      filter(category == input$regression_category)
    req(input$target_variable, input$model_type)
    
    target_sym <- rlang::sym(input$target_variable)
    df_filtered <- df_filtered %>%
      filter(!is.na(!!target_sym)) %>%
      mutate(!!target_sym := as.numeric(!!target_sym))
    
    req(nrow(df_filtered) > 1)
    
    # Fit model
    if (input$model_type == "linear") {
      model <- lm(as.formula(paste(input$target_variable, "~ units_sold")), data = df_filtered)
    } else if (input$model_type == "poly") {
      model <- lm(as.formula(paste(input$target_variable, "~ poly(units_sold,", input$poly_degree, ")")), data = df_filtered)
    }
    
    r_squared <- summary(model)$r.squared
    adj_r_squared <- summary(model)$adj.r.squared
    rmse <- sqrt(mean(residuals(model)^2))
    
    paste(
      sprintf("📊 R²: %.4f", r_squared),
      sprintf("📈 Adjusted R²: %.4f", adj_r_squared),
      sprintf("📏 RMSE: %.2f", rmse),
      sprintf("🎯 Model Type: %s", stringr::str_to_title(input$model_type)),
      sprintf("📋 Observations Used: %d", nrow(df_filtered)),
      sep = "\n"
    )
  })
  
  # Enhanced residual plot (for regression)
  output$enhanced_residual_plot <- renderPlotly({
    df_filtered <- csv_data_cleaned() %>%
      filter(category == input$regression_category)
    req(input$target_variable, input$model_type)
    
    target_sym <- rlang::sym(input$target_variable)
    df_filtered <- df_filtered %>%
      filter(!is.na(!!target_sym)) %>%
      mutate(!!target_sym := as.numeric(!!target_sym))
    
    req(nrow(df_filtered) > 1)
    
    if (input$model_type == "linear") {
      model <- lm(as.formula(paste(input$target_variable, "~ units_sold")), data = df_filtered)
    } else if (input$model_type == "poly") {
      model <- lm(as.formula(paste(input$target_variable, "~ poly(units_sold,", input$poly_degree, ")")), data = df_filtered)
    }
    
    residuals_df <- data.frame(
      Fitted = predict(model),
      Residuals = residuals(model)
    )
    
    p <- ggplot(residuals_df, aes(x = Fitted, y = Residuals)) +
      geom_point(alpha = 0.6, color = "#ff6b6b") +
      geom_hline(yintercept = 0, linetype = "dashed", color = "white", size = 1) +
      labs(
        title = "Residuals vs Fitted Values",
        subtitle = "Checking for patterns in errors",
        x = "Fitted Values",
        y = "Residuals"
      ) +
      custom_theme()
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        title = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced correlation matrix
  output$enhanced_correlation <- renderPlotly({
    df_corr <- csv_data_cleaned() %>%
      select(revenue, units_sold, units_returned, return_rate) %>%
      na.omit()
    
    if (ncol(df_corr) < 2) {
      return(plotly_empty() %>% layout(title = "Not enough numeric data for correlation matrix"))
    }
    
    corr_matrix <- cor(df_corr, method = input$corr_method)
    melted_corr <- melt(corr_matrix, varnames = c("X", "Y"))
    
    p <- ggplot(melted_corr, aes(X, Y, fill = value)) +
      geom_tile(color = "white") +
      scale_fill_viridis(option = "magma", direction = -1) +
      geom_text(aes(label = round(value, 2)), color = "white", size = 4) +
      labs(
        title = paste("Correlation Matrix (Method: ", stringr::str_to_title(input$corr_method), ")", sep = ""),
        subtitle = "Identify relationships between key metrics",
        x = "", y = ""
      ) +
      custom_theme() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right",
        legend.title = element_text(color = "white"),
        legend.text = element_text(color = "white")
      )
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white")),
        title = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Enhanced scatter matrix (using base R plot for now as `plot_ly` doesn't have a direct scatter matrix function)
  output$enhanced_scatter_matrix <- renderPlot({
    df_scatter <- csv_data_cleaned() %>%
      select(revenue, units_sold, units_returned, return_rate) %>%
      na.omit()
    
    if (ncol(df_scatter) < 2) {
      return(NULL) # Return NULL if not enough columns
    }
    
    # Set graphical parameters for dark theme
    par(bg = "#222", col.main = "white", col.lab = "white", col.axis = "white", fg = "#444", mar = c(5.1, 4.1, 4.1, 2.1))
    palette(viridis(ncol(df_scatter))) # Set a color palette
    
    plot(df_scatter,
         main = "Scatterplot Matrix",
         col = 1:ncol(df_scatter), # Assign different color to each variable if needed
         pch = 16, # Solid circles
         cex = 0.8, # Character expansion for points
         labels = colnames(df_scatter),
         cex.axis = 1.2, # Size of axis labels
         cex.lab = 1.2,  # Size of plot labels
         cex.main = 1.5, # Size of main title
         col.axis = "white", # Axis text color
         col.lab = "white",  # Axis label color
         col.main = "white" # Main title color
    )
    # Reset palette to default
    palette("default")
  })
  
  
  # Enhanced Revenue vs Returned (Scatter Plot)
  output$enhanced_revenue_vs_returned <- renderPlotly({
    df <- csv_data_cleaned() %>%
      filter(!is.na(revenue) & !is.na(units_returned))
    
    p <- ggplot(df, aes(x = revenue, y = units_returned, color = category)) +
      geom_point(alpha = 0.6, size = 2) +
      geom_smooth(method = "lm", se = FALSE, color = "white", linetype = "dashed") + # Add a linear trend
      scale_color_viridis_d(option = "magma") +
      scale_x_continuous(labels = dollar_format()) +
      labs(
        title = "Revenue vs. Units Returned by Category",
        subtitle = "Understanding the relationship between sales and returns",
        x = "Revenue",
        y = "Units Returned"
      ) +
      custom_theme()
    
    ggplotly(p) %>%
      layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
        title = list(font = list(color = "white")),
        legend = list(font = list(color = "white"))
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Correlation insights (dummy for now)
  output$correlation_insights <- renderText({
    df_corr <- csv_data_cleaned() %>%
      select(revenue, units_sold, units_returned, return_rate) %>%
      na.omit()
    
    if (ncol(df_corr) < 2) {
      return("Not enough data for correlation insights.")
    }
    
    corr_matrix <- cor(df_corr, method = input$corr_method)
    highest_corr <- which(abs(corr_matrix) == max(abs(corr_matrix[upper.tri(corr_matrix, diag = FALSE)])), arr.ind = TRUE)
    
    if (length(highest_corr) > 0) {
      var1 <- rownames(corr_matrix)[highest_corr[1, 1]]
      var2 <- colnames(corr_matrix)[highest_corr[1, 2]]
      corr_val <- corr_matrix[highest_corr[1, 1], highest_corr[1, 2]]
      insight <- sprintf("Strongest correlation between %s and %s: %.2f", var1, var2, corr_val)
    } else {
      insight <- "No significant correlations found."
    }
    paste("Key Correlation Insights:\n", insight)
  })
  
  
 
    
  # Reactive data for each platform
  iherb_data <- reactive({
    req(input$iherb_date_range)
    csv_data_cleaned() %>%
      filter(platform_name == "iHerb",
             Date >= input$iherb_date_range[1],
             Date <= input$iherb_date_range[2])
  })
  
  amazon_data <- reactive({
    req(input$amazon_date_range)
    csv_data_cleaned() %>%
      filter(platform_name == "Amazon",
             Date >= input$amazon_date_range[1],
             Date <= input$amazon_date_range[2])
  })
  
  walmart_data <- reactive({
    req(input$walmart_date_range)
    csv_data_cleaned() %>%
      filter(platform_name == "Walmart",
             Date >= input$walmart_date_range[1],
             Date <= input$walmart_date_range[2])
  })
  
  # =============================================================================
  # iHERB OUTPUTS
  # =============================================================================
  
  # iHerb Summary
  output$iherb_summary <- renderText({
    df <- iherb_data()
    total_revenue <- sum(df$revenue, na.rm = TRUE)
    total_units <- sum(df$units_sold, na.rm = TRUE)
    avg_return_rate <- mean(df$return_rate, na.rm = TRUE)
    
    paste(
      sprintf("💰 Total Revenue: $%s", format(total_revenue, big.mark = ",", nsmall = 0)),
      sprintf("📦 Total Units: %s", format(total_units, big.mark = ",")),
      sprintf("↩️ Avg Return Rate: %.1f%%", avg_return_rate),
      sprintf("📊 Records: %d", nrow(df)),
      sep = "\n"
    )
  })
  
  # iHerb Revenue Over Time
  output$iherb_revenue_time <- renderPlotly({
    df <- iherb_data() %>%
      mutate(week = floor_date(Date, "week")) %>%
      group_by(week) %>%
      summarise(total_revenue = sum(revenue, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df, aes(x = week, y = total_revenue)) +
      geom_line(color = "#45b7d1", size = 1.2) +
      geom_area(alpha = 0.3, fill = "#45b7d1") +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "iHerb: Total Revenue Over Time", x = "Week", y = "Revenue") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  # iHerb Units Sold by Product
  # iHerb Revenue and Sales - Second Graph (Units Bar)
  output$iherb_units_bar <- renderPlotly({
    df <- csv_data_cleaned() %>%
      filter(platform_name == "iHerb") %>%
      group_by(Product.Name) %>%
      summarise(total_units = sum(units_sold, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_units)) %>%
      head(15)
    
    validate(need(nrow(df) > 0, "No iHerb data available"))
    
    p <- ggplot(df, aes(x = reorder(Product.Name, total_units), y = total_units)) +
      geom_col(fill = "#45b7d1", alpha = 0.8) +
      coord_flip() +
      labs(title = "iHerb: Top 15 Products by Units Sold", 
           x = "", y = "Units Sold") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', 
             paper_bgcolor = 'rgba(0,0,0,0)',
             margin = list(l = 150))
  })
  
  # iHerb Return Rate by Product
  output$iherb_return_rate <- renderPlotly({
    df <- iherb_data() %>%
      filter(!is.na(return_rate)) %>%
      group_by(Product.Name) %>%
      filter(n() > 5) %>%
      ungroup()
    
    p <- ggplot(df, aes(x = reorder(Product.Name, return_rate, median), y = return_rate)) +
      geom_boxplot(fill = "#4ecdc4", alpha = 0.7) +
      coord_flip() +
      labs(title = "iHerb: Return Rate by Product", x = "Product", y = "Return Rate (%)") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  # iHerb Average Price per Unit Over Time
  output$iherb_avg_price <- renderPlotly({
    df <- iherb_data() %>%
      mutate(price_per_unit = revenue / units_sold,
             month = floor_date(Date, "month")) %>%
      filter(!is.na(price_per_unit), price_per_unit > 0) %>%
      group_by(month) %>%
      summarise(avg_price = mean(price_per_unit, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df, aes(x = month, y = avg_price)) +
      geom_line(color = "#6bcf7f", size = 1.2) +
      geom_point(color = "#6bcf7f", size = 2) +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "iHerb: Average Price per Unit Over Time", x = "Month", y = "Avg Price per Unit") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  # iHerb Top 5 Products by Revenue
  output$iherb_top_products <- renderPlotly({
    df <- iherb_data() %>%
      group_by(Product.Name) %>%
      summarise(total_revenue = sum(revenue, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_revenue)) %>%
      head(5)
    
    plot_ly(df, labels = ~Product.Name, values = ~total_revenue, type = 'pie',
            textinfo = 'label+percent', textposition = 'inside',
            marker = list(colors = viridis(5), line = list(color = '#FFFFFF', width = 2))) %>%
      layout(title = list(text = "iHerb: Top 5 Products by Revenue", font = list(color = "white")),
             plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             font = list(color = "white")) %>%
      config(displayModeBar = FALSE)
  })
  
  # iHerb Geographic Sales Distribution
  output$iherb_geo_sales <- renderPlotly({
    df <- iherb_data() %>%
      group_by(category) %>%
      summarise(total_sales = sum(revenue, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_sales))
    
    p <- ggplot(df, aes(x = reorder(category, total_sales), y = total_sales)) +
      geom_col(fill = "#ffd93d", alpha = 0.8) +
      coord_flip() +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "iHerb: Sales by Category", x = "Category", y = "Total Sales") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  # =============================================================================
  # AMAZON OUTPUTS (Similar structure to iHerb)
  # =============================================================================
  
  output$amazon_summary <- renderText({
    df <- amazon_data()
    total_revenue <- sum(df$revenue, na.rm = TRUE)
    total_units <- sum(df$units_sold, na.rm = TRUE)
    avg_return_rate <- mean(df$return_rate, na.rm = TRUE)
    
    paste(
      sprintf("💰 Total Revenue: $%s", format(total_revenue, big.mark = ",", nsmall = 0)),
      sprintf("📦 Total Units: %s", format(total_units, big.mark = ",")),
      sprintf("↩️ Avg Return Rate: %.1f%%", avg_return_rate),
      sprintf("📊 Records: %d", nrow(df)),
      sep = "\n"
    )
  })
  
  output$amazon_revenue_time <- renderPlotly({
    df <- amazon_data() %>%
      mutate(week = floor_date(Date, "week")) %>%
      group_by(week) %>%
      summarise(total_revenue = sum(revenue, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df, aes(x = week, y = total_revenue)) +
      geom_line(color = "#ff9500", size = 1.2) +
      geom_area(alpha = 0.3, fill = "#ff9500") +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Amazon: Total Revenue Over Time", x = "Week", y = "Revenue") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$amazon_units_bar <- renderPlotly({
    df <- amazon_data() %>%
      group_by(Product.Name) %>%
      summarise(total_units = sum(units_sold, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_units)) %>%
      head(15)
    
    p <- ggplot(df, aes(x = reorder(Product.Name, total_units), y = total_units)) +
      geom_col(fill = "#ff6b6b", alpha = 0.8) +
      coord_flip() +
      labs(title = "Amazon: Top 15 Products by Units Sold", x = "Product", y = "Units Sold") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$amazon_return_rate <- renderPlotly({
    df <- amazon_data() %>%
      filter(!is.na(return_rate)) %>%
      group_by(Product.Name) %>%
      filter(n() > 5) %>%
      ungroup()
    
    p <- ggplot(df, aes(x = reorder(Product.Name, return_rate, median), y = return_rate)) +
      geom_boxplot(fill = "#4ecdc4", alpha = 0.7) +
      coord_flip() +
      labs(title = "Amazon: Return Rate by Product", x = "Product", y = "Return Rate (%)") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$amazon_avg_price <- renderPlotly({
    df <- amazon_data() %>%
      mutate(price_per_unit = revenue / units_sold,
             month = floor_date(Date, "month")) %>%
      filter(!is.na(price_per_unit), price_per_unit > 0) %>%
      group_by(month) %>%
      summarise(avg_price = mean(price_per_unit, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df, aes(x = month, y = avg_price)) +
      geom_line(color = "#6bcf7f", size = 1.2) +
      geom_point(color = "#6bcf7f", size = 2) +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Amazon: Average Price per Unit Over Time", x = "Month", y = "Avg Price per Unit") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$amazon_top_products <- renderPlotly({
    df <- amazon_data() %>%
      group_by(Product.Name) %>%
      summarise(total_revenue = sum(revenue, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_revenue)) %>%
      head(5)
    
    plot_ly(df, labels = ~Product.Name, values = ~total_revenue, type = 'pie',
            textinfo = 'label+percent', textposition = 'inside',
            marker = list(colors = viridis(5), line = list(color = '#FFFFFF', width = 2))) %>%
      layout(title = list(text = "Amazon: Top 5 Products by Revenue", font = list(color = "white")),
             plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             font = list(color = "white")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$amazon_geo_sales <- renderPlotly({
    df <- amazon_data() %>%
      group_by(category) %>%
      summarise(total_sales = sum(revenue, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_sales))
    
    p <- ggplot(df, aes(x = reorder(category, total_sales), y = total_sales)) +
      geom_col(fill = "#ffd93d", alpha = 0.8) +
      coord_flip() +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Amazon: Sales by Category", x = "Category", y = "Total Sales") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  # =============================================================================
  # WALMART OUTPUTS (Similar structure)
  # =============================================================================
  
  output$walmart_summary <- renderText({
    df <- walmart_data()
    total_revenue <- sum(df$revenue, na.rm = TRUE)
    total_units <- sum(df$units_sold, na.rm = TRUE)
    avg_return_rate <- mean(df$return_rate, na.rm = TRUE)
    
    paste(
      sprintf("💰 Total Revenue: $%s", format(total_revenue, big.mark = ",", nsmall = 0)),
      sprintf("📦 Total Units: %s", format(total_units, big.mark = ",")),
      sprintf("↩️ Avg Return Rate: %.1f%%", avg_return_rate),
      sprintf("📊 Records: %d", nrow(df)),
      sep = "\n"
    )
  })
  
  output$walmart_revenue_time <- renderPlotly({
    df <- walmart_data() %>%
      mutate(week = floor_date(Date, "week")) %>%
      group_by(week) %>%
      summarise(total_revenue = sum(revenue, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df, aes(x = week, y = total_revenue)) +
      geom_line(color = "#0071ce", size = 1.2) +
      geom_area(alpha = 0.3, fill = "#0071ce") +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Walmart: Total Revenue Over Time", x = "Week", y = "Revenue") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$walmart_units_bar <- renderPlotly({
    df <- walmart_data() %>%
      group_by(Product.Name) %>%
      summarise(total_units = sum(units_sold, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_units)) %>%
      head(15)
    
    p <- ggplot(df, aes(x = reorder(Product.Name, total_units), y = total_units)) +
      geom_col(fill = "#ff6b6b", alpha = 0.8) +
      coord_flip() +
      labs(title = "Walmart: Top 15 Products by Units Sold", x = "Product", y = "Units Sold") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$walmart_return_rate <- renderPlotly({
    df <- walmart_data() %>%
      filter(!is.na(return_rate)) %>%
      group_by(Product.Name) %>%
      filter(n() > 5) %>%
      ungroup()
    
    p <- ggplot(df, aes(x = reorder(Product.Name, return_rate, median), y = return_rate)) +
      geom_boxplot(fill = "#4ecdc4", alpha = 0.7) +
      coord_flip() +
      labs(title = "Walmart: Return Rate by Product", x = "Product", y = "Return Rate (%)") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$walmart_avg_price <- renderPlotly({
    df <- walmart_data() %>%
      mutate(price_per_unit = revenue / units_sold,
             month = floor_date(Date, "month")) %>%
      filter(!is.na(price_per_unit), price_per_unit > 0) %>%
      group_by(month) %>%
      summarise(avg_price = mean(price_per_unit, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(df, aes(x = month, y = avg_price)) +
      geom_line(color = "#6bcf7f", size = 1.2) +
      geom_point(color = "#6bcf7f", size = 2) +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Walmart: Average Price per Unit Over Time", x = "Month", y = "Avg Price per Unit") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  output$walmart_top_products <- renderPlotly({
    # Revenue Data
    revenue_df <- walmart_data() %>%
      group_by(Product.Name) %>%
      summarise(total_revenue = sum(revenue, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_revenue)) %>%
      head(5)
    
    # Units Data
    units_df <- walmart_data() %>%
      group_by(Product.Name) %>%
      summarise(total_units = sum(units_sold, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_units)) %>%
      head(5)
    
    # Create subplots
    p1 <- plot_ly(revenue_df, labels = ~Product.Name, values = ~total_revenue, type = 'pie',
                  name = "Revenue", textinfo = 'label+percent', 
                  marker = list(colors = viridis(5))) %>%
      layout(title = "Top 5 by Revenue")
    
    p2 <- plot_ly(units_df, labels = ~Product.Name, values = ~total_units, type = 'pie',
                  name = "Units", textinfo = 'label+percent', 
                  marker = list(colors = viridis(5))) %>%
      layout(title = "Top 5 by Units Sold")
    
    # Combine plots
    subplot(p1, p2, titleX = TRUE, margin = 0.05) %>%
      layout(title = list(text = "Walmart: Top Performing Products", 
                          font = list(color = "white")),
             showlegend = FALSE,
             plot_bgcolor = 'rgba(0,0,0,0)', 
             paper_bgcolor = 'rgba(0,0,0,0)')
  })
  
  output$walmart_geo_sales <- renderPlotly({
    df <- walmart_data() %>%
      group_by(category) %>%
      summarise(total_sales = sum(revenue, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total_sales))
    
    p <- ggplot(df, aes(x = reorder(category, total_sales), y = total_sales)) +
      geom_col(fill = "#ffd93d", alpha = 0.8) +
      coord_flip() +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Walmart: Sales by Category", x = "Category", y = "Total Sales") +
      custom_theme()
    
    ggplotly(p) %>%
      layout(plot_bgcolor = 'rgba(0,0,0,0)', paper_bgcolor = 'rgba(0,0,0,0)',
             xaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             yaxis = list(tickfont = list(color = "white"), titlefont = list(color = "white")),
             title = list(font = list(color = "white"))) %>%
      config(displayModeBar = FALSE)
  })
  
  # Cleanup database connection
  session$onSessionEnded(function() {
    dbDisconnect(con)
  })
}

shinyApp(ui, server)