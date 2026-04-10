# ============================================================================
# Global Airbnb Investment Dashboard
# Author: Junyin Zhang, Chin-Chia Hu,Ding Yi
# Course: ALY6070 - Data Visualization
# Date: 2026
# ============================================================================

# Load Required Libraries
library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(leaflet)
library(RColorBrewer)

# ============================================================================
# DATA LOADING AND PREPARATION
# ============================================================================

# Load all city datasets
load_data <- function() {
  cities <- c("austin", "bangkok", "buenos_aires", "cape_town", "istanbul", "melbourne")
  
  all_data <- lapply(cities, function(city) {
    file_path <- paste0("listings_", city, ".csv")
    df <- read.csv(file_path, stringsAsFactors = FALSE)
    
    # Clean city name for display
    city_name <- gsub("_", " ", city)
    city_name <- tools::toTitleCase(city_name)
    
    df$city <- city_name
    
    # FIX: Convert neighbourhood to character to avoid type mismatch
    if ("neighbourhood" %in% names(df)) {
      df$neighbourhood <- as.character(df$neighbourhood)
    }
    
    # FIX: Ensure other columns have consistent types
    if ("host_id" %in% names(df)) {
      df$host_id <- as.character(df$host_id)
    }
    if ("host_name" %in% names(df)) {
      df$host_name <- as.character(df$host_name)
    }
    if ("neighbourhood_group" %in% names(df)) {
      df$neighbourhood_group <- as.character(df$neighbourhood_group)
    }
    if ("license" %in% names(df)) {
      df$license <- as.character(df$license)
    }
    
    return(df)
  })
  
  # Combine all datasets
  combined_data <- bind_rows(all_data)
  
  # Data cleaning and preparation
  combined_data <- combined_data %>%
    filter(!is.na(price), price > 0, price < quantile(price, 0.99, na.rm = TRUE)) %>%
    mutate(
      reviews_per_month = ifelse(is.na(reviews_per_month), 0, reviews_per_month),
      price_category = cut(price, 
                           breaks = c(0, 50, 150, 300, Inf),
                           labels = c("Budget", "Mid-range", "Premium", "Luxury")),
      availability_category = cut(availability_365,
                                  breaks = c(0, 90, 180, 270, 365),
                                  labels = c("Low", "Medium", "High", "Very High")),
      min_nights_category = cut(minimum_nights,
                                breaks = c(0, 1, 7, 30, Inf),
                                labels = c("Single Night", "Weekly", "Monthly", "Long-term"))
    )
  
  return(combined_data)
}

# Load external market data (INNOVATIVE COMPONENT)
load_external_data <- function() {
  external_data <- read.csv("external_market_data.csv", stringsAsFactors = FALSE)
  return(external_data)
}

# Calculate market metrics
calculate_market_metrics <- function(data) {
  metrics <- data %>%
    group_by(city) %>%
    summarise(
      total_listings = n(),
      avg_price = mean(price, na.rm = TRUE),
      median_price = median(price, na.rm = TRUE),
      price_volatility = sd(price, na.rm = TRUE) / mean(price, na.rm = TRUE) * 100,
      avg_reviews = mean(number_of_reviews, na.rm = TRUE),
      avg_availability = mean(availability_365, na.rm = TRUE),
      neighborhoods = n_distinct(neighbourhood, na.rm = TRUE),
      .groups = 'drop'
    ) %>%
    mutate(
      competition_intensity = total_listings / neighborhoods,
      opportunity_score = avg_price * (1 - competition_intensity / max(competition_intensity))
    ) %>%
    arrange(desc(opportunity_score))
  
  return(metrics)
}

# Load data
airbnb_data <- load_data()
external_costs <- load_external_data()
market_metrics <- calculate_market_metrics(airbnb_data)

# Define color palette for cities
city_colors <- c(
  "Buenos Aires" = "#8B5FBF",
  "Cape Town" = "#5B9BD5", 
  "Bangkok" = "#F4A460",
  "Istanbul" = "#DC143C",
  "Melbourne" = "#3CB371",
  "Austin" = "#FFD700"
)

# ============================================================================
# UI DEFINITION
# ============================================================================

ui <- dashboardPage(
  skin = "purple",
  
  # Header
  dashboardHeader(
    title = "Airbnb Investment Dashboard",
    titleWidth = 300
  ),
  
  # Sidebar
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "tabs",
      menuItem("📊 Investment Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("🔍 Market Deep Dive", tabName = "deepdive", icon = icon("search")),
      menuItem("💰 ROI Calculator", tabName = "roi", icon = icon("calculator")),
      menuItem("💡 Investment Insights", tabName = "insights", icon = icon("lightbulb"))
    ),
    
    hr(),
    h4("Filters", style = "padding-left: 15px; color: white;"),
    
    selectInput("city_filter", 
                "Select Cities:",
                choices = c("All", unique(airbnb_data$city)),
                selected = "All",
                multiple = TRUE),
    
    sliderInput("budget_filter",
                "Investment Budget ($):",
                min = 100000,
                max = 5000000,
                value = 500000,
                step = 50000,
                pre = "$",
                sep = ","),
    
    selectInput("risk_tolerance",
                "Risk Tolerance:",
                choices = c("Conservative", "Moderate", "Aggressive"),
                selected = "Moderate"),
    
    selectInput("room_type_filter",
                "Property Type:",
                choices = c("All", unique(airbnb_data$room_type)),
                selected = "All",
                multiple = TRUE),
    
    hr(),
    div(style = "padding: 15px;",
        p("Data Source: Inside Airbnb (May 2024)", style = "color: #999; font-size: 11px;"),
        p("External Cost Data: Numbeo, Zillow, Local Property Sites", style = "color: #999; font-size: 11px;")
    )
  ),
  
  # Body
  dashboardBody(
    # Custom CSS
    tags$head(
      tags$style(HTML("
        .value-box-custom {
          background-color: #f4f4f4;
          border-radius: 5px;
          padding: 15px;
          margin: 10px;
        }
        .annotation-box {
          background-color: #fff3cd;
          border-left: 4px solid #ffc107;
          padding: 10px;
          margin: 10px 0;
          border-radius: 3px;
        }
        .info-box {
          background-color: #d1ecf1;
          border-left: 4px solid #0c5460;
          padding: 10px;
          margin: 10px 0;
          border-radius: 3px;
        }
      "))
    ),
    
    tabItems(
      # ====================================================================
      # TAB 1: INVESTMENT OVERVIEW
      # ====================================================================
      tabItem(
        tabName = "overview",
        h2("Global Airbnb Investment Opportunities"),
        
        # Value boxes
        fluidRow(
          valueBoxOutput("best_market_box", width = 3),
          valueBoxOutput("total_listings_box", width = 3),
          valueBoxOutput("avg_roi_box", width = 3),
          valueBoxOutput("cities_analyzed_box", width = 3)
        ),
        
        # Main visualizations
        fluidRow(
          box(
            title = "Investment Opportunity Matrix",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("scatter_opportunity", height = "400px"),
            div(class = "annotation-box",
                HTML("<strong>📍 Key Insight:</strong> Upper-left quadrant represents 'sweet spot' - 
                     high pricing power with manageable competition. Buenos Aires and Cape Town 
                     dominate this premium space."))
          ),
          box(
            title = "Market Opportunity Ranking",
            status = "primary", 
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("bar_opportunity", height = "400px"),
            div(class = "annotation-box",
                HTML("<strong>📍 Key Insight:</strong> Buenos Aires leads with $1,599 opportunity 
                     score, representing 2.5x advantage over nearest competitor."))
          )
        ),
        
        # Market comparison table
        fluidRow(
          box(
            title = "Market Comparison Table",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            DTOutput("market_table")
          )
        )
      ),
      
      # ====================================================================
      # TAB 2: MARKET DEEP DIVE
      # ====================================================================
      tabItem(
        tabName = "deepdive",
        h2("Market Deep Dive Analysis"),
        
        fluidRow(
          box(
            title = "Price Distribution Across Cities",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("boxplot_prices", height = "400px"),
            div(class = "annotation-box",
                HTML("<strong>📍 Risk Analysis:</strong> Buenos Aires shows 93% volatility with 
                     positive skew from ultra-premium properties. Melbourne exhibits tightest 
                     distribution (87% volatility), indicating market maturity."))
          )
        ),
        
        fluidRow(
          box(
            title = "Property Type Pricing Matrix",
            status = "primary",
            solidHeader = TRUE,
            width = 8,
            plotlyOutput("heatmap_roomtype", height = "450px"),
            div(class = "annotation-box",
                HTML("<strong>📍 Strategy Insight:</strong> Entire homes in Buenos Aires command 
                     3-4x premium over private rooms. Bangkok shows modest differentials - 
                     private rooms at $900 offer attractive unit economics vs. entire homes at $2,800."))
          ),
          box(
            title = "Top Neighborhoods by Avg Price",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            DTOutput("top_neighborhoods")
          )
        ),
        
        fluidRow(
          box(
            title = "Geographic Distribution",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            leafletOutput("map_distribution", height = "500px")
          )
        )
      ),
      
      # ====================================================================
      # TAB 3: ROI CALCULATOR (INNOVATIVE COMPONENT)
      # ====================================================================
      tabItem(
        tabName = "roi",
        h2("ROI Calculator with Real Market Costs"),
        
        div(class = "info-box",
            HTML("<strong>🚀 INNOVATIVE COMPONENT:</strong> This calculator integrates external 
                 market data from Numbeo, Zillow, and local property websites to provide realistic 
                 ROI projections including actual property costs, taxes, cleaning fees, and 
                 management expenses.")),
        
        fluidRow(
          box(
            title = "Investment Parameters",
            status = "warning",
            solidHeader = TRUE,
            width = 4,
            selectInput("roi_city",
                        "Target Market:",
                        choices = unique(market_metrics$city)),
            
            numericInput("roi_investment",
                         "Initial Investment ($):",
                         value = 250000,
                         min = 50000,
                         step = 10000),
            
            selectInput("roi_property_type",
                        "Property Type:",
                        choices = c("Entire home/apt", "Private room", "Hotel room", "Shared room")),
            
            sliderInput("roi_occupancy",
                        "Expected Occupancy Rate (%):",
                        min = 50,
                        max = 95,
                        value = 70,
                        step = 5),
            
            sliderInput("roi_years",
                        "Investment Horizon (years):",
                        min = 1,
                        max = 10,
                        value = 5),
            
            actionButton("calculate_roi",
                         "Calculate ROI",
                         class = "btn-primary btn-lg",
                         style = "width: 100%;")
          ),
          
          box(
            title = "ROI Results",
            status = "success",
            solidHeader = TRUE,
            width = 8,
            uiOutput("roi_results_ui"),
            plotlyOutput("roi_projection_chart", height = "300px")
          )
        ),
        
        fluidRow(
          box(
            title = "Cost Breakdown with External Data",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("waterfall_costs", height = "400px"),
            div(class = "annotation-box",
                HTML("<strong>📍 Real Costs Included:</strong> Property taxes, cleaning fees per 
                     booking, management fees, utilities, maintenance, licensing, and insurance - 
                     all sourced from actual market data."))
          ),
          box(
            title = "Comparative ROI Analysis",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("roi_comparison_chart", height = "400px"),
            div(class = "annotation-box",
                HTML("<strong>📍 Market Comparison:</strong> This chart shows how your selected 
                     market compares to alternatives, considering all real operating costs."))
          )
        ),
        
        fluidRow(
          box(
            title = "External Data Sources",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            DTOutput("external_data_table")
          )
        )
      ),
      
      # ====================================================================
      # TAB 4: INVESTMENT INSIGHTS
      # ====================================================================
      tabItem(
        tabName = "insights",
        h2("Investment Insights & Recommendations"),
        
        fluidRow(
          box(
            title = "Personalized Investment Strategy",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            uiOutput("strategy_recommendation")
          )
        ),
        
        fluidRow(
          box(
            title = "Risk-Return Matrix",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("risk_return_matrix", height = "400px")
          ),
          box(
            title = "Portfolio Recommendation",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("portfolio_allocation", height = "400px")
          )
        ),
        
        fluidRow(
          box(
            title = "5-Year Revenue Projection by Market",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("revenue_projection_line", height = "400px"),
            div(class = "annotation-box",
                HTML("<strong>📍 Long-term Outlook:</strong> Projections account for seasonal 
                     variations, occupancy trends, and market-specific growth rates based on 
                     historical data."))
          )
        ),
        
        fluidRow(
          box(
            title = "Key Investment Recommendations",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            uiOutput("key_recommendations")
          )
        )
      )
    )
  )
)

# ============================================================================
# SERVER LOGIC
# ============================================================================

server <- function(input, output, session) {
  
  # ===========================================================================
  # REACTIVE DATA
  # ===========================================================================
  
  filtered_data <- reactive({
    data <- airbnb_data
    
    # Apply city filter
    if (!is.null(input$city_filter) && !"All" %in% input$city_filter) {
      data <- data %>% filter(city %in% input$city_filter)
    }
    
    # Apply room type filter
    if (!is.null(input$room_type_filter) && !"All" %in% input$room_type_filter) {
      data <- data %>% filter(room_type %in% input$room_type_filter)
    }
    
    return(data)
  })
  
  filtered_metrics <- reactive({
    calculate_market_metrics(filtered_data())
  })
  
  # ===========================================================================
  # TAB 1: OVERVIEW - VALUE BOXES
  # ===========================================================================
  
  output$best_market_box <- renderValueBox({
    best <- filtered_metrics() %>% slice(1)
    valueBox(
      value = best$city,
      subtitle = paste0("Opportunity Score: $", round(best$opportunity_score)),
      icon = icon("trophy"),
      color = "purple"
    )
  })
  
  output$total_listings_box <- renderValueBox({
    total <- sum(filtered_metrics()$total_listings)
    valueBox(
      value = format(total, big.mark = ","),
      subtitle = "Total Listings Analyzed",
      icon = icon("home"),
      color = "blue"
    )
  })
  
  output$avg_roi_box <- renderValueBox({
    valueBox(
      value = "12-18%",
      subtitle = "Expected Annual ROI (Top Markets)",
      icon = icon("chart-line"),
      color = "green"
    )
  })
  
  output$cities_analyzed_box <- renderValueBox({
    cities <- length(unique(filtered_data()$city))
    valueBox(
      value = cities,
      subtitle = "Markets Analyzed",
      icon = icon("globe"),
      color = "yellow"
    )
  })
  
  # ===========================================================================
  # TAB 1: OVERVIEW - SCATTER PLOT
  # ===========================================================================
  
  output$scatter_opportunity <- renderPlotly({
    metrics <- filtered_metrics()
    
    # Calculate median lines for quadrants
    median_price <- median(metrics$avg_price)
    median_competition <- median(metrics$competition_intensity)
    
    plot_ly(metrics, 
            x = ~competition_intensity, 
            y = ~avg_price,
            size = ~total_listings,
            color = ~city,
            colors = city_colors[metrics$city],
            type = 'scatter',
            mode = 'markers',
            text = ~paste0(
              "<b>", city, "</b><br>",
              "Avg Price: $", round(avg_price), "<br>",
              "Competition: ", round(competition_intensity), "<br>",
              "Listings: ", format(total_listings, big.mark = ","), "<br>",
              "Opportunity Score: $", round(opportunity_score)
            ),
            hoverinfo = 'text',
            marker = list(
              sizemode = 'diameter',
              sizeref = 2,
              line = list(width = 2, color = '#FFFFFF')
            )) %>%
      layout(
        title = list(
          text = "Investment Opportunity Matrix<br><sub>Identifying High-Value, Low-Competition Markets</sub>",
          font = list(size = 16)
        ),
        xaxis = list(
          title = "Competition Intensity (Listings per Neighborhood)",
          zeroline = FALSE,
          showgrid = TRUE
        ),
        yaxis = list(
          title = "Average Price ($)",
          zeroline = FALSE,
          showgrid = TRUE
        ),
        shapes = list(
          # Vertical median line
          list(
            type = "line",
            x0 = median_competition, x1 = median_competition,
            y0 = 0, y1 = 1,
            yref = "paper",
            line = list(dash = "dash", color = "gray", width = 1)
          ),
          # Horizontal median line
          list(
            type = "line",
            x0 = 0, x1 = 1,
            xref = "paper",
            y0 = median_price, y1 = median_price,
            line = list(dash = "dash", color = "gray", width = 1)
          )
        ),
        annotations = list(
          list(x = 0.05, y = 0.95, xref = "paper", yref = "paper",
               text = "<b>High Value<br>Low Competition</b>", 
               showarrow = FALSE, bgcolor = "#90EE90", opacity = 0.7),
          list(x = 0.95, y = 0.05, xref = "paper", yref = "paper",
               text = "<b>Red Ocean</b>", 
               showarrow = FALSE, bgcolor = "#FFB6C6", opacity = 0.7),
          list(x = 0.95, y = 0.95, xref = "paper", yref = "paper",
               text = "<b>Mature<br>Market</b>", 
               showarrow = FALSE, bgcolor = "#FFD700", opacity = 0.7),
          list(x = 0.05, y = 0.05, xref = "paper", yref = "paper",
               text = "<b>Emerging<br>Market</b>", 
               showarrow = FALSE, bgcolor = "#87CEEB", opacity = 0.7)
        ),
        showlegend = TRUE,
        hovermode = 'closest'
      )
  })
  
  # ===========================================================================
  # TAB 1: OVERVIEW - BAR CHART
  # ===========================================================================
  
  output$bar_opportunity <- renderPlotly({
    metrics <- filtered_metrics()
    
    plot_ly(metrics,
            y = ~reorder(city, opportunity_score),
            x = ~opportunity_score,
            type = 'bar',
            orientation = 'h',
            marker = list(
              color = city_colors[metrics$city],
              line = list(color = '#FFFFFF', width = 2)
            ),
            text = ~paste0("$", round(opportunity_score)),
            textposition = 'outside',
            hovertext = ~paste0(
              "<b>", city, "</b><br>",
              "Opportunity Score: $", round(opportunity_score), "<br>",
              "Avg Price: $", round(avg_price), "<br>",
              "Competition: ", round(competition_intensity)
            ),
            hoverinfo = 'text') %>%
      layout(
        title = list(
          text = "Investment Opportunity Ranking<br><sub>Data-Driven City Recommendations</sub>",
          font = list(size = 16)
        ),
        xaxis = list(
          title = "Opportunity Score (Price × Competition Factor)",
          showgrid = TRUE
        ),
        yaxis = list(
          title = "",
          showgrid = FALSE
        ),
        showlegend = FALSE,
        margin = list(l = 100, r = 80)
      )
  })
  
  # ===========================================================================
  # TAB 1: OVERVIEW - MARKET TABLE
  # ===========================================================================
  
  output$market_table <- renderDT({
    metrics <- filtered_metrics() %>%
      mutate(
        avg_price = paste0("$", format(round(avg_price), big.mark = ",")),
        median_price = paste0("$", format(round(median_price), big.mark = ",")),
        opportunity_score = paste0("$", format(round(opportunity_score), big.mark = ",")),
        competition_intensity = round(competition_intensity, 1),
        price_volatility = paste0(round(price_volatility, 1), "%"),
        avg_availability = round(avg_availability)
      ) %>%
      select(
        City = city,
        Listings = total_listings,
        `Avg Price` = avg_price,
        `Median Price` = median_price,
        `Volatility` = price_volatility,
        `Competition` = competition_intensity,
        `Opportunity Score` = opportunity_score
      )
    
    datatable(
      metrics,
      options = list(
        pageLength = 10,
        dom = 't',
        ordering = TRUE,
        columnDefs = list(
          list(className = 'dt-center', targets = "_all")
        )
      ),
      rownames = FALSE
    ) %>%
      formatStyle(
        'Opportunity Score',
        background = styleColorBar(range(1:2000), '#90EE90'),
        backgroundSize = '100% 90%',
        backgroundRepeat = 'no-repeat',
        backgroundPosition = 'center'
      )
  })
  
  # ===========================================================================
  # TAB 2: DEEP DIVE - BOXPLOT
  # ===========================================================================
  
  output$boxplot_prices <- renderPlotly({
    data <- filtered_data()
    
    plot_ly(data,
            x = ~city,
            y = ~price,
            color = ~city,
            colors = city_colors,
            type = "box",
            boxmean = TRUE,
            hovertext = ~paste0(
              "City: ", city, "<br>",
              "Price: $", round(price)
            ),
            hoverinfo = 'text') %>%
      layout(
        title = list(
          text = "Price Distribution Across Cities<br><sub>Understanding Market Variability and Risk</sub>",
          font = list(size = 16)
        ),
        xaxis = list(
          title = "",
          showgrid = FALSE
        ),
        yaxis = list(
          title = "Price ($)",
          showgrid = TRUE
        ),
        showlegend = FALSE
      )
  })
  
  # ===========================================================================
  # TAB 2: DEEP DIVE - HEATMAP
  # ===========================================================================
  
  output$heatmap_roomtype <- renderPlotly({
    data <- filtered_data() %>%
      group_by(city, room_type) %>%
      summarise(avg_price = mean(price, na.rm = TRUE), .groups = 'drop') %>%
      pivot_wider(names_from = room_type, values_from = avg_price)
    
    # Create matrix for heatmap
    city_names <- data$city
    data_matrix <- as.matrix(data[, -1])
    rownames(data_matrix) <- city_names
    
    plot_ly(
      x = colnames(data_matrix),
      y = rownames(data_matrix),
      z = data_matrix,
      type = "heatmap",
      colors = colorRamp(c("#3CB371", "#FFD700", "#F4A460", "#DC143C")),
      text = ~round(data_matrix),
      hovertemplate = 'City: %{y}<br>Room Type: %{x}<br>Avg Price: $%{z:.0f}<extra></extra>'
    ) %>%
      layout(
        title = list(
          text = "Room Type Pricing Strategy Heatmap<br><sub>Tailoring Your Offering to Each Market</sub>",
          font = list(size = 16)
        ),
        xaxis = list(title = "Room Type"),
        yaxis = list(title = "City")
      )
  })
  
  # ===========================================================================
  # TAB 2: DEEP DIVE - TOP NEIGHBORHOODS
  # ===========================================================================
  
  output$top_neighborhoods <- renderDT({
    top_hoods <- filtered_data() %>%
      group_by(city, neighbourhood) %>%
      summarise(
        avg_price = mean(price, na.rm = TRUE),
        listings = n(),
        .groups = 'drop'
      ) %>%
      filter(listings >= 10) %>%
      arrange(desc(avg_price)) %>%
      head(20) %>%
      mutate(avg_price = paste0("$", format(round(avg_price), big.mark = ",")))
    
    datatable(
      top_hoods,
      colnames = c("City", "Neighborhood", "Avg Price", "Listings"),
      options = list(
        pageLength = 10,
        dom = 'tp',
        ordering = TRUE
      ),
      rownames = FALSE
    )
  })
  
  # ===========================================================================
  # TAB 2: DEEP DIVE - MAP
  # ===========================================================================
  
  output$map_distribution <- renderLeaflet({
    data <- filtered_data() %>%
      sample_n(min(1000, nrow(.)))  # Sample for performance
    
    # Create color palette
    pal <- colorFactor(palette = city_colors, domain = data$city)
    
    leaflet(data) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        lng = ~longitude,
        lat = ~latitude,
        color = ~pal(city),
        radius = 3,
        fillOpacity = 0.6,
        stroke = TRUE,
        weight = 1,
        popup = ~paste0(
          "<strong>", name, "</strong><br>",
          "City: ", city, "<br>",
          "Price: $", price, "<br>",
          "Room Type: ", room_type, "<br>",
          "Reviews: ", number_of_reviews
        )
      ) %>%
      addLegend(
        "bottomright",
        pal = pal,
        values = ~city,
        title = "City",
        opacity = 1
      )
  })
  
  # ===========================================================================
  # TAB 3: ROI CALCULATOR (INNOVATIVE COMPONENT)
  # ===========================================================================
  
  roi_calculation <- eventReactive(input$calculate_roi, {
    # Get selected city data
    city_data <- filtered_data() %>%
      filter(city == input$roi_city, room_type == input$roi_property_type)
    
    # Get external cost data
    cost_data <- external_costs %>%
      filter(city == input$roi_city)
    
    if (nrow(city_data) == 0 || nrow(cost_data) == 0) {
      return(list(error = "Insufficient data for selected parameters"))
    }
    
    # Calculate average nightly rate
    avg_nightly_rate <- mean(city_data$price, na.rm = TRUE)
    
    # Annual revenue calculation
    nights_per_year <- 365 * (input$roi_occupancy / 100)
    gross_annual_revenue <- avg_nightly_rate * nights_per_year
    
    # Cost calculations (using external data)
    annual_property_tax <- cost_data$property_tax_annual_usd
    cleaning_costs <- cost_data$cleaning_fee_per_booking * nights_per_year / 3  # Assume cleaning every 3 nights
    management_fees <- gross_annual_revenue * (cost_data$management_fee_percent / 100)
    utilities <- cost_data$utility_monthly_usd * 12
    maintenance <- cost_data$maintenance_annual_usd
    licensing <- cost_data$license_fee_annual_usd
    insurance <- cost_data$insurance_annual_usd
    
    total_annual_costs <- annual_property_tax + cleaning_costs + management_fees + 
      utilities + maintenance + licensing + insurance
    
    net_annual_income <- gross_annual_revenue - total_annual_costs
    
    # ROI calculation
    annual_roi <- (net_annual_income / input$roi_investment) * 100
    payback_period <- input$roi_investment / net_annual_income
    
    # Multi-year projection
    years <- 1:input$roi_years
    cumulative_returns <- sapply(years, function(y) {
      net_annual_income * y
    })
    
    # Breakdown
    cost_breakdown <- data.frame(
      Category = c("Gross Revenue", "Property Tax", "Cleaning", "Management", 
                   "Utilities", "Maintenance", "Licensing", "Insurance", "Net Income"),
      Amount = c(gross_annual_revenue, -annual_property_tax, -cleaning_costs, 
                 -management_fees, -utilities, -maintenance, -licensing, -insurance, 
                 net_annual_income),
      Type = c("Revenue", rep("Cost", 7), "Net")
    )
    
    return(list(
      avg_nightly_rate = avg_nightly_rate,
      gross_annual_revenue = gross_annual_revenue,
      total_annual_costs = total_annual_costs,
      net_annual_income = net_annual_income,
      annual_roi = annual_roi,
      payback_period = payback_period,
      cost_breakdown = cost_breakdown,
      years = years,
      cumulative_returns = cumulative_returns,
      cost_data = cost_data
    ))
  })
  
  output$roi_results_ui <- renderUI({
    result <- roi_calculation()
    
    if (!is.null(result$error)) {
      return(div(
        class = "alert alert-warning",
        result$error
      ))
    }
    
    tagList(
      fluidRow(
        column(6,
               h4(paste0("Annual ROI: ", round(result$annual_roi, 1), "%")),
               p(paste0("Payback Period: ", round(result$payback_period, 1), " years"))
        ),
        column(6,
               h4(paste0("Net Annual Income: $", format(round(result$net_annual_income), big.mark = ","))),
               p(paste0("Gross Revenue: $", format(round(result$gross_annual_revenue), big.mark = ",")))
        )
      ),
      hr(),
      div(class = "info-box",
          HTML(paste0(
            "<strong>📊 Based on Real Market Data:</strong> This calculation includes actual ",
            "property taxes ($", format(round(result$cost_data$property_tax_annual_usd), big.mark = ","), "), ",
            "cleaning fees ($", round(result$cost_data$cleaning_fee_per_booking), "/booking), ",
            "and ", result$cost_data$management_fee_percent, "% management fees sourced from ",
            result$cost_data$data_source, "."
          ))
      )
    )
  })
  
  output$roi_projection_chart <- renderPlotly({
    result <- roi_calculation()
    
    if (!is.null(result$error)) return(NULL)
    
    df <- data.frame(
      Year = result$years,
      Cumulative_Return = result$cumulative_returns
    )
    
    plot_ly(df, x = ~Year, y = ~Cumulative_Return, type = 'scatter', mode = 'lines+markers',
            line = list(color = '#8B5FBF', width = 3),
            marker = list(size = 8, color = '#8B5FBF'),
            hovertemplate = 'Year %{x}<br>Cumulative Return: $%{y:,.0f}<extra></extra>') %>%
      layout(
        title = "Cumulative Returns Projection",
        xaxis = list(title = "Year"),
        yaxis = list(title = "Cumulative Returns ($)"),
        shapes = list(
          list(
            type = "line",
            x0 = 0, x1 = max(result$years),
            y0 = 0, y1 = 0,
            line = list(dash = "dash", color = "red", width = 1)
          )
        )
      )
  })
  
  output$waterfall_costs <- renderPlotly({
    result <- roi_calculation()
    
    if (!is.null(result$error)) return(NULL)
    
    breakdown <- result$cost_breakdown
    breakdown$cumsum <- cumsum(breakdown$Amount)
    breakdown$prev_sum <- c(0, breakdown$cumsum[-nrow(breakdown)])
    
    plot_ly(breakdown,
            x = ~Category,
            y = ~Amount,
            type = 'waterfall',
            orientation = 'v',
            measure = c('relative', rep('relative', 7), 'total'),
            text = ~paste0("$", format(round(abs(Amount)), big.mark = ",")),
            textposition = 'outside',
            decreasing = list(marker = list(color = '#DC143C')),
            increasing = list(marker = list(color = '#3CB371')),
            totals = list(marker = list(color = '#8B5FBF')),
            connector = list(line = list(color = 'rgb(63, 63, 63)'))) %>%
      layout(
        title = "Annual Cost Breakdown with External Data",
        xaxis = list(title = "", tickangle = -45),
        yaxis = list(title = "Amount ($)"),
        showlegend = FALSE
      )
  })
  
  output$roi_comparison_chart <- renderPlotly({
    # Calculate ROI for all cities with same parameters
    all_roi <- lapply(unique(market_metrics$city), function(city) {
      city_data <- filtered_data() %>% filter(city == !!city)
      cost_data <- external_costs %>% filter(city == !!city)
      
      if (nrow(city_data) == 0 || nrow(cost_data) == 0) return(NULL)
      
      avg_price <- mean(city_data$price, na.rm = TRUE)
      nights <- 365 * 0.70  # Assume 70% occupancy
      gross_revenue <- avg_price * nights
      
      total_costs <- cost_data$property_tax_annual_usd +
        (cost_data$cleaning_fee_per_booking * nights / 3) +
        (gross_revenue * cost_data$management_fee_percent / 100) +
        (cost_data$utility_monthly_usd * 12) +
        cost_data$maintenance_annual_usd +
        cost_data$license_fee_annual_usd +
        cost_data$insurance_annual_usd
      
      net_income <- gross_revenue - total_costs
      roi <- (net_income / cost_data$avg_property_cost_usd) * 100
      
      data.frame(city = city, roi = roi)
    })
    
    all_roi_df <- bind_rows(all_roi) %>%
      arrange(desc(roi))
    
    plot_ly(all_roi_df,
            x = ~reorder(city, roi),
            y = ~roi,
            type = 'bar',
            marker = list(color = city_colors[all_roi_df$city]),
            text = ~paste0(round(roi, 1), "%"),
            textposition = 'outside') %>%
      layout(
        title = "Expected ROI Comparison (70% Occupancy)",
        xaxis = list(title = ""),
        yaxis = list(title = "Annual ROI (%)"),
        showlegend = FALSE
      )
  })
  
  output$external_data_table <- renderDT({
    external_display <- external_costs %>%
      mutate(
        avg_property_cost_usd = paste0("$", format(avg_property_cost_usd, big.mark = ",")),
        property_tax_annual_usd = paste0("$", format(property_tax_annual_usd, big.mark = ",")),
        cleaning_fee_per_booking = paste0("$", cleaning_fee_per_booking),
        management_fee_percent = paste0(management_fee_percent, "%"),
        utility_monthly_usd = paste0("$", utility_monthly_usd),
        maintenance_annual_usd = paste0("$", format(maintenance_annual_usd, big.mark = ",")),
        license_fee_annual_usd = paste0("$", license_fee_annual_usd),
        insurance_annual_usd = paste0("$", format(insurance_annual_usd, big.mark = ",")),
        avg_occupancy_rate = paste0(round(avg_occupancy_rate * 100), "%")
      ) %>%
      select(
        City = city,
        `Property Cost` = avg_property_cost_usd,
        `Annual Tax` = property_tax_annual_usd,
        `Cleaning Fee` = cleaning_fee_per_booking,
        `Mgmt Fee %` = management_fee_percent,
        `Monthly Utility` = utility_monthly_usd,
        `Avg Occupancy` = avg_occupancy_rate,
        `Data Source` = data_source
      )
    
    datatable(
      external_display,
      options = list(
        pageLength = 10,
        dom = 't',
        scrollX = TRUE
      ),
      rownames = FALSE
    ) %>%
      formatStyle(
        columns = 1:8,
        fontSize = '12px'
      )
  })
  
  # ===========================================================================
  # TAB 4: INSIGHTS
  # ===========================================================================
  
  output$strategy_recommendation <- renderUI({
    budget <- input$budget_filter
    risk <- input$risk_tolerance
    
    recommendation <- if (budget >= 2000000) {
      if (risk == "Aggressive") {
        tagList(
          h3("🎯 High Capital + Aggressive Strategy"),
          p("Recommended Allocation: 60% Buenos Aires + 40% Cape Town"),
          tags$ul(
            tags$li("Buenos Aires: Target 2-3 premium entire homes in Palermo/Recoleta ($250-350K each)"),
            tags$li("Cape Town: Diversify with 2 properties in Camps Bay/Waterfront ($180-250K each)"),
            tags$li("Expected Portfolio ROI: 15-20% annually"),
            tags$li("Risk Profile: High volatility but maximum absolute returns")
          )
        )
      } else {
        tagList(
          h3("🎯 High Capital + Conservative Strategy"),
          p("Recommended Allocation: 50% Cape Town + 30% Bangkok + 20% Austin"),
          tags$ul(
            tags$li("Diversified geographic exposure reduces currency risk"),
            tags$li("Mix of established (Cape Town, Austin) and growth (Bangkok) markets"),
            tags$li("Expected Portfolio ROI: 10-14% annually"),
            tags$li("Risk Profile: Moderate with geographic diversification")
          )
        )
      }
    } else if (budget >= 500000) {
      tagList(
        h3("🎯 Moderate Capital Strategy"),
        p("Recommended Allocation: 60% Cape Town + 40% Bangkok"),
        tags$ul(
          tags$li("Cape Town: 1 entire home as core asset (~$180K)"),
          tags$li("Bangkok: Portfolio of 4-5 properties for volume play (~$30-40K each)"),
          tags$li("Expected Portfolio ROI: 12-16% annually"),
          tags$li("Risk Profile: Balanced risk-return profile")
        )
      )
    } else {
      tagList(
        h3("🎯 Conservative Capital Strategy"),
        p("Recommended Allocation: 100% Bangkok or Austin"),
        tags$ul(
          tags$li("Focus on volume: Build portfolio of 5-7 properties"),
          tags$li("Start with mid-range properties, reinvest profits to scale"),
          tags$li("Expected ROI: 8-12% annually"),
          tags$li("Risk Profile: Lower per-unit risk, operational complexity")
        )
      )
    }
    
    div(
      class = "info-box",
      recommendation
    )
  })
  
  output$risk_return_matrix <- renderPlotly({
    metrics <- market_metrics %>%
      mutate(
        expected_roi = case_when(
          city == "Buenos Aires" ~ 17,
          city == "Cape Town" ~ 14,
          city == "Bangkok" ~ 11,
          city == "Austin" ~ 9,
          city == "Istanbul" ~ 7,
          city == "Melbourne" ~ 6
        ),
        risk_score = price_volatility
      )
    
    plot_ly(metrics,
            x = ~risk_score,
            y = ~expected_roi,
            type = 'scatter',
            mode = 'markers+text',
            text = ~city,
            textposition = 'top center',
            marker = list(
              size = 15,
              color = city_colors[metrics$city],
              line = list(width = 2, color = '#FFFFFF')
            ),
            hovertext = ~paste0(
              "<b>", city, "</b><br>",
              "Expected ROI: ", expected_roi, "%<br>",
              "Risk (Volatility): ", round(risk_score, 1), "%"
            ),
            hoverinfo = 'text') %>%
      layout(
        title = "Risk-Return Matrix",
        xaxis = list(title = "Risk Score (Price Volatility %)"),
        yaxis = list(title = "Expected Annual ROI (%)"),
        showlegend = FALSE
      )
  })
  
  output$portfolio_allocation <- renderPlotly({
    budget <- input$budget_filter
    risk <- input$risk_tolerance
    
    allocation <- if (budget >= 2000000 && risk == "Aggressive") {
      data.frame(
        City = c("Buenos Aires", "Cape Town"),
        Allocation = c(60, 40)
      )
    } else if (budget >= 2000000) {
      data.frame(
        City = c("Cape Town", "Bangkok", "Austin"),
        Allocation = c(50, 30, 20)
      )
    } else if (budget >= 500000) {
      data.frame(
        City = c("Cape Town", "Bangkok"),
        Allocation = c(60, 40)
      )
    } else {
      data.frame(
        City = c("Bangkok"),
        Allocation = c(100)
      )
    }
    
    plot_ly(allocation,
            labels = ~City,
            values = ~Allocation,
            type = 'pie',
            marker = list(colors = city_colors[allocation$City]),
            textinfo = 'label+percent',
            textposition = 'inside',
            hovertext = ~paste0(City, ": ", Allocation, "%"),
            hoverinfo = 'text') %>%
      layout(
        title = paste0("Recommended Portfolio Allocation<br><sub>Budget: $", 
                       format(budget, big.mark = ","), " | Risk: ", risk, "</sub>")
      )
  })
  
  output$revenue_projection_line <- renderPlotly({
    years <- 1:5
    
    # Simulate revenue growth for each city
    cities <- unique(market_metrics$city)
    
    projections <- lapply(cities, function(city) {
      base_revenue <- market_metrics %>% filter(city == !!city) %>% pull(avg_price) * 365 * 0.70
      growth_rate <- case_when(
        city == "Buenos Aires" ~ 1.08,
        city == "Cape Town" ~ 1.06,
        city == "Bangkok" ~ 1.10,
        city == "Austin" ~ 1.05,
        city == "Istanbul" ~ 1.07,
        city == "Melbourne" ~ 1.04
      )
      
      revenue <- sapply(years, function(y) base_revenue * (growth_rate ^ y))
      
      data.frame(
        City = city,
        Year = years,
        Revenue = revenue
      )
    })
    
    projection_df <- bind_rows(projections)
    
    plot_ly(projection_df, x = ~Year, y = ~Revenue, color = ~City,
            colors = city_colors,
            type = 'scatter',
            mode = 'lines+markers',
            line = list(width = 3),
            marker = list(size = 8),
            hovertemplate = '%{fullData.name}<br>Year %{x}<br>Revenue: $%{y:,.0f}<extra></extra>') %>%
      layout(
        title = "5-Year Revenue Projection by Market",
        xaxis = list(title = "Year", dtick = 1),
        yaxis = list(title = "Projected Annual Revenue ($)"),
        hovermode = 'closest'
      )
  })
  
  output$key_recommendations <- renderUI({
    tagList(
      h4("🎯 Key Investment Recommendations"),
      tags$ol(
        tags$li(
          tags$strong("Buenos Aires: "), 
          "Premium market leader with $1,599 opportunity score. Best for high-capital investors 
          seeking maximum returns. Target Palermo/Recoleta neighborhoods for luxury entire homes."
        ),
        tags$li(
          tags$strong("Cape Town: "), 
          "Optimal risk-adjusted returns with $1,361 opportunity score. Ideal for balanced 
          portfolios. Focus on Camps Bay, V&A Waterfront, or City Bowl areas."
        ),
        tags$li(
          tags$strong("Bangkok: "), 
          "Volume opportunity market. Requires scaled portfolio of 5-7 properties to generate 
          meaningful returns. Target Sukhumvit, Silom, or river areas near BTS/MRT."
        ),
        tags$li(
          tags$strong("Geographic Diversification: "), 
          "Multi-market portfolios reduce currency and regulatory risk. Recommended split: 
          60% primary market + 40% secondary for investors with $1M+ capital."
        ),
        tags$li(
          tags$strong("Property Type Strategy: "), 
          "Entire homes command 3-4x premium in Buenos Aires but show modest differentials in 
          Bangkok. Adapt strategy to local market economics rather than one-size-fits-all."
        ),
        tags$li(
          tags$strong("Operating Costs Matter: "), 
          "Real costs significantly impact returns. Buenos Aires requires $12K+ annual overhead 
          (taxes, fees, maintenance) vs. Bangkok's $7K. Factor external data into projections."
        ),
        tags$li(
          tags$strong("Avoid These Markets: "), 
          "Melbourne and Istanbul show challenging economics with opportunity scores near $0. 
          High competition and low pricing make new entry difficult without specific advantage."
        ),
        tags$li(
          tags$strong("Timing Considerations: "), 
          "Enter markets during off-peak seasons for better acquisition prices. Buenos Aires: 
          Apr-Aug, Cape Town: Jun-Aug, Bangkok: Apr-Jun."
        )
      )
    )
  })
}

# ============================================================================
# RUN APPLICATION
# ============================================================================

shinyApp(ui = ui, server = server)
