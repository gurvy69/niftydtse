# Load required libraries
library(shiny)
library(quantmod)
library(ggplot2)
library(scales) # To format the percentage axis

# Set the source for stock data to Yahoo Finance
setDefaults(getSymbols, src = "yahoo")

# A list of some Nifty 50 companies and their symbols on the NSE
nifty_50_symbols <- c(
  "ADANIENT.NS", "ADANIPORTS.NS", "APOLLOHOSP.NS", "ASIANPAINT.NS",
  "AXISBANK.NS", "BAJAJ-AUTO.NS", "BAJFINANCE.NS", "BAJAJFINSV.NS",
  "BPCL.NS", "BRITANNIA.NS", "CIPLA.NS", "COALINDIA.NS", "DRREDDY.NS",
  "EICHERMOT.NS", "GRASIM.NS", "HCLTECH.NS", "HDFCBANK.NS", "HDFCLIFE.NS",
  "HEROMOTOCO.NS", "HINDALCO.NS", "HINDUNILVR.NS", "ICICIBANK.NS",
  "INDUSINDBK.NS", "INFY.NS", "ITC.NS", "JSWSTEEL.NS", "KOTAKBANK.NS",
  "LT.NS", "M&M.NS", "MARUTI.NS", "NESTLEIND.NS", "NTPC.NS", "ONGC.NS",
  "POWERGRID.NS", "RELIANCE.NS", "SBILIFE.NS", "SBIN.NS", "SHREECEM.NS",
  "SUNPHARMA.NS", "TATACONSUM.NS", "TATAMOTORS.NS", "TATASTEEL.NS",
  "TCS.NS", "TECHM.NS", "TITAN.NS", "ULTRACEMCO.NS", "UPL.NS",
  "WIPRO.NS"
)

# Define the UI for the application
ui <- fluidPage(
  titlePanel("Nifty 50 Stock Performance & Comparison"),
  
  # Sidebar with user inputs
  sidebarLayout(
    sidebarPanel(
      # Dropdown to select a company
      selectizeInput(
        "company", 
        "Select a Company:", 
        choices = nifty_50_symbols,
        selected = "RELIANCE.NS"
      ),
      
      # Date range input
      dateRangeInput(
        "dates", 
        "Date range:",
        start = Sys.Date() - 365,
        end = Sys.Date(),
        max = Sys.Date(),
        min = Sys.Date() - (365 * 10)
      ),
      
      # A line to show instructions
      p("Historical data is fetched from Yahoo Finance. You can compare a stock's performance against the Nifty 50 index.")
    ),
    
    # Main panel for displaying the stock chart
    mainPanel(
      # Use a tabsetPanel to switch between different plots
      tabsetPanel(
        id = "tabs",
        
        # First tab for the raw price chart
        tabPanel(
          "Price Chart",
          plotOutput("pricePlot")
        ),
        
        # Second tab for the percentage change comparison
        tabPanel(
          "Relative Performance",
          plotOutput("returnPlot")
        )
      )
    )
  )
)

# Define the server logic
server <- function(input, output, session) {
  
  # Reactive expression to fetch data for the selected company
  stock_data <- reactive({
    req(input$company, input$dates)
    
    start_date <- input$dates[1]
    end_date <- input$dates[2]
    
    tryCatch({
      getSymbols(
        input$company,
        from = start_date,
        to = end_date,
        auto.assign = FALSE
      )
    }, error = function(e) {
      NULL
    })
  })
  
  # Reactive expression to fetch data for the Nifty 50 index
  nifty_data <- reactive({
    req(input$dates)
    
    start_date <- input$dates[1]
    end_date <- input$dates[2]
    
    tryCatch({
      getSymbols(
        "^NSEI",
        from = start_date,
        to = end_date,
        auto.assign = FALSE
      )
    }, error = function(e) {
      NULL
    })
  })
  
  # Render the price chart plot
  output$pricePlot <- renderPlot({
    data <- stock_data()
    
    if (is.null(data) || nrow(data) == 0) {
      ggplot() +
        geom_text(aes(x = 0, y = 0, label = "No data available for the selected company or date range."), size = 6) +
        theme_void()
    } else {
      chartSeries(data, 
                  theme = chartTheme("white", "black"), 
                  name = paste(input$company, "Stock Performance"),
                  TA = c(addVo(), addBBands(), addMACD()))
    }
  }, res = 96)
  
  # Render the percentage change plot
  output$returnPlot <- renderPlot({
    stock_returns <- dailyReturn(stock_data(), type = "log")
    nifty_returns <- dailyReturn(nifty_data(), type = "log")
    
    # Check if data was successfully fetched and has rows
    if (is.null(stock_returns) || nrow(stock_returns) == 0 ||
        is.null(nifty_returns) || nrow(nifty_returns) == 0) {
      ggplot() +
        geom_text(aes(x = 0, y = 0, label = "Cannot compute returns. No data available."), size = 6) +
        theme_void()
    } else {
      # Combine returns into a single data frame for ggplot
      all_returns <- merge(stock_returns, nifty_returns)
      colnames(all_returns) <- c("Stock", "Nifty")
      
      # Convert xts object to a data frame for ggplot
      returns_df <- data.frame(Date = index(all_returns), coredata(all_returns))
      
      # Create the plot using ggplot
      ggplot(returns_df, aes(x = Date)) +
        geom_line(aes(y = Stock, color = "Stock")) +
        geom_line(aes(y = Nifty, color = "Nifty 50 Index")) +
        scale_y_continuous(labels = percent) +
        labs(
          title = paste("Daily Returns: ", input$company, " vs. Nifty 50 Index"),
          subtitle = paste0("From ", input$dates[1], " to ", input$dates[2]),
          x = "Date",
          y = "Daily Return",
          color = "Asset"
        ) +
        scale_color_manual(values = c("Stock" = "#3498db", "Nifty 50 Index" = "#e74c3c")) +
        theme_minimal() +
        theme(
          plot.title = element_text(hjust = 0.5, face = "bold"),
          plot.subtitle = element_text(hjust = 0.5),
          legend.position = "bottom"
        )
    }
  }, res = 96)
}

# Run the application
shinyApp(ui, server)
