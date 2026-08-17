#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(shinyFeedback)
library(bslib)
library(thematic)
library(yfR)
library(ggplot2)
library(dplyr)
library(patchwork)

Sys.setlocale("LC_TIME", "English")

ggplot2::theme_set(ggplot2::theme_minimal())
thematic_shiny()

# Define UI for application that draws a histogram
ui <- page_sidebar(
  useShinyFeedback(),
  theme = bs_theme(bootswatch = "pulse",
                   bg = "#222222",
                   fg = "#33CCFF",
                   success = "#33CCFF"), 
  title = "Stock Price Analyzer",
  sidebar = sidebar(
    width = "36%",
    card(
      card_header("Stock download"),
      textInput("symbol", "Ticker symbol:", placeholder = "Enter the ticker symbol here"),
      dateRangeInput("daterange", "Time period:", end = Sys.Date() - 1, start = Sys.Date() - 45),
      actionButton("downloadbutton", "Download and display")
    ),
    card(
      card_header("Display features"),
      card(checkboxInput("candles", "Candles?")),
      
      card(checkboxInput("bollinger", "Bollinger bands?"),

  conditionalPanel(
    condition = "input.bollinger",
    numericInput(
      "bbhorizon",
      "No. of smoothing observations:",
      min = 1,
      value = 20,
      step = 1
    ),
    numericInput(
      "bbfact",
      "Multiplication factor:",
      min = 0.1,
      value = 2,
      step = 0.1
    )
  )),
      
    card(checkboxInput("sma", "Moving-average crossover?"),
          conditionalPanel(
    condition = "input.sma",
      numericInput("smahorizon1", "No. of smoothing observations (short-term MA):",
        value = 50, min = 1, step = 1),
    numericInput("smahorizon2", "No. of smoothing observations (long-term MA):",
      value = 200, min = 1, step = 1)
  )
    ),
    card(
      checkboxInput("oscill", "Stochastic oscillator?"),
      conditionalPanel("input.oscill",
        numericInput("osclookback", "Loockback period:", value = 14, min = 1, step = 1),
        numericInput("oscma", "No. of smoothing values:", value = 3, min = 1, step = 1)
      )
    )
    )
  ),
  layout_columns(
    card(
      card_header("Graphic"),
      plotOutput("closeplot")
    ),
    downloadButton("downl", "Download graphic"),
    col_widths = c(12, 12), row_heights = c(10, 1)
  )
)

# Define server logic required to draw a histogram
server <- function(input, output, session) {
  dataset <- eventReactive(input$downloadbutton, {
    req(input$symbol)
    id <- showNotification("Downloading data...", duration = NULL, closeButton = FALSE)
    on.exit(removeNotification(id), add = TRUE)
    yf_get(input$symbol, first_date = input$daterange[[1]], last_date = input$daterange[[2]]) %>%
      select(-ticker, -volume, -price_adjusted, -ret_closing_prices, -cumret_adjusted_prices)
  })
  dataset_down <- reactive({
    dataset() %>%
      filter(price_close < price_open)
  })
  dataset_up <- reactive({
    dataset() %>%
      filter(price_close >= price_open)
  })

bollingerbands <- reactive({
    req(input$bbhorizon)
    req(input$bbfact)
    notif <- showNotification("Computing Bollinger bands...", closeButton = FALSE, duration = NULL)
    on.exit({removeNotification(notif)}, add = TRUE)
    datas <- dataset()
    prices <- datas[["price_close"]]
    dates <- datas[["ref_date"]]
    n <- length(prices)
    if (n >= input$bbhorizon) {
      bbm1 <- input$bbhorizon - 1
      l <- n - bbm1
      means <- rep(NA, l)
      vars <- rep(NA, l)
      for (i in 1:l) {
        means[[i]] <- mean(prices[i:(i + bbm1)])
        vars[[i]] <- sum((prices[i:(i + bbm1)] - means[[i]])^2) / n
      }
    } else {
      validate("Length of the closing price series is not long enough to display Bollinger bands")
    }
    sdevs <- sqrt(vars)
    data.frame(
      ref_date = tail(dates, l),
      means = means,
      lower = means - input$bbfact * sdevs,
      upper = means + input$bbfact * sdevs
    )
  })
  smas50_200 <- reactive({
    req(input$smahorizon1)
    req(input$smahorizon2)
    notif <- showNotification("Computing moving averages...", closeButton = FALSE, duration = NULL)
    on.exit({removeNotification(notif)}, add = TRUE)    
    horiz1 <- input$smahorizon1
    horiz2 <- input$smahorizon2
    if (horiz1 >= horiz2) {
      validate("Number of smoothing observations for short-term moving-average must be smaller than for long-term moving-average")
    }
    datas <- dataset()
    prices <- datas[["price_close"]]
    ref_date <- datas[["ref_date"]]
    n <- length(prices)
    if (n >= horiz2) {
      h2v <- horiz2 - 1
      l <- n - h2v
      mean50 <- rep(NA, l)
      mean200 <- rep(NA, l)
      for (i in 1:l) {
        mean200[[i]] <- mean(prices[i:(h2v + i)])
        mean50[[i]] <- mean(prices[(horiz2 - horiz1 + i):(h2v + i)])
      }
    } else {
      validate("The number of closing prices must be at least 200 for the moving-average crossover")
    }
    ind <- rep(0, l)
    ind[mean50 > mean200] <- 1
    sec <- cumsum(c(1, abs(diff(ind))))
    data.frame(
      ref_date = tail(ref_date, l),
      sma50 = mean50,
      sma200 = mean200,
      ind = factor(ind, levels = c(0, 1)),
      sec = factor(sec, levels = unique(sec))
    )
    
  })
  osc_calc <- reactive({
    req(input$osclookback)
    req(input$oscma)
    notif <- showNotification("Computing oscillator...", closeButton = FALSE, duration = NULL)
    on.exit({removeNotification(notif)}, add = TRUE)
    datas <- dataset()
    prices <- datas[["price_close"]]
    ref_date <- datas[["ref_date"]]
    n <- length(prices)
    lback <- input$osclookback
    if (n >= (lback + input$oscma - 1)) {
      l <- n - (lback - 1)
      osc <- rep(NA, l)
      for (i in 1:l) {
        price_sub <- prices[i:(i + lback - 1)]
        high_i <- max(price_sub)
        low_i <- min(price_sub)
        osc[[i]] <- (prices[[i + lback - 1]] - low_i) / (high_i - low_i)
      }
    } else {
      validate("Lookback period and number of smoothiong terms are too large for the selected sample size")
    }
    osc[is.nan(osc) | is.infinite(osc)] <- 0
    osc <- c(rep(NA, n - l), 100 * osc)
    osc_f <- osc
    for (i in (n - l + 1):n) {
      osc_f[[i]] <- mean(osc[(i - input$oscma + 1):i])
    }
    osc[is.na(osc_f)] <- NA
    data.frame(
      ref_date = ref_date,
      osc_K = osc,
      osc_D = osc_f
    )
  })
  candlePlot <- reactive({
    ggplot(dataset_down(), aes(x = ref_date)) +
      geom_rect(aes(ymin = price_close, ymax = price_open, xmin = ref_date - 0.3, xmax = ref_date + 0.3), fill = "red") +
      geom_rect(data = dataset_down(), inherit.aes = FALSE, aes(xmin = ref_date - 0.05, xmax = ref_date + 0.05, ymin = price_open, ymax = price_high), fill = "white") +
      geom_rect(data = dataset_down(), inherit.aes = FALSE, aes(xmin = ref_date - 0.05, xmax = ref_date + 0.05, ymin = price_low, ymax = price_close), fill = "white") +
      geom_rect(data = dataset_up(), inherit.aes = FALSE, aes(ymin = price_open, ymax = price_close, xmin = ref_date - 0.3, xmax = ref_date + 0.3), fill = "forestgreen") +
      geom_rect(data = dataset_up(), inherit.aes = FALSE, aes(xmin = ref_date - 0.05, xmax = ref_date + 0.05, ymin = price_low, ymax = price_open), fill = "white") +
      geom_rect(data = dataset_up(), inherit.aes = FALSE, aes(xmin = ref_date - 0.05, xmax = ref_date + 0.05, ymin = price_close, ymax = price_high), fill = "white") +
      ylab("Price") +
      xlab("Date") +
      scale_x_date(date_labels = "%b %Y")
  })
  linePlot <- reactive({
    ggplot(dataset(), aes(x = ref_date, y = price_close)) +
      geom_line() +
      ylab("Price") +
      xlab("Date") +
      scale_x_date(date_labels = "%b %Y")
  })
  baseplot <- reactive({
    if (input$candles) {
      notif <- showNotification("Creating base candle plot...", duration = NULL, closeButton = FALSE)
      on.exit({removeNotification(notif)}, add = TRUE)
      candlePlot()
    } else {
      notif <- showNotification("Creating base line plot...", duration = NULL, closeButton = FALSE)
      on.exit({removeNotification(notif)}, add = TRUE)    
      linePlot()
    }
  })
  bollingerplot <- reactive({
    inp_plot <- baseplot()
    if (input$bollinger) {
      notif <- showNotification("Adding Bollinger bands to plot...", duration = NULL, closeButton = FALSE)
      on.exit({removeNotification(notif)}, add = TRUE)
      bands <- bollingerbands()
      inp_plot +
        geom_ribbon(data = bands, inherit.aes = FALSE,
                    aes(x = ref_date, ymin = lower, ymax = upper),
                    alpha = 0.2, fill = "gold4") +
        geom_line(data = bands, inherit.aes = FALSE,
                    aes(x = ref_date, y = means), color = "gold4")
    } else {
      inp_plot
    }
  })
  smaplot <- reactive({
    inp_plot <- bollingerplot()
    if (input$sma) {
      notif <- showNotification("Adding moving averages to plot...", duration = NULL, closeButton = FALSE)
      on.exit({removeNotification(notif)}, add = TRUE)   
      sma_values <- smas50_200()
      for (lvl in levels(sma_values$sec)) {
        dat_sub <- sma_values %>% filter(sec == lvl)
        col <- ifelse(dat_sub$ind[[1]] == 0, alpha("red", 0.2), alpha("forestgreen", 0.2))
        inp_plot <- inp_plot +
          geom_ribbon(data = dat_sub, inherit.aes = FALSE,
            aes(x = ref_date, ymin = sma50, ymax = sma200), fill = col)
      }
      inp_plot +
        geom_line(data = sma_values, inherit.aes = FALSE,
                  aes(x = ref_date, y = sma200), color = "red") +
        geom_line(data = sma_values, inherit.aes = FALSE,
                  aes(x = ref_date, y = sma50), color = "forestgreen")
    } else {
      inp_plot
    }
  })
  oscplot <- reactive({
    inp_plot <- smaplot()
    if (input$oscill) {
      notif <- showNotification("Adding oscillator to plot...", duration = NULL, closeButton = FALSE)
      on.exit({removeNotification(notif)}, add = TRUE)
      data2 <- osc_calc()
      first_date <- head(data2$ref_date, 1)
      last_date <- tail(data2$ref_date, 1)
      out2 <- ggplot(data2, aes(x = ref_date)) +
        geom_rect(data = data.frame(x = 0, y = 0), inherit.aes = FALSE, aes(xmin = first_date - 100, xmax = last_date + 10, ymin = 80, ymax = 100), fill = alpha("red", 0.2)) +
        geom_rect(data = data.frame(x = 0, y = 0), inherit.aes = FALSE, aes(xmin = first_date - 100, xmax = last_date + 10, ymin = 0, ymax = 20), fill = alpha("forestgreen", 0.2)) +
        geom_line(data = data2, aes(x = ref_date, y = osc_K), inherit.aes = FALSE) +
                geom_line(data = data2, aes(x = ref_date, y = osc_D), inherit.aes = FALSE, , color = "purple") +
        geom_text(data = data.frame(x = c(first_date), y = c(40)), inherit.aes = FALSE, aes(x = x, y = y, label = "%K")) +
        geom_text(data = data.frame(x = c(first_date), y = c(60)), inherit.aes = FALSE, aes(x = x, y = y, label = "%D"), color = "purple") +        
        coord_cartesian(xlim = c(first_date, last_date)) +
        scale_y_continuous(breaks = seq(0, 100, 20)) +
        xlab("Date") +
        ylab("Oscillator") +
      scale_x_date(date_labels = "%b %Y")
      (inp_plot / out2) + plot_layout(heights = c(3.5, 1.5))
    } else {
      inp_plot
    }
  })
  output$closeplot <- renderPlot({
    req(input$downloadbutton > 0)
    data <- dataset()
    notif <- showNotification("Rendering final plot...", duration = NULL, closeButton = FALSE)
    on.exit({removeNotification(notif)}, add = TRUE)
    suppressWarnings(print(oscplot()))
  })
  output$downl <- downloadHandler(
    filename = function() {
      paste0("StockGraphic.pdf")
    },
    content = function(file) {
      suppressWarnings(ggsave(file, plot = oscplot(), units = "cm",
             width = 20, height = 16))
    }
  )
}

# Run the application 
shinyApp(ui = ui, server = server)
