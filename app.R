
library(shiny)

# Create clearly labelled demonstration data
set.seed(123)

months <- seq(
  as.Date("2022-01-01"),
  by = "month",
  length.out = 48
)

demo_sales <- data.frame(
  Date = months,
  Sales = round(
    5000 +
      seq(1, 48) * 120 +
      900 * sin(2 * pi * seq(1, 48) / 12) +
      rnorm(48, 0, 250),
    2
  )
)

ui <- fluidPage(
  titlePanel("Monthly Sales Prediction App"),

  sidebarLayout(
    sidebarPanel(
      h4("Prediction Settings"),

      fileInput(
        "file",
        "Upload monthly sales CSV (optional)",
        accept = ".csv"
      ),

      helpText(
        "CSV must contain Date and Sales columns."
      ),

      numericInput(
        "horizon",
        "Months to predict:",
        value = 6,
        min = 1,
        max = 12
      ),

      actionButton("predict", "Generate Prediction"),

      br(), br(),

      helpText(
        "If no file is uploaded, demonstration data is used."
      )
    ),

    mainPanel(
      h3("Sales Overview"),
      textOutput("data_info"),

      plotOutput("sales_plot", height = "350px"),

      h3("Forecast Results"),
      tableOutput("forecast_table"),

      plotOutput("forecast_plot", height = "350px"),

      verbatimTextOutput("model_info")
    )
  )
)

server <- function(input, output, session) {

  sales_data <- reactive({
    if (is.null(input$file)) {
      return(demo_sales)
    }

    data <- read.csv(input$file$datapath)

    required <- c("Date", "Sales")

    validate(
      need(
        all(required %in% names(data)),
        "CSV must contain columns named Date and Sales."
      )
    )

    data$Date <- as.Date(data$Date)

    validate(
      need(
        !any(is.na(data$Date)),
        "Dates must use YYYY-MM-DD format."
      ),
      need(
        is.numeric(data$Sales) &&
          all(is.finite(data$Sales)) &&
          all(data$Sales > 0),
        "Sales must contain positive numeric values."
      )
    )

    data <- data[order(data$Date), ]

    validate(
      need(
        nrow(data) >= 24,
        "Please provide at least 24 monthly observations."
      ),
      need(
        !anyDuplicated(data$Date),
        "Duplicate dates are not allowed."
      )
    )

    data
  })

  forecast_result <- eventReactive(input$predict, {

    data <- sales_data()

    validate(
      need(
        nrow(data) >= 24,
        "At least 24 months of data are required."
      )
    )

    monthly_sales <- ts(
      data$Sales,
      frequency = 12
    )

    model <- HoltWinters(monthly_sales)

    predictions <- predict(
      model,
      n.ahead = input$horizon,
      prediction.interval = TRUE
    )

    future_dates <- seq(
      max(data$Date),
      by = "month",
      length.out = input$horizon + 1
    )[-1]

    result <- data.frame(
      Month = format(future_dates, "%Y-%m"),
      Predicted_Sales = round(predictions[, "fit"], 2),
      Lower_Bound = round(predictions[, "lwr"], 2),
      Upper_Bound = round(predictions[, "upr"], 2)
    )

    list(
      model = model,
      predictions = result
    )
  })

  output$data_info <- renderText({
    data <- sales_data()

    paste(
      "Observations:", nrow(data),
      "| Data source:",
      if (is.null(input$file)) {
        "Demonstration dataset"
      } else {
        "Uploaded CSV"
      }
    )
  })

  output$sales_plot <- renderPlot({
    data <- sales_data()

    plot(
      data$Date,
      data$Sales,
      type = "l",
      col = "steelblue",
      lwd = 2,
      xlab = "Month",
      ylab = "Sales",
      main = "Historical Monthly Sales"
    )

    points(
      data$Date,
      data$Sales,
      pch = 16,
      col = "steelblue"
    )
  })

  output$forecast_table <- renderTable({
    forecast_result()$predictions
  })

  output$forecast_plot <- renderPlot({
    data <- sales_data()
    result <- forecast_result()$predictions

    future_dates <- as.Date(
      paste0(result$Month, "-01")
    )

    plot(
      data$Date,
      data$Sales,
      type = "l",
      col = "steelblue",
      lwd = 2,
      xlim = range(c(data$Date, future_dates)),
      ylim = range(
        c(data$Sales, result$Lower_Bound, result$Upper_Bound)
      ),
      xlab = "Month",
      ylab = "Sales",
      main = "Monthly Sales Forecast"
    )

    lines(
      future_dates,
      result$Predicted_Sales,
      col = "red",
      lwd = 2,
      type = "b"
    )

    lines(
      future_dates,
      result$Lower_Bound,
      col = "darkorange",
      lty = 2
    )

    lines(
      future_dates,
      result$Upper_Bound,
      col = "darkorange",
      lty = 2
    )

    legend(
      "topleft",
      legend = c("Historical", "Forecast", "Prediction interval"),
      col = c("steelblue", "red", "darkorange"),
      lty = c(1, 1, 2),
      bty = "n"
    )
  })

  output$model_info <- renderPrint({
    result <- forecast_result()

    cat("Forecasting method: Holt-Winters Exponential Smoothing\n")
    cat("Seasonal frequency: 12 months\n")
    cat("Forecast horizon:", nrow(result$predictions), "months\n")
    cat("Model parameters:\n")

    print(result$model$alpha)
    print(result$model$beta)
    print(result$model$gamma)
  })
}

shinyApp(ui = ui, server = server)
