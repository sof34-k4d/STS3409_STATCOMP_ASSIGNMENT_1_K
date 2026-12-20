#Loading packages
library(shiny)
library(bslib)
library(brand.yml)

#Read the data
climate_data <- read.csv("hanoi_climate_daily.csv")
climate_data$date <- as.Date(climate_data$date)
source("person2_mle_updated.R")

ui <- page_navbar(
  
  title = "Climate Indicators in Hanoi, Vietnam",
  theme = bs_theme(brand = "brand.yml"),
  
  navbar_options = navbar_options(
    bg = "#DA251D",
    theme = "dark"
  ),
  
  # DATA EXPLORER
  nav_panel(
    "Data Explorer",
    layout_sidebar(
      sidebar = sidebar(
        "Filter",
        
        radioButtons( # VARIABLE SELECTOR
          "explore_variable",
          "Select Climate Variable:",
          choices = c(
            "Temperature" = "temperature",
            "Precipitation" = "precipitation",
            "Wind Speed" = "wind_speed"
          )
        ),
        
        dateRangeInput( # DATE SELECTOR
          "date_range",
          "Select Date Range:",
          start = min(climate_data$date),
          end = max(climate_data$date),
          min = min(climate_data$date),
          max = max(climate_data$date),
          format = "yyyy-mm-dd"
        ),
        
        selectInput( # SEASON SELECTOR
          "season_filter",
          "Select Season:",
          choices = c(
            "All Seasons" = "All",
            "December - February" = "DJF",
            "March - May" = "MAM",
            "June - August" = "JJA",
            "September - November" = "SON"
          ),
          selected = "All"
        ),
        
        radioButtons( # DATA FREQUENCY SELECTOR
          "explore_frequency",
          "Select Data Frequency:",
          choices = c(
            "Daily" = "daily",
            "Monthly" = "monthly",
            "Seasonal" = "seasonal"
          ),
          selected = "daily"
        )
      ),
      
      navset_card_tab(
        
        # DISTRIBUTION ANALYSIS TAB
        nav_panel(
          "Distribution Analysis",
          
          layout_columns(
            
            card(
              full_screen = TRUE,
              card_header("Descriptive Statistics"),
              tableOutput("descriptive_statistics")
            ),
            
            layout_columns(
              
              card(
                full_screen = TRUE,
                card_header("Histogram"),
                plotOutput("histogram")
              ),
              
              card(
                full_screen = TRUE,
                card_header("Box-and-Whisker Plot"),
                plotOutput("boxplot", height = "200px")
              ),
              
              col_widths = c(12, 12)
            ),
            
            col_widths = c(4, 8)
          )
        ),
        
        # CLIMATE TRENDS TAB
        nav_panel(
          "Climate Trends",
          
          card(
            full_screen = TRUE,
            card_header("Time Series Plot"),
            plotOutput("time_series", height = "350px")
          ),
          
          card(
            full_screen = TRUE,
            card_header("Climatological Trends"),
            plotOutput("climate_trends", height = "350px")
          )
        )
      )
    )
  ),

  # MLE ENGINE and LIKELIHOOD SURFACES
  nav_panel(
    "MLE Engine",

    layout_sidebar(
      sidebar = sidebar(
        "Filter",

        radioButtons( # VARIABLE SELECTOR
          "mle_variable",
          "Select Climate Variable:",
          choices = c(
            "Temperature" = "temperature",
            "Precipitation" = "precipitation",
            "Wind Speed" = "wind_speed"
          )
        ),

        dateRangeInput( # DATE SELECTOR
          "mle_date_range",
          "Select Date Range:",
          start = min(climate_data$date),
          end = max(climate_data$date),
          min = min(climate_data$date),
          max = max(climate_data$date),
          format = "yyyy-mm-dd"
        ),

        selectInput( # SEASON SELECTOR
          "mle_season",
          "Select Season:",
          choices = c(
            "All Seasons" = "All",
            "December - February" = "DJF",
            "March - May" = "MAM",
            "June - August" = "JJA",
            "September - November" = "SON"
          ),
          selected = "All"
        ),
        

        selectInput( # DISTRIBUTION SELECTOR
          "mle_distribution",
          "Select Distribution:",
          choices = c("Normal", "Gamma", "Weibull")
        ),

        actionButton(
          "calculate_mle",
          "Calculate MLE",
          class = "btn-primary"
        )
      ),

      layout_columns(
        card(
          card_header("Log-Likelihood"),
          verbatimTextOutput("mle_loglik")
        ),

        card(
          card_header("MLE Parameter Estimates"),
          tableOutput("mle_estimates")
        ),

        card(
          card_header("Score Function Evaluation"),
          tableOutput("mle_scores")
        ),

        col_widths = c(4, 3, 5)
      ),

      card(
        card_header("Log-Likelihood Contour Plot"),
        plotOutput("likelihood_surface", height = "400px")
      )
    )
  ),

  # INFERENCE & DIAGNOSTICS
  nav_panel(
    "Inference & Diagnostics",

    layout_sidebar(

      sidebar = sidebar(
        "Filter",

        radioButtons(
          "inf_variable",
          "Select Climate Variable:",
          choices = c(
            "Temperature" = "temperature",
            "Precipitation" = "precipitation",
            "Wind Speed" = "wind_speed"
          )
        ),

        dateRangeInput(
          "inf_date_range",
          "Select Date Range:",
          start = min(climate_data$date),
          end = max(climate_data$date),
          min = min(climate_data$date),
          max = max(climate_data$date),
          format = "yyyy-mm-dd"
        ),

        selectInput(
          "inf_season",
          "Select Season:",
          choices = c(
            "All Seasons" = "All",
            "December - February" = "DJF",
            "March - May" = "MAM",
            "June - August" = "JJA",
            "September - November" = "SON"
          ),
          selected = "All"
        ),

        selectInput(
          "inf_distribution",
          "Select Distribution:",
          choices = c("Normal", "Gamma", "Weibull")
        ),

        actionButton(
          "calculate_inf",
          "Calculate MLE",
          class = "btn-primary"
        )
      ),

      # SELECTED MODEL
      accordion(
        accordion_panel(
          "Selected Model",
          verbatimTextOutput("inference_model")
        ),
        open = FALSE
      ),

      navset_card_tab(

        # INFERENCE TAB
        nav_panel(
          "Inference",

          layout_columns(

            card(
              full_screen = TRUE,
              card_header("Fisher Information Matrix"),
              tableOutput("fisher_information")
            ),

            card(
              full_screen = TRUE,
              card_header("Model Selection Criteria"),
              tableOutput("model_criteria")
            ),

            col_widths = c(8, 4)
          ),

          card(
            full_screen = TRUE,
            card_header("Parameter Inference (95% CI)"),
            tableOutput("parameter_inference")
          )
        ),

        # DIAGNOSTICS TAB
        nav_panel(
          "Diagnostics",

          card(
            full_screen = TRUE,
            card_header("Model Diagnostics"),
            plotOutput(
              "mle_diagnostics",
              height = "500px"
            )
          )
        )
      )
    )
  )

)

server <- function(input, output, session) {
  # SYNCHRONISE MLE AND INFERENCE SIDEBARS

  # VARIABLE
  observeEvent(input$mle_variable, {
    if (!identical(input$mle_variable, input$inf_variable)) {
      updateRadioButtons(
        session,
        "inf_variable",
        selected = input$mle_variable
      )
    }
  })

  observeEvent(input$inf_variable, {
    if (!identical(input$inf_variable, input$mle_variable)) {
      updateRadioButtons(
        session,
        "mle_variable",
        selected = input$inf_variable
      )
    }
  })

  # DATE RANGE
  observeEvent(input$mle_date_range, {
    if (!identical(input$mle_date_range, input$inf_date_range)) {
      updateDateRangeInput(
        session,
        "inf_date_range",
        start = input$mle_date_range[1],
        end = input$mle_date_range[2]
      )
    }
  })

  observeEvent(input$inf_date_range, {
    if (!identical(input$inf_date_range, input$mle_date_range)) {
      updateDateRangeInput(
        session,
        "mle_date_range",
        start = input$inf_date_range[1],
        end = input$inf_date_range[2]
      )
    }
  })

  # SEASON
  observeEvent(input$mle_season, {
    if (!identical(input$mle_season, input$inf_season)) {
      updateSelectInput(
        session,
        "inf_season",
        selected = input$mle_season
      )
    }
  })

  observeEvent(input$inf_season, {
    if (!identical(input$inf_season, input$mle_season)) {
      updateSelectInput(
        session,
        "mle_season",
        selected = input$inf_season
      )
    }
  })

  # DISTRIBUTION
  observeEvent(input$mle_distribution, {
    if (!identical(input$mle_distribution, input$inf_distribution)) {
      updateSelectInput(
        session,
        "inf_distribution",
        selected = input$mle_distribution
      )
    }
  })

  observeEvent(input$inf_distribution, {
    if (!identical(input$inf_distribution, input$mle_distribution)) {
      updateSelectInput(
        session,
        "mle_distribution",
        selected = input$inf_distribution
      )
    }
  })

  # FILTER DATA BY SELECTED DATE RANGE
  filtered_data <- reactive({
    req(input$date_range)

    climate_data[
      climate_data$date >= input$date_range[1] &
        climate_data$date <= input$date_range[2],
    ]
  })
  
  # FILTER AND AGGREGATE DATA BY FREQUENCY
  explore_data <- reactive({
    
    req(input$explore_variable,
        input$explore_frequency,
        input$season_filter)
    
    data <- filtered_data()
    
    # FILTER BY SELECTED SEASON
    if (input$season_filter != "All") {
      data <- data[data$season == input$season_filter, ]
    }
    
    data <- data.frame(
      date = data$date,
      season = data$season,
      value = data[[input$explore_variable]]
    )
    
    data <- data[is.finite(data$value), ]
    
    validate(
      need(nrow(data) > 0, "No data for selected filters.")
    )
    
    # MONTHLY AGGREGATION
    if (input$explore_frequency == "monthly") {
      
      data$date <- as.Date(format(data$date, "%Y-%m-01"))
      
      data <- aggregate(
        value ~ date,
        data = data,
        FUN = mean
      )
      
    }
    
    # SEASONAL AGGREGATION
    else if (input$explore_frequency == "seasonal") {
      
      year <- as.integer(format(data$date, "%Y"))
      month <- as.integer(format(data$date, "%m"))
      
      # ASSIGN DECEMBER TO THE FOLLOWING SEASON YEAR
      season_year <- year + ifelse(month == 12, 1, 0)
      
      season_month <- c(
        DJF = "01",
        MAM = "04",
        JJA = "07",
        SON = "10"
      )
      
      data$date <- as.Date(
        paste0(
          season_year, "-",
          season_month[as.character(data$season)],
          "-01"
        )
      )
      
      data <- aggregate(
        value ~ date,
        data = data,
        FUN = mean
      )
      
    }
    
    data[order(data$date), ]
    
  })

  # 1.1 TIME SERIES PLOT
  output$time_series <- renderPlot({
    
    data <- explore_data()
    
    plot(
      data$date,
      data$value,
      type = if (input$season_filter == "All" &&
                 nrow(data) > 1) "l" else "p",
      pch = 16,
      cex = 0.5,
      col = "#234E46",
      xlab = "Date",
      ylab = input$explore_variable,
      main = switch(
        input$explore_frequency,
        daily = "Daily Climate Time Series",
        monthly = "Monthly Mean Climate Time Series",
        seasonal = "Seasonal Mean Climate Time Series"
      )
    )
    
  })

  # 1.2 HISTOGRAM
  output$histogram <- renderPlot({
    
    data <- explore_data()
    
    hist(
      data$value,
      breaks = "FD",
      col = "#FFFF00",
      border = "grey40",
      xlab = input$explore_variable,
      ylab = "Frequency",
      main = switch(
        input$explore_frequency,
        daily = "Distribution of Daily Observations",
        monthly = "Distribution of Monthly Means",
        seasonal = "Distribution of Seasonal Means"
      )
    )
    
  })
  
  # 1.3 BOX-AND-WHISKER PLOT
  output$boxplot <- renderPlot({
    
    data <- explore_data()
    
    boxplot(
      data$value,
      horizontal = TRUE,
      col = "#FFFF00",
      border = "grey40",
      outline = TRUE,
      range = 1.5,
      outcol = "#DA251D",
      outpch = 16,
      outcex = 0.6,
      xlab = input$explore_variable,
      main = switch(
        input$explore_frequency,
        daily = "Boxplot of Daily Observations",
        monthly = "Boxplot of Monthly Means",
        seasonal = "Boxplot of Seasonal Means"
      )
    )
    
  })
  
  # CLIMATOLOGICAL TRENDS
  output$climate_trends <- renderPlot({
    
    data <- filtered_data()
    
    # FILTER BY SELECTED SEASON
    if (input$season_filter != "All") {
      data <- data[data$season == input$season_filter, ]
    }
    
    x <- data[[input$explore_variable]]
    
    validate(
      need(any(is.finite(x)), "No data for selected filters.")
    )
    
    # GROUP DATA BY SELECTED FREQUENCY
    period <- switch(
      input$explore_frequency,
      
      daily = factor(
        format(data$date, "%d"),
        levels = sprintf("%02d", 1:31)
      ),
      
      monthly = factor(
        format(data$date, "%m"),
        levels = sprintf("%02d", 1:12),
        labels = month.abb
      ),
      
      seasonal = factor(
        data$season,
        levels = c("DJF", "MAM", "JJA", "SON")
      )
    )
    
    # CALCULATE MEAN BY PERIOD
    trend_data <- aggregate(
      x[is.finite(x)],
      by = list(Period = period[is.finite(x)]),
      FUN = mean
    )
    
    # CLIMATOLOGY LINE PLOT
    plot(
      seq_len(nrow(trend_data)),
      trend_data$x,
      type = "o",
      pch = 16,
      lwd = 2,
      cex = 0.8,
      col = "#234E46",
      xaxt = "n",
      xlab = switch(
        input$explore_frequency,
        daily = "Day of Month",
        monthly = "Month",
        seasonal = "Season"
      ),
      ylab = paste("Mean", input$explore_variable),
      main = switch(
        input$explore_frequency,
        daily = "Daily Climatology",
        monthly = "Monthly Climatology",
        seasonal = "Seasonal Climatology"
      )
    )
    
    axis(
      side = 1,
      at = seq_len(nrow(trend_data)),
      labels = trend_data$Period,
      cex.axis = 0.8
    )
    
  })
  
  # 1.4 DESCRIPTIVE STATISTICS
  output$descriptive_statistics <- renderTable({
    
    data <- explore_data()
    x <- data$value
    
    validate(
      need(length(x) > 1, "Insufficient observations.")
    )
  # QUARTILES AND IQR
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  iqr <- IQR(x)

  # OUTLIER DETECTION
  lower_fence <- q1 - 1.5 * iqr
  upper_fence <- q3 + 1.5 * iqr

  outliers <- x[x < lower_fence | x > upper_fence]

  # SKEWNESS AND EXCESS KURTOSIS
  m2 <- mean((x - mean(x))^2)
  m3 <- mean((x - mean(x))^3)
  m4 <- mean((x - mean(x))^4)

  skewness <- if (m2 > 0) m3 / m2^(3/2) else NA_real_
  kurtosis <- if (m2 > 0) m4 / m2^2 - 3 else NA_real_

  data.frame(
    Statistic = c(
      "Sample Size",
      "Mean",
      "Median",
      "Standard Deviation",
      "Variance",
      "Minimum",
      "First Quartile (Q1)",
      "Third Quartile (Q3)",
      "Maximum",
      "Interquartile Range",
      "Skewness",
      "Excess Kurtosis",
      "Lower Outlier Fence",
      "Upper Outlier Fence",
      "Outlier Count",
      "Outlier Percentage",
      "Zero Observations (%)"
    ),

    Value = c(
      length(x),
      mean(x),
      median(x),
      sd(x),
      var(x),
      min(x),
      q1,
      q3,
      max(x),
      iqr,
      skewness,
      kurtosis,
      lower_fence,
      upper_fence,
      length(outliers),
      length(outliers) / length(x) * 100,
      mean(x == 0) * 100
    )
  )

}, digits = 4)

  # SHARED MODEL REQUEST
  model_request <- reactiveVal(NULL)

  observeEvent(input$calculate_mle, {
    model_request(list(
      variable = input$mle_variable,
      date_range = input$mle_date_range,
      season = input$mle_season,
      distribution = input$mle_distribution
    ))
  })

  observeEvent(input$calculate_inf, {
    model_request(list(
      variable = input$inf_variable,
      date_range = input$inf_date_range,
      season = input$inf_season,
      distribution = input$inf_distribution
    ))
  })

  # 2.2 CALCULATE MLE
  mle_fit <- eventReactive(model_request(), {
    model <- model_request()
    req(model)

    data <- climate_data[
      climate_data$date >= model$date_range[1] &
        climate_data$date <= model$date_range[2],
    ]

    if (model$season != "All") {
      data <- data[data$season == model$season, ]
    }

    x <- data[[model$variable]]
    dist <- model$distribution

    x <- x[is.finite(x)]

    # Exclude zero rainfall for Gamma and Weibull
    if (model$variable == "precipitation" &&
        dist %in% c("Gamma", "Weibull")) {
      x <- x[x > 0]
    }

    validate(
      need(length(x) > 1, "Insufficient observations."),
      need(sd(x) > 0, "Data must have non-zero variance."),
      need(
        dist == "Normal" || all(x > 0),
        "Gamma and Weibull require positive observations."
      )
    )

    fit <- fit_mle(x, dist)

    fit$variable <- model$variable
    fit$date_range <- model$date_range
    fit$season <- model$season

    fit
  })

  # 2.3 LOG-LIKELIHOOD
  output$mle_loglik <- renderPrint({
    fit <- mle_fit()

    cat("Optimiser Converged:", fit$converged, "\n")
    cat("Score Roots Verified:", fit$score_roots_verified, "\n")
    cat("Variable:", fit$variable, "\n")
    cat("Distribution:", fit$dist, "\n")
    cat("Sample Size:", fit$n, "\n")
    cat("Maximum Log-Likelihood:", fit$loglik, "\n")

    if (fit$variable == "precipitation" &&
        fit$dist %in% c("Gamma", "Weibull")) {
      cat("Note: Wet-day observations only.\n")
    }
  })

  # 2.4 MLE PARAMETER ESTIMATES
  output$mle_estimates <- renderTable({
    fit <- mle_fit()

    data.frame(
      Parameter = names(fit$estimates),
      Estimate = as.numeric(fit$estimates)
    )

  }, digits = 6)

  # 2.5 SCORE FUNCTION ROOTS
  output$mle_scores <- renderTable({
    fit <- mle_fit()

    data.frame(
      Parameter = names(fit$estimates),
      Root = as.numeric(fit$score_roots),
      Score_at_MLE = as.numeric(fit$scores),
      Verified = if (fit$score_roots_verified) "Yes" else "No"
    )

  }, digits = 8)

  # 3.2 LIKELIHOOD CONTOUR PLOT
  output$likelihood_surface <- renderPlot({
    validate(
      need(!is.null(model_request()),
           "Click Calculate MLE to display results.")
    )

    fit <- mle_fit()

    validate(
      need(fit$converged, "Optimisation did not converge."),
      need(all(is.finite(fit$se)) && all(fit$se > 0),
           "Invalid standard errors.")
    )

    plot_likelihood_surface(fit, grid_size = 45)
  })

  # 4.1 SELECTED MODEL
  output$inference_model <- renderPrint({
    validate(
      need(!is.null(model_request()),
           "Click Calculate MLE to display results.")
    )

    fit <- mle_fit()

    cat("Variable:", fit$variable, "\n")
    cat("Distribution:", fit$dist, "\n")
    cat("Sample Size:", fit$n, "\n")
    cat("Optimiser Converged:", fit$converged, "\n")

    if (fit$variable == "precipitation" &&
        fit$dist %in% c("Gamma", "Weibull")) {
      cat("Note: Wet-day observations only.\n")
    }
  })

  # 4.2 FISHER INFORMATION MATRIX
  output$fisher_information <- renderTable({
    fit <- mle_fit()

    validate(
      need(fit$converged, "Optimisation did not converge.")
    )

    fisher <- fit$fisher_info

    rownames(fisher) <- names(fit$estimates)
    colnames(fisher) <- names(fit$estimates)

    fisher

  }, rownames = TRUE, digits = 4)

  # 4.3 PARAMETER INFERENCE
  output$parameter_inference <- renderTable({
    fit <- mle_fit()

    validate(
      need(fit$converged,
           "Optimisation did not converge."),
      need(all(is.finite(fit$se)),
           "Invalid standard errors.")
    )

    data.frame(
      Parameter = names(fit$estimates),
      Estimate = as.numeric(fit$estimates),
      SE = as.numeric(fit$se),
      Wald_Lower = fit$wald_ci[, 1],
      Wald_Upper = fit$wald_ci[, 2],
      Profile_Lower = fit$profile_ci[, 1],
      Profile_Upper = fit$profile_ci[, 2]
    )

  }, digits = 6)

  # 4.4 MODEL DIAGNOSTICS
  output$mle_diagnostics <- renderPlot({
    validate(
      need(!is.null(model_request()),
           "Click Calculate MLE to display results.")
    )

    fit <- mle_fit()

    validate(
      need(fit$converged, "Optimisation did not converge.")
    )

    plot_mle_diagnostics(
      fit,
      var_label = fit$variable
    )
  })

  # 4.5 MODEL SELECTION CRITERIA
  output$model_criteria <- renderTable({
    fit <- mle_fit()

    validate(
      need(fit$converged, "Optimisation did not converge.")
    )

    data.frame(
      Criterion = c("AIC", "BIC"),
      Value = c(fit$aic, fit$bic)
    )

  }, digits = 4)
}

shinyApp(ui = ui, server = server)
