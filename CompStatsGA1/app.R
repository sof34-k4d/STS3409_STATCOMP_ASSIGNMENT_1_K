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
        )
      ),

      card(
        card_header("Time Series Plot"),
        plotOutput("time_series")
      ),

      card(
        card_header("Seasonal Trends"),
        plotOutput("seasonal_trends")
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

  # 1.1 TIME SERIES PLOT
  output$time_series <- renderPlot({
    data <- filtered_data()

    # Filter by selected season
    if (input$season_filter != "All") {
      data <- data[data$season == input$season_filter, ]
    }

    validate(need(nrow(data) > 0, "No data for selected date range and season."))

    plot(
      data$date,
      data[[input$explore_variable]],
      type = if (input$season_filter == "All") "l" else "p",
      pch = 16,
      cex = 0.5,
      col = "#FFFF00",
      xlab = "Date",
      ylab = input$explore_variable,
      main = "Daily Climate Time Series"
    )
  })

  # 1.2 SEASONAL TRENDS
  output$seasonal_trends <- renderPlot({
    data <- filtered_data()

    validate(need(nrow(data) > 0, "No data in selected date range."))

    seasonal_data <- aggregate(
      data[[input$explore_variable]],
      by = list(Season = data$season),
      FUN = mean,
      na.rm = TRUE
    )

    seasonal_data <- seasonal_data[
      order(match(seasonal_data$Season,
                  c("DJF", "MAM", "JJA", "SON"))),
    ]

    barplot(
      seasonal_data$x,
      names.arg = seasonal_data$Season,
      col = "#FFFF00",
      xlab = "Season",
      ylab = paste("Mean", input$explore_variable),
      main = "Average Climate Indicator by Season"
    )
  })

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
