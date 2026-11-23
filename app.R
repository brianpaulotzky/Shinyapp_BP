# ADS 506 Module 5 — Australian wine forecast comparison
# Run from this project folder with shiny::runApp().
library(shiny)
library(fpp3)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(DT)

csv_path <- file.path('data', 'AustralianWines.csv')
if (!file.exists(csv_path)) stop('Missing data/AustralianWines.csv. Run the app from its project folder.')

# Jan-80 cannot be parsed directly by yearmonth(); parse the first day explicitly.
parse_course_month <- function(x) {
  x <- trimws(as.character(x))
  dates <- suppressWarnings(as.Date(paste0('01-', x), format = '%d-%b-%y'))
  if (anyNA(dates)) stop('Invalid Month values in CSV. Expected Jan-80, Feb-80, etc.')
  tsibble::yearmonth(dates)
}

# The course file has trailing spaces in some headers and '*' in two Rose cells.
raw <- readr::read_csv(csv_path, na = c('', 'NA', '*'), show_col_types = FALSE)
names(raw) <- trimws(names(raw))
stopifnot('Month' %in% names(raw))
wine_observed <- raw |>
  mutate(Month = parse_course_month(Month),
         across(-Month, ~ suppressWarnings(as.numeric(.x)))) |>
  pivot_longer(cols = -Month, names_to = 'Varietal', values_to = 'Sales') |>
  arrange(Varietal, Month) |>
  as_tsibble(key = Varietal, index = Month)

# Preserve observed NA values for the overview. Only interpolate for modeling.
# The two Rose missing cells are internal; no extrapolation is performed.
wine_model <- wine_observed |>
  as_tibble() |>
  group_by(Varietal) |>
  arrange(Month, .by_group = TRUE) |>
  mutate(Sales = {
    idx <- seq_along(Sales)
    if (anyNA(Sales)) approx(idx[!is.na(Sales)], Sales[!is.na(Sales)],
                             xout = idx, rule = 1)$y else Sales
  }) |>
  ungroup() |>
  as_tsibble(key = Varietal, index = Month)

varieties <- sort(unique(wine_model$Varietal))
first_date <- as.Date(min(wine_model$Month))
last_date <- as.Date(max(wine_model$Month))

ui <- fluidPage(
  titlePanel('Australian Wine Sales | Forecast Model Lab'),
  sidebarLayout(
    sidebarPanel(width = 3,
      selectizeInput('varieties', 'Wine varieties', choices = varieties,
                     selected = c('sparkling', 'Dry white'), multiple = TRUE),
      dateRangeInput('dates', 'Observed data range', start = first_date,
                     end = last_date, min = first_date, max = last_date,
                     format = 'yyyy-mm'),
      sliderInput('val', 'Validation window (months)', 6, 24, 12, step = 1),
      sliderInput('h', 'Future forecast horizon (months)', 3, 36, 12, step = 1),
      checkboxGroupInput('models', 'Forecasting models',
                         choices = c('TSLM', 'ETS', 'ARIMA'),
                         selected = c('TSLM', 'ETS', 'ARIMA')),
      helpText('Fit on training months only, evaluate the untouched holdout, then refit for future forecasts.'),
      actionButton('run', 'Fit / update models', class = 'btn-primary')
    ),
    mainPanel(width = 9,
      tabsetPanel(
        tabPanel('Overview', plotOutput('overview', height = '440px'),
                 verbatimTextOutput('overviewInfo')),
        tabPanel('Validation', plotOutput('validationPlot', height = '510px'),
                 h4('Training and validation accuracy'), DTOutput('metrics'),
                 h4('Best model by validation RMSE'), DTOutput('winners')),
        tabPanel('Future forecasts', plotOutput('futurePlot', height = '520px')),
        tabPanel('Model specifications', DTOutput('specs')),
        tabPanel('About',
          h4('Dataset and methods'),
          p('Source: AustralianWines.csv, monthly January 1980–December 1994.'),
          p('Data is reshaped to a monthly tsibble keyed by Varietal. Original missing observations remain missing in the overview. Two missing Rose observations marked * are linearly interpolated for model fitting only.'),
          p('Models: TSLM(Sales ~ trend() + season()), ETS(Sales), and ARIMA(Sales). ETS and ARIMA use automatic specifications.'),
          p('The last N months are held out for validation. Training accuracy measures fitted residuals; validation accuracy compares true holdout values to forecasts from the training-only fit. The best model has the lowest validation RMSE.'),
          p('Future forecasts refit the selected models to all filtered observations. Both forecast tabs show 80% and 95% prediction intervals.'),
          p('To reproduce: select sparkling and Dry white; January 1980–December 1994; validation 12 months; horizon 12 months; all three models; click Fit / update models.')
        )
      )
    )
  )
)

server <- function(input, output, session) {
  filtered_observed <- reactive({
    req(length(input$varieties) > 0, input$dates)
    wine_observed |>
      filter(Varietal %in% input$varieties,
             Month >= tsibble::yearmonth(input$dates[1]),
             Month <= tsibble::yearmonth(input$dates[2]))
  })
  filtered_model <- reactive({
    req(length(input$varieties) > 0, input$dates)
    wine_model |>
      filter(Varietal %in% input$varieties,
             Month >= tsibble::yearmonth(input$dates[1]),
             Month <= tsibble::yearmonth(input$dates[2]))
  })
  output$overview <- renderPlot({
    dat <- filtered_observed()
    validate(need(nrow(dat) > 0, 'Select at least one variety and a valid date range.'))
    autoplot(dat, Sales) + facet_wrap(vars(Varietal), scales = 'free_y') +
      labs(title = 'Observed monthly Australian wine sales', x = 'Month', y = 'Sales') +
      theme_minimal()
  })
  output$overviewInfo <- renderText({
    paste('Selected varieties:', paste(input$varieties, collapse = ', '),
          '| Validation:', input$val, 'months. Click Fit / update models after changing inputs.')
  })

  analysis <- eventReactive(input$run, {
    req(length(input$models) > 0)
    dat <- filtered_model()
    validate(need(nrow(dat) > 0, 'No observations for these inputs.'))
    counts <- dat |> as_tibble() |> count(Varietal, name = 'n')
    eligible <- counts |> filter(n >= input$val + 36) |> pull(Varietal)
    validate(need(length(eligible) > 0,
                  'Choose a longer date range or shorter validation window (at least 36 training months needed).'))
    dat <- dat |> filter(Varietal %in% eligible)
    # Same calendar split for all varieties; no holdout leakage.
    train_end <- max(dat$Month) - input$val
    train <- dat |> filter(Month <= train_end)
    holdout <- dat |> filter(Month > train_end)
    validate(need(nrow(holdout) > 0, 'No validation observations.'))

    fit_all <- train |> model(
      TSLM = TSLM(Sales ~ trend() + season()),
      ETS = ETS(Sales),
      ARIMA = ARIMA(Sales)
    )
    # Keep the requested models as a mable, rather than building calls from text.
    fit <- fit_all |> select(Varietal, all_of(input$models))
    validation_fc <- fit |> forecast(h = input$val, level = c(80, 95))
    training_accuracy <- accuracy(fit) |>
      as_tibble() |> mutate(Window = 'Training')
    validation_accuracy <- accuracy(validation_fc, holdout) |>
      as_tibble() |> mutate(Window = 'Validation')
    metrics <- bind_rows(training_accuracy, validation_accuracy) |>
      select(Varietal, .model, Window, RMSE, MAE, MAPE) |>
      mutate(across(c(RMSE, MAE, MAPE), ~ round(.x, 2))) |>
      arrange(Varietal, .model, Window)
    winners <- metrics |> filter(Window == 'Validation', !is.na(RMSE)) |>
      group_by(Varietal) |> slice_min(RMSE, n = 1, with_ties = FALSE) |>
      ungroup() |> select(Varietal, Best_Model = .model, RMSE, MAE, MAPE)

    # fable model cells format to their fitted model specification, e.g.
    # ETS(A,N,A) and ARIMA(0,1,1)(0,1,1)[12].
    model_table <- fit |> as_tibble()
    spec_rows <- lapply(input$models, function(nm) {
      data.frame(
        Varietal = as.character(model_table$Varietal),
        Model = nm,
        Specification = vapply(model_table[[nm]], function(z) {
          s <- paste(as.character(format(z)), collapse = ' ')
          if (!nzchar(trimws(s))) s <- paste(capture.output(print(z)), collapse = ' ')
          trimws(s)
        }, character(1)),
        stringsAsFactors = FALSE
      )
    })
    specs <- bind_rows(spec_rows)

    final_fit <- dat |> model(
      TSLM = TSLM(Sales ~ trend() + season()),
      ETS = ETS(Sales),
      ARIMA = ARIMA(Sales)
    ) |> select(Varietal, all_of(input$models))
    future_fc <- final_fit |> forecast(h = input$h, level = c(80, 95))
    list(dat = dat, train = train, holdout = holdout,
         validation_fc = validation_fc, future_fc = future_fc,
         metrics = metrics, winners = winners, specs = specs,
         split = train_end, excluded = setdiff(input$varieties, eligible),
         validation_months = input$val)
  }, ignoreNULL = FALSE)

  output$validationPlot <- renderPlot({
    x <- analysis()
    autoplot(x$validation_fc, x$dat, level = c(80, 95)) +
      facet_wrap(vars(Varietal), scales = 'free_y') +
      labs(title = paste0('Holdout forecasts (last ', x$validation_months, ' months)'),
           subtitle = paste('Training through', x$split, '| 80% and 95% prediction intervals'),
           x = 'Month', y = 'Sales', colour = 'Model', fill = 'Model') +
      theme_minimal()
  })
  output$futurePlot <- renderPlot({
    x <- analysis()
    autoplot(x$future_fc, x$dat, level = c(80, 95)) +
      facet_wrap(vars(Varietal), scales = 'free_y') +
      labs(title = 'Future forecasts: models refitted on all selected data',
           subtitle = 'Shaded bands: 80% and 95% prediction intervals',
           x = 'Month', y = 'Sales', colour = 'Model', fill = 'Model') +
      theme_minimal()
  })
  output$metrics <- renderDT({
    datatable(analysis()$metrics, rownames = FALSE,
              options = list(pageLength = 12, scrollX = TRUE))
  })
  output$winners <- renderDT({
    datatable(analysis()$winners, rownames = FALSE,
              options = list(dom = 't', scrollX = TRUE))
  })
  output$specs <- renderDT({
    datatable(analysis()$specs, rownames = FALSE,
              options = list(pageLength = 12, scrollX = TRUE))
  })
}
shinyApp(ui, server)
