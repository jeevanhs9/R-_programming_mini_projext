.libPaths(c("C:/Users/JEEVAN HS/OneDrive/Documents/Playground/r-lib", .libPaths()))

library(shiny)
source(file.path("R", "finance_utils.R"))

forecast_days <- 7
outputs_dir <- "outputs"
dir.create(outputs_dir, showWarnings = FALSE)

demo_budget_text <- paste(
  "rent,5000",
  "food,5000",
  "savings,3000",
  "travling,2000",
  "groceries,3000",
  "clothes,1500",
  "entertainment,1500",
  sep = "\n"
)

demo_expenses_text <- paste(
  "2026-01-05,rent,8000,house rent",
  "2026-01-12,groceries,1900,monthly groceries",
  "2026-02-10,food,1800,family dinner outing",
  "2026-02-15,travling,950,bus and cab",
  "2026-03-08,health,2200,medical checkup",
  "2026-03-20,groceries,1700,bulk kitchen items",
  "2026-04-14,shopping,2600,summer shopping",
  "2026-04-18,food,1400,weekend dining",
  "2026-05-06,travling,1200,local travel",
  "2026-05-21,entertainment,900,movie and snacks",
  "2026-06-03,bills,2100,electricity and internet",
  "2026-06-25,groceries,1800,home supplies",
  "2026-07-11,health,1600,pharmacy",
  "2026-07-23,food,1500,restaurant visit",
  "2026-08-09,travling,2400,short trip",
  "2026-08-28,shopping,2800,festival preparation",
  "2026-09-12,clothes,4200,festival clothes",
  "2026-09-21,groceries,2600,special groceries",
  "2026-10-10,shopping,5200,diwali shopping",
  "2026-10-22,entertainment,2300,festival outing",
  "2026-11-05,gifts,4800,wedding and gifts",
  "2026-11-19,food,2600,celebration dinner",
  "2026-12-03,travling,3000,year-end travel",
  "2026-12-20,bills,2200,utility payments",
  sep = "\n"
)

parse_budget_text <- function(text) {
  lines <- trimws(unlist(strsplit(text, "\n")))
  lines <- lines[lines != ""]

  if (length(lines) == 0) {
    return(c())
  }

  budgets <- c()
  for (line in lines) {
    parts <- trimws(unlist(strsplit(line, ",")))
    if (length(parts) < 2) {
      stop("Each budget line must be: category,amount")
    }

    amount <- suppressWarnings(as.numeric(parts[2]))
    if (is.na(amount) || amount < 0) {
      stop("Budget amounts must be valid non-negative numbers.")
    }

    budgets[parts[1]] <- amount
  }

  budgets
}

parse_expenses_text <- function(text) {
  lines <- trimws(unlist(strsplit(text, "\n")))
  lines <- lines[lines != ""]

  if (length(lines) == 0) {
    stop("Please enter at least one expense line.")
  }

  rows <- lapply(lines, function(line) {
    parts <- trimws(unlist(strsplit(line, ",")))
    if (length(parts) < 4) {
      stop("Each expense line must be: YYYY-MM-DD,category,amount,description")
    }

    data.frame(
      Date = parts[1],
      Category = parts[2],
      Amount = parts[3],
      Description = paste(parts[4:length(parts)], collapse = ", "),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}

save_analysis_outputs <- function(results, prefix = "screen") {
  write.csv(results$expenses, file.path(outputs_dir, paste0(prefix, "_entered_expenses.csv")), row.names = FALSE)
  write.csv(results$budget_view$category_summary,
            file.path(outputs_dir, paste0(prefix, "_category_budget_summary.csv")),
            row.names = FALSE)
  write.csv(results$pred_tbl,
            file.path(outputs_dir, paste0(prefix, "_next_7_days_forecast.csv")),
            row.names = FALSE)
  write.csv(results$yearly_df,
            file.path(outputs_dir, paste0(prefix, "_yearly_spending_summary.csv")),
            row.names = FALSE)

  ggsave(file.path(outputs_dir, paste0(prefix, "_monthly_spending_trend.png")), results$p_month,
         width = 9, height = 5, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_category_spending_bar.png")), results$p_bar,
         width = 9, height = 5.5, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_category_spending_pie.png")), results$p_pie,
         width = 9, height = 6, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_category_share_donut.png")), results$p_donut,
         width = 9, height = 6, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_budget_vs_actual.png")), results$p_budget,
         width = 9.5, height = 6, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_daily_budget_pace.png")), results$p_pace,
         width = 10, height = 6, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_weekday_spending.png")), results$p_weekday,
         width = 9, height = 5.5, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_yearly_spending_by_month.png")), results$p_year_month,
         width = 10, height = 5.8, dpi = 160)
  ggsave(file.path(outputs_dir, paste0(prefix, "_seasonal_spending.png")), results$p_season,
         width = 9, height = 5.5, dpi = 160)

  png(file.path(outputs_dir, paste0(prefix, "_next_7_days_forecast_plot.png")),
      width = 1200, height = 650, res = 150)
  plot(results$fc,
       main = paste0("Next ", forecast_days, " Days Expense Forecast"),
       xlab = "Time",
       ylab = "Daily Spend")
  dev.off()
}

analyze_expenses <- function(monthly_budget_threshold, budget_text, expenses_text) {
  raw_expenses <- parse_expenses_text(expenses_text)
  expenses_file <- file.path(outputs_dir, "screen_entered_expenses.csv")
  write.csv(raw_expenses, expenses_file, row.names = FALSE)

  expenses <- load_and_clean_expenses(expenses_file)
  category_budgets <- parse_budget_text(budget_text)
  analysis_month <- latest_month_in_data(expenses)

  monthly_df <- monthly_spending(expenses)
  yearly_df <- yearly_spending(expenses)
  category_df <- category_spending(expenses)
  daily_df <- daily_spending(expenses)
  budget_view <- category_budget_summary(
    expenses,
    category_budgets = category_budgets,
    monthly_budget_threshold = monthly_budget_threshold,
    target_month = analysis_month
  )

  p_month <- plot_monthly_trend(monthly_df)
  p_bar <- plot_category_bar(category_df)
  p_pie <- plot_category_pie(category_df, top_n = 8)
  p_donut <- plot_category_share_donut(category_df)
  p_budget <- plot_budget_vs_actual(budget_view$category_summary)
  p_pace <- plot_budget_pace(
    budget_view$month_expenses,
    monthly_budget_threshold = monthly_budget_threshold,
    target_month = analysis_month
  )
  p_weekday <- plot_weekday_spending(budget_view$month_expenses)
  year_focus <- yearly_insights(expenses)
  p_year_month <- plot_yearly_month_bar(year_focus$year_df)
  p_season <- plot_seasonal_spending(year_focus$season_summary)

  model <- fit_arima_and_forecast(daily_df, h = forecast_days)
  fc <- model$forecast
  pred_tbl <- forecast_table(daily_df, fc)
  alert <- budget_alert(expenses, monthly_budget_threshold)

  list(
    expenses = expenses,
    monthly_df = monthly_df,
    yearly_df = yearly_df,
    category_df = category_df,
    daily_df = daily_df,
    budget_view = budget_view,
    available_years = yearly_df$Year,
    pred_tbl = pred_tbl,
    alert = alert,
    model = model,
    fc = fc,
    p_month = p_month,
    p_bar = p_bar,
    p_pie = p_pie,
    p_donut = p_donut,
    p_budget = p_budget,
    p_pace = p_pace,
    p_weekday = p_weekday,
    p_year_month = p_year_month,
    p_season = p_season
  )
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: #f5f7fb; }
      .app-title { margin-bottom: 18px; }
      .card {
        background: white;
        border-radius: 16px;
        padding: 18px;
        box-shadow: 0 10px 25px rgba(15, 23, 42, 0.08);
        margin-bottom: 16px;
      }
      .metric {
        background: linear-gradient(135deg, #0f766e, #155e75);
        color: white;
        border-radius: 16px;
        padding: 18px;
        min-height: 118px;
      }
      .metric h4 { margin-top: 0; font-size: 14px; opacity: 0.9; }
      .metric .value { font-size: 28px; font-weight: 700; }
      .help-note {
        background: #fff7ed;
        border-left: 4px solid #f97316;
        padding: 12px;
        border-radius: 8px;
      }
    "))
  ),
  titlePanel(div(class = "app-title", "Personal Expense Manager Dashboard")),
  fluidRow(
    column(
      4,
      div(
        class = "card",
        numericInput("monthly_budget", "Monthly Budget", value = 20000, min = 1),
        textAreaInput(
          "budget_text",
          "Category Budgets",
          value = demo_budget_text,
          rows = 10,
          placeholder = "rent,5000\nfood,4000"
        ),
        textAreaInput(
          "expenses_text",
          "Expenses",
          value = demo_expenses_text,
          rows = 18,
          placeholder = "2026-05-01,rent,8000,house rent"
        ),
        selectInput("selected_year", "Year for yearly insights", choices = NULL),
        div(
          class = "help-note",
          "Format: one line per item. Budgets use category,amount. Expenses use date,category,amount,description. Add entries from different months to see yearly patterns."
        ),
        br(),
        actionButton("load_demo", "Load Demo Data"),
        actionButton("run_analysis", "Show Dashboard")
      )
    ),
    column(
      8,
      fluidRow(
        column(4, div(class = "metric", h4("Spent This Month"), div(class = "value", textOutput("spent_text")))),
        column(4, div(class = "metric", h4("Remaining Budget"), div(class = "value", textOutput("remaining_text")))),
        column(4, div(class = "metric", h4("Top Category"), div(class = "value", textOutput("top_category_text"))))
      ),
      fluidRow(
        column(4, div(class = "metric", h4("Yearly Spend"), div(class = "value", textOutput("year_total_text")))),
        column(4, div(class = "metric", h4("Highest Spend Month"), div(class = "value", textOutput("peak_month_text")))),
        column(4, div(class = "metric", h4("Festive Season Share"), div(class = "value", textOutput("festive_share_text"))))
      ),
      fluidRow(
        column(12, div(class = "card", h4("Budget Status"), textOutput("budget_status_text")))
      ),
      fluidRow(
        column(12, div(class = "card", h4("Yearly Insight"), textOutput("yearly_note_text")))
      ),
      fluidRow(
        column(12,
          tabsetPanel(
            tabPanel("Monthly Trend", div(class = "card", plotOutput("monthly_plot", height = "360px"))),
            tabPanel("Yearly Overview",
              div(class = "card", plotOutput("year_month_plot", height = "360px")),
              div(class = "card", plotOutput("season_plot", height = "320px"))
            ),
            tabPanel("Category Bar", div(class = "card", plotOutput("bar_plot", height = "360px"))),
            tabPanel("Pie + Donut",
              div(class = "card", plotOutput("pie_plot", height = "320px")),
              div(class = "card", plotOutput("donut_plot", height = "320px"))
            ),
            tabPanel("Budget vs Actual", div(class = "card", plotOutput("budget_plot", height = "420px"))),
            tabPanel("Budget Pace", div(class = "card", plotOutput("pace_plot", height = "420px"))),
            tabPanel("Weekday Spend", div(class = "card", plotOutput("weekday_plot", height = "360px"))),
            tabPanel("Tables",
              div(class = "card", h4("Yearly Month Summary"), tableOutput("year_table")),
              div(class = "card", h4("Category Summary"), tableOutput("category_table")),
              div(class = "card", h4("Next 7 Days Forecast"), tableOutput("forecast_table"))
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$load_demo, {
    updateNumericInput(session, "monthly_budget", value = 20000)
    updateTextAreaInput(session, "budget_text", value = demo_budget_text)
    updateTextAreaInput(session, "expenses_text", value = demo_expenses_text)
  })

  analysis <- eventReactive(input$run_analysis, {
    tryCatch(
      {
        results <- analyze_expenses(
          monthly_budget_threshold = input$monthly_budget,
          budget_text = input$budget_text,
          expenses_text = input$expenses_text
        )
        save_analysis_outputs(results, prefix = "screen")
        results
      },
      error = function(err) {
        showNotification(err$message, type = "error", duration = 8)
        NULL
      }
    )
  }, ignoreInit = FALSE)

  observeEvent(analysis(), {
    results <- analysis()
    req(results)

    selected_year <- isolate(input$selected_year)
    default_year <- tail(results$available_years, 1)
    if (is.null(selected_year) || !selected_year %in% results$available_years) {
      selected_year <- default_year
    }

    updateSelectInput(
      session,
      "selected_year",
      choices = results$available_years,
      selected = selected_year
    )
  })

  selected_year_insights <- reactive({
    results <- analysis()
    req(results)

    target_year <- input$selected_year
    if (is.null(target_year) || !target_year %in% results$available_years) {
      target_year <- tail(results$available_years, 1)
    }

    yearly_insights(results$expenses, target_year = target_year)
  })

  output$spent_text <- renderText({
    results <- analysis()
    if (is.null(results)) return("0")
    format(round(results$alert$spent, 0), big.mark = ",")
  })

  output$remaining_text <- renderText({
    results <- analysis()
    if (is.null(results)) return("0")
    format(round(input$monthly_budget - results$alert$spent, 0), big.mark = ",")
  })

  output$top_category_text <- renderText({
    results <- analysis()
    if (is.null(results)) return("None")
    results$budget_view$top_category
  })

  output$budget_status_text <- renderText({
    results <- analysis()
    if (is.null(results)) return("Waiting for valid input.")

    if (results$alert$exceeded) {
      paste("Over budget for", format(results$alert$current_month, "%Y-%m"))
    } else {
      paste("Within budget for", format(results$alert$current_month, "%Y-%m"))
    }
  })

  output$year_total_text <- renderText({
    insights <- selected_year_insights()
    format(round(insights$year_total, 0), big.mark = ",")
  })

  output$peak_month_text <- renderText({
    insights <- selected_year_insights()
    paste(format(insights$peak_month$Month, "%b"), format(round(insights$peak_month$Total, 0), big.mark = ","))
  })

  output$festive_share_text <- renderText({
    insights <- selected_year_insights()
    paste0(round(insights$festive_share * 100, 1), "%")
  })

  output$yearly_note_text <- renderText({
    insights <- selected_year_insights()

    paste(
      insights$festive_note,
      "Highest spend month was",
      format(insights$peak_month$Month, "%B"),
      "with",
      format(round(insights$peak_month$Total, 0), big.mark = ","),
      "spent."
    )
  })

  output$monthly_plot <- renderPlot({
    req(analysis())
    analysis()$p_month
  })

  output$bar_plot <- renderPlot({
    req(analysis())
    analysis()$p_bar
  })

  output$pie_plot <- renderPlot({
    req(analysis())
    analysis()$p_pie
  })

  output$donut_plot <- renderPlot({
    req(analysis())
    analysis()$p_donut
  })

  output$budget_plot <- renderPlot({
    req(analysis())
    analysis()$p_budget
  })

  output$pace_plot <- renderPlot({
    req(analysis())
    analysis()$p_pace
  })

  output$weekday_plot <- renderPlot({
    req(analysis())
    analysis()$p_weekday
  })

  output$year_month_plot <- renderPlot({
    insights <- selected_year_insights()
    plot_yearly_month_bar(insights$year_df)
  })

  output$season_plot <- renderPlot({
    insights <- selected_year_insights()
    plot_seasonal_spending(insights$season_summary)
  })

  output$year_table <- renderTable({
    insights <- selected_year_insights()
    insights$year_df[, c("MonthLabel", "Total", "Quarter", "Season")]
  })

  output$category_table <- renderTable({
    req(analysis())
    analysis()$budget_view$category_summary
  })

  output$forecast_table <- renderTable({
    req(analysis())
    analysis()$pred_tbl
  })
}

shinyApp(ui = ui, server = server)
