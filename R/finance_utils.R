library(dplyr)
library(ggplot2)
library(forecast)

prompt_text <- function(message, allow_blank = FALSE, default = NULL) {
  repeat {
    answer <- readline(prompt = message)

    if (answer == "" && !is.null(default)) {
      return(default)
    }

    if (allow_blank || nzchar(trimws(answer))) {
      return(trimws(answer))
    }

    cat("Please enter a value.\n")
  }
}

prompt_numeric <- function(message, allow_zero = TRUE, default = NULL) {
  repeat {
    answer <- readline(prompt = message)

    if (answer == "" && !is.null(default)) {
      return(default)
    }

    value <- suppressWarnings(as.numeric(answer))
    is_valid <- !is.na(value) && (allow_zero || value > 0) && value >= 0

    if (is_valid) {
      return(value)
    }

    cat("Please enter a valid number.\n")
  }
}

build_expense_table <- function(entries) {
  if (length(entries) == 0) {
    stop("No expenses were entered.")
  }

  do.call(
    rbind,
    lapply(entries, function(entry) {
      data.frame(
        Date = as.character(entry$Date),
        Category = entry$Category,
        Amount = entry$Amount,
        Description = entry$Description,
        stringsAsFactors = FALSE
      )
    })
  )
}

collect_category_budgets <- function() {
  cat("\nEnter your category budgets.\n")
  cat("Suggested categories: Rent, Groceries, Food, Transport, Shopping, Bills, Health, Entertainment, Clothes, Other\n")
  cat("Press Enter without typing a category when you are done.\n\n")

  budgets <- c()

  repeat {
    category <- prompt_text("Category name: ", allow_blank = TRUE)

    if (category == "") {
      break
    }

    amount <- prompt_numeric(
      paste0("Budget for ", category, ": "),
      allow_zero = TRUE
    )
    budgets[category] <- amount
    cat("Saved budget for", category, "=", amount, "\n\n")
  }

  budgets
}

collect_expenses_interactively <- function() {
  cat("\nEnter your expenses one by one.\n")
  cat("Press Enter without typing a category when you are done.\n\n")

  entries <- list()
  index <- 1
  default_date <- as.character(Sys.Date())

  repeat {
    category <- prompt_text(
      paste0("Expense ", index, " category: "),
      allow_blank = TRUE
    )

    if (category == "") {
      break
    }

    amount <- prompt_numeric("Amount: ", allow_zero = FALSE)
    description <- prompt_text("Description (optional): ", allow_blank = TRUE, default = "")
    date_text <- prompt_text(
      paste0("Date (YYYY-MM-DD, press Enter for ", default_date, "): "),
      allow_blank = TRUE,
      default = default_date
    )

    expense_date <- as.Date(date_text)
    if (is.na(expense_date)) {
      cat("Invalid date. Using today's date.\n")
      expense_date <- as.Date(default_date)
    }

    entries[[index]] <- list(
      Date = expense_date,
      Category = category,
      Amount = amount,
      Description = description
    )

    cat("Added:", category, "-", amount, "on", as.character(expense_date), "\n\n")
    index <- index + 1
  }

  build_expense_table(entries)
}

load_and_clean_expenses <- function(csv_path) {
  raw <- read.csv(csv_path, stringsAsFactors = FALSE)

  if (!all(c("Date", "Category", "Amount") %in% names(raw))) {
    stop("CSV must contain columns: Date, Category, Amount (Description is optional).")
  }

  cleaned <- raw |>
    mutate(
      Date = as.Date(Date),
      Category = trimws(as.character(Category)),
      Amount = suppressWarnings(as.numeric(Amount))
    ) |>
    filter(!is.na(Date), !is.na(Category), Category != "", !is.na(Amount)) |>
    filter(Amount >= 0)

  cleaned
}

latest_month_in_data <- function(expenses) {
  as.Date(format(max(expenses$Date), "%Y-%m-01"))
}

monthly_spending <- function(expenses) {
  expenses |>
    mutate(Month = as.Date(format(Date, "%Y-%m-01"))) |>
    group_by(Month) |>
    summarise(Total = sum(Amount), .groups = "drop") |>
    arrange(Month)
}

yearly_spending <- function(expenses) {
  expenses |>
    mutate(Year = format(Date, "%Y")) |>
    group_by(Year) |>
    summarise(Total = sum(Amount), .groups = "drop") |>
    arrange(Year)
}

monthly_spending_for_year <- function(expenses, target_year) {
  expenses |>
    mutate(
      Year = format(Date, "%Y"),
      Month = as.Date(format(Date, "%Y-%m-01"))
    ) |>
    filter(Year == as.character(target_year)) |>
    group_by(Month) |>
    summarise(Total = sum(Amount), .groups = "drop") |>
    arrange(Month)
}

category_spending <- function(expenses) {
  expenses |>
    group_by(Category) |>
    summarise(Total = sum(Amount), .groups = "drop") |>
    arrange(desc(Total))
}

daily_spending <- function(expenses) {
  daily <- expenses |>
    group_by(Date) |>
    summarise(Total = sum(Amount), .groups = "drop") |>
    arrange(Date)

  all_days <- tibble(Date = seq(min(daily$Date), max(daily$Date), by = "day"))
  all_days |>
    left_join(daily, by = "Date") |>
    mutate(Total = ifelse(is.na(Total), 0, Total)) |>
    arrange(Date)
}

yearly_insights <- function(expenses, target_year = NULL) {
  if (is.null(target_year)) {
    target_year <- format(max(expenses$Date), "%Y")
  }

  year_df <- monthly_spending_for_year(expenses, target_year)

  if (nrow(year_df) == 0) {
    stop("No expenses found for the selected year.")
  }

  all_months <- tibble(
    Month = seq(as.Date(paste0(target_year, "-01-01")), by = "month", length.out = 12)
  )

  year_df <- all_months |>
    left_join(year_df, by = "Month") |>
    mutate(
      Total = ifelse(is.na(Total), 0, Total),
      MonthLabel = format(Month, "%b"),
      Quarter = paste0("Q", ((as.integer(format(Month, "%m")) - 1) %/% 3) + 1),
      Season = case_when(
        format(Month, "%m") %in% c("03", "04", "05", "06") ~ "Summer",
        format(Month, "%m") %in% c("07", "08") ~ "Monsoon",
        format(Month, "%m") %in% c("09", "10", "11") ~ "Festive",
        TRUE ~ "Winter"
      )
    )

  peak_month <- year_df |>
    slice_max(order_by = Total, n = 1, with_ties = FALSE)

  quiet_month <- year_df |>
    slice_min(order_by = Total, n = 1, with_ties = FALSE)

  season_summary <- year_df |>
    group_by(Season) |>
    summarise(Total = sum(Total), .groups = "drop") |>
    arrange(desc(Total))

  quarter_summary <- year_df |>
    group_by(Quarter) |>
    summarise(Total = sum(Total), .groups = "drop") |>
    arrange(desc(Total))

  festive_total <- season_summary |>
    filter(Season == "Festive") |>
    pull(Total)
  festive_total <- ifelse(length(festive_total) == 0, 0, festive_total)

  yearly_total <- sum(year_df$Total)
  monthly_average <- yearly_total / 12
  festive_share <- ifelse(yearly_total > 0, festive_total / yearly_total, 0)

  festive_note <- if (festive_share >= 0.30) {
    "Festive season spending is noticeably higher than the rest of the year."
  } else if (festive_share >= 0.20) {
    "Festive season contributes a meaningful share of yearly spending."
  } else {
    "Festive season is not the main spending driver this year."
  }

  list(
    target_year = as.character(target_year),
    year_df = year_df,
    year_total = yearly_total,
    monthly_average = monthly_average,
    peak_month = peak_month,
    quiet_month = quiet_month,
    season_summary = season_summary,
    quarter_summary = quarter_summary,
    festive_total = festive_total,
    festive_share = festive_share,
    festive_note = festive_note
  )
}

monthly_expenses_view <- function(expenses, target_month = latest_month_in_data(expenses)) {
  expenses |>
    mutate(Month = as.Date(format(Date, "%Y-%m-01"))) |>
    filter(Month == as.Date(target_month)) |>
    arrange(Date)
}

category_budget_summary <- function(expenses, category_budgets,
                                    monthly_budget_threshold,
                                    target_month = latest_month_in_data(expenses)) {
  month_expenses <- monthly_expenses_view(expenses, target_month)

  actuals <- month_expenses |>
    group_by(Category) |>
    summarise(Actual = sum(Amount), .groups = "drop")

  budgets <- tibble(
    Category = names(category_budgets),
    Budget = as.numeric(category_budgets)
  )

  summary_df <- full_join(budgets, actuals, by = "Category") |>
    mutate(
      Budget = ifelse(is.na(Budget), 0, Budget),
      Actual = ifelse(is.na(Actual), 0, Actual),
      Remaining = Budget - Actual,
      UsagePct = ifelse(Budget > 0, (Actual / Budget) * 100, NA_real_),
      Status = case_when(
        Budget == 0 & Actual > 0 ~ "No budget set",
        Actual > Budget ~ "Over budget",
        Actual >= Budget * 0.85 ~ "Near limit",
        TRUE ~ "Within budget"
      )
    ) |>
    arrange(desc(Actual))

  total_spent <- sum(month_expenses$Amount)
  total_remaining <- monthly_budget_threshold - total_spent
  top_category <- if (nrow(summary_df) > 0) summary_df$Category[[1]] else "None"

  list(
    month = as.Date(target_month),
    month_expenses = month_expenses,
    category_summary = summary_df,
    total_spent = total_spent,
    total_remaining = total_remaining,
    top_category = top_category,
    total_budget = monthly_budget_threshold
  )
}

plot_monthly_trend <- function(monthly_df) {
  ggplot(monthly_df, aes(x = Month, y = Total)) +
    geom_line(linewidth = 1.1, color = "#2C7FB8") +
    geom_point(size = 2.4, color = "#2C7FB8") +
    scale_y_continuous(labels = function(x) format(x, big.mark = ",")) +
    labs(
      title = "Monthly Spending Trend",
      x = "Month",
      y = "Total Spend"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_yearly_month_bar <- function(year_df) {
  ggplot(year_df, aes(x = MonthLabel, y = Total, fill = Season)) +
    geom_col(width = 0.72) +
    scale_fill_manual(values = c(
      Summer = "#F4A261",
      Monsoon = "#3A86FF",
      Festive = "#E76F51",
      Winter = "#2A9D8F"
    )) +
    scale_y_continuous(labels = function(x) format(round(x, 0), big.mark = ",")) +
    labs(
      title = "Yearly Spending by Month",
      subtitle = "Season colors help highlight festive-month spending patterns",
      x = "Month",
      y = "Total Spend",
      fill = "Season"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_seasonal_spending <- function(season_summary) {
  ggplot(season_summary, aes(x = reorder(Season, Total), y = Total, fill = Season)) +
    geom_col(show.legend = FALSE, width = 0.7) +
    coord_flip() +
    scale_fill_manual(values = c(
      Summer = "#F4A261",
      Monsoon = "#3A86FF",
      Festive = "#E76F51",
      Winter = "#2A9D8F"
    )) +
    scale_y_continuous(labels = function(x) format(round(x, 0), big.mark = ",")) +
    labs(
      title = "Season-wise Spending",
      x = NULL,
      y = "Total Spend"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_category_bar <- function(category_df) {
  ggplot(category_df, aes(x = reorder(Category, Total), y = Total, fill = Total)) +
    geom_col(show.legend = FALSE) +
    scale_fill_gradient(low = "#A5D8FF", high = "#0B7285") +
    coord_flip() +
    scale_y_continuous(labels = function(x) format(x, big.mark = ",")) +
    labs(
      title = "Where Your Money Goes",
      x = "Category",
      y = "Total Spend"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_category_pie <- function(category_df, top_n = 8) {
  pie_df <- category_df
  if (nrow(pie_df) > top_n) {
    top <- pie_df[seq_len(top_n), , drop = FALSE]
    rest_total <- sum(pie_df$Total[(top_n + 1):nrow(pie_df)])
    pie_df <- bind_rows(top, tibble(Category = "Other", Total = rest_total))
  }

  pie_df <- pie_df |>
    mutate(
      Share = Total / sum(Total),
      Label = paste0(Category, " (", round(Share * 100), "%)")
    )

  ggplot(pie_df, aes(x = "", y = Total, fill = Label)) +
    geom_col(width = 1, color = "white", linewidth = 0.6) +
    coord_polar(theta = "y") +
    labs(title = "Category Share of Spend", x = NULL, y = NULL, fill = NULL) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      legend.position = "right"
    )
}

plot_budget_vs_actual <- function(category_budget_df) {
  long_df <- rbind(
    data.frame(
      Category = category_budget_df$Category,
      Type = "Budget",
      Value = category_budget_df$Budget
    ),
    data.frame(
      Category = category_budget_df$Category,
      Type = "Actual",
      Value = category_budget_df$Actual
    )
  )

  ggplot(long_df, aes(x = reorder(Category, Value), y = Value, fill = Type)) +
    geom_col(position = "dodge") +
    coord_flip() +
    scale_fill_manual(values = c(Budget = "#74C69D", Actual = "#E76F51")) +
    scale_y_continuous(labels = function(x) format(round(x, 0), big.mark = ",")) +
    labs(
      title = "Budget vs Actual by Category",
      x = "Category",
      y = "Amount"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_budget_pace <- function(month_expenses, monthly_budget_threshold,
                             target_month = latest_month_in_data(month_expenses)) {
  target_month <- as.Date(target_month)
  month_start <- as.Date(format(target_month, "%Y-%m-01"))
  month_end <- seq(month_start, by = "month", length.out = 2)[2] - 1

  all_days <- tibble(Date = seq(month_start, month_end, by = "day"))
  daily_actual <- month_expenses |>
    group_by(Date) |>
    summarise(DailySpend = sum(Amount), .groups = "drop")

  pace_df <- all_days |>
    left_join(daily_actual, by = "Date") |>
    mutate(
      DailySpend = ifelse(is.na(DailySpend), 0, DailySpend),
      CumulativeSpend = cumsum(DailySpend),
      DayNumber = seq_len(n()),
      BudgetPace = (monthly_budget_threshold / n()) * DayNumber
    )

  ggplot(pace_df, aes(x = Date)) +
    geom_col(aes(y = DailySpend), fill = "#CDB4DB", alpha = 0.65) +
    geom_line(aes(y = CumulativeSpend, color = "Cumulative spend"), linewidth = 1.2) +
    geom_line(aes(y = BudgetPace, color = "Ideal budget pace"), linewidth = 1.1, linetype = "dashed") +
    scale_color_manual(values = c(
      "Cumulative spend" = "#023047",
      "Ideal budget pace" = "#2A9D8F"
    )) +
    scale_y_continuous(labels = function(x) format(round(x, 0), big.mark = ",")) +
    labs(
      title = "Daily Spend and Budget Pace",
      x = "Date",
      y = "Amount",
      color = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_weekday_spending <- function(month_expenses) {
  weekday_df <- month_expenses |>
    mutate(Weekday = weekdays(Date)) |>
    group_by(Weekday) |>
    summarise(Total = sum(Amount), .groups = "drop")

  ordered_days <- c(
    "Monday", "Tuesday", "Wednesday", "Thursday",
    "Friday", "Saturday", "Sunday"
  )

  weekday_df$Weekday <- factor(weekday_df$Weekday, levels = ordered_days)

  ggplot(weekday_df, aes(x = Weekday, y = Total, fill = Weekday)) +
    geom_col(show.legend = FALSE) +
    scale_fill_manual(values = c(
      "#577590", "#43AA8B", "#90BE6D", "#F9C74F",
      "#F8961E", "#F3722C", "#F94144"
    )) +
    scale_y_continuous(labels = function(x) format(round(x, 0), big.mark = ",")) +
    labs(
      title = "Spending by Weekday",
      x = NULL,
      y = "Total Spend"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
}

plot_category_share_donut <- function(category_df) {
  pie_df <- category_df |>
    mutate(
      Share = Total / sum(Total),
      Label = paste0(Category, "\n", round(Share * 100), "%")
    )

  ggplot(pie_df, aes(x = 2, y = Total, fill = Category)) +
    geom_col(color = "white", linewidth = 0.7) +
    coord_polar(theta = "y") +
    xlim(0.5, 2.5) +
    theme_void(base_size = 12) +
    labs(title = "Expense Share by Category") +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      legend.position = "right"
    )
}

fit_arima_and_forecast <- function(daily_df, h = 7) {
  y <- ts(daily_df$Total, frequency = 7)
  if (length(y) < 3) {
    avg_value <- mean(as.numeric(y))
    fit <- list(method = "Simple mean fallback")
    fc <- structure(
      list(
        mean = ts(rep(avg_value, h)),
        lower = cbind(`80%` = rep(avg_value, h)),
        upper = cbind(`80%` = rep(avg_value, h))
      ),
      class = "forecast"
    )
    return(list(fit = fit, forecast = fc))
  }

  fit <- auto.arima(y)
  fc <- forecast(fit, h = h)
  list(fit = fit, forecast = fc)
}

forecast_table <- function(daily_df, fc) {
  last_day <- max(daily_df$Date)
  future_dates <- seq(last_day + 1, by = "day", length.out = length(fc$mean))
  tibble(
    Date = future_dates,
    Predicted = as.numeric(fc$mean),
    Lo80 = as.numeric(fc$lower[, "80%"]),
    Hi80 = as.numeric(fc$upper[, "80%"])
  )
}

budget_alert <- function(expenses, monthly_threshold) {
  current_month <- latest_month_in_data(expenses)
  spent_this_month <- expenses |>
    mutate(Month = as.Date(format(Date, "%Y-%m-01"))) |>
    filter(Month == current_month) |>
    summarise(Total = sum(Amount), .groups = "drop") |>
    pull(Total)

  spent_this_month <- ifelse(length(spent_this_month) == 0, 0, spent_this_month)

  list(
    current_month = current_month,
    spent = spent_this_month,
    threshold = monthly_threshold,
    exceeded = spent_this_month > monthly_threshold
  )
}

