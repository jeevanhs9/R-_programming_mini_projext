.libPaths(c("C:/Users/JEEVAN HS/OneDrive/Documents/Playground/r-lib", .libPaths()))
source(file.path("R", "finance_utils.R"))

forecast_days <- 7
outputs_dir <- "outputs"
dir.create(outputs_dir, showWarnings = FALSE)

monthly_budget_threshold <- 20000
category_budgets <- c(
  rent = 5000,
  food = 5000,
  savings = 3000,
  travling = 2000,
  groceries = 3000,
  clothes = 1500,
  entertainment = 1500
)

demo_expenses <- data.frame(
  Date = c(
    "2026-05-01", "2026-05-02", "2026-05-02", "2026-05-03", "2026-05-04",
    "2026-05-05", "2026-05-06", "2026-05-07", "2026-05-08", "2026-05-09"
  ),
  Category = c(
    "rent", "food", "food", "groceries", "travling",
    "clothes", "entertainment", "groceries", "food", "travling"
  ),
  Amount = c(8000, 250, 300, 1200, 350, 900, 600, 850, 450, 200),
  Description = c(
    "house rent", "breakfast", "lunch", "weekly shopping", "bus and auto",
    "shirt and jeans", "movie", "vegetables", "dinner", "metro"
  ),
  stringsAsFactors = FALSE
)

demo_file <- file.path(outputs_dir, "demo_entered_expenses.csv")
write.csv(demo_expenses, demo_file, row.names = FALSE)

expenses <- load_and_clean_expenses(demo_file)
analysis_month <- latest_month_in_data(expenses)

monthly_df <- monthly_spending(expenses)
category_df <- category_spending(expenses)
daily_df <- daily_spending(expenses)

budget_view <- category_budget_summary(
  expenses,
  category_budgets = category_budgets,
  monthly_budget_threshold = monthly_budget_threshold,
  target_month = analysis_month
)

p_month <- plot_monthly_trend(monthly_df)
print(p_month)
ggsave(file.path(outputs_dir, "demo_monthly_spending_trend.png"), p_month,
       width = 9, height = 5, dpi = 160)

p_bar <- plot_category_bar(category_df)
print(p_bar)
ggsave(file.path(outputs_dir, "demo_category_spending_bar.png"), p_bar,
       width = 9, height = 5.5, dpi = 160)

p_pie <- plot_category_pie(category_df, top_n = 8)
print(p_pie)
ggsave(file.path(outputs_dir, "demo_category_spending_pie.png"), p_pie,
       width = 9, height = 6, dpi = 160)

p_donut <- plot_category_share_donut(category_df)
print(p_donut)
ggsave(file.path(outputs_dir, "demo_category_share_donut.png"), p_donut,
       width = 9, height = 6, dpi = 160)

p_budget <- plot_budget_vs_actual(budget_view$category_summary)
print(p_budget)
ggsave(file.path(outputs_dir, "demo_budget_vs_actual.png"), p_budget,
       width = 9.5, height = 6, dpi = 160)

p_pace <- plot_budget_pace(
  budget_view$month_expenses,
  monthly_budget_threshold = monthly_budget_threshold,
  target_month = analysis_month
)
print(p_pace)
ggsave(file.path(outputs_dir, "demo_daily_budget_pace.png"), p_pace,
       width = 10, height = 6, dpi = 160)

p_weekday <- plot_weekday_spending(budget_view$month_expenses)
print(p_weekday)
ggsave(file.path(outputs_dir, "demo_weekday_spending.png"), p_weekday,
       width = 9, height = 5.5, dpi = 160)

model <- fit_arima_and_forecast(daily_df, h = forecast_days)
fc <- model$forecast
pred_tbl <- forecast_table(daily_df, fc)

write.csv(
  budget_view$category_summary,
  file.path(outputs_dir, "demo_category_budget_summary.csv"),
  row.names = FALSE
)
write.csv(
  pred_tbl,
  file.path(outputs_dir, "demo_next_7_days_forecast.csv"),
  row.names = FALSE
)

png(
  filename = file.path(outputs_dir, "demo_next_7_days_forecast_plot.png"),
  width = 1200,
  height = 650,
  res = 150
)
plot(
  fc,
  main = paste0("Next ", forecast_days, " Days Expense Forecast"),
  xlab = "Time",
  ylab = "Daily Spend"
)
dev.off()

alert <- budget_alert(expenses, monthly_budget_threshold)

cat("\n=========== Demo Summary ===========\n")
cat("Month:", format(alert$current_month, "%Y-%m"), "\n")
cat("Total budget:", monthly_budget_threshold, "\n")
cat("Spent:", round(alert$spent, 2), "\n")
cat("Remaining:", round(monthly_budget_threshold - alert$spent, 2), "\n")
cat("Top category:", budget_view$top_category, "\n")
cat("Budget status:", if (alert$exceeded) "Over budget" else "Within budget", "\n")
cat("\nCategory summary:\n")
print(budget_view$category_summary)
cat("\nForecast:\n")
print(pred_tbl)
cat("\nDemo files saved in outputs/ with `demo_` prefix.\n")
