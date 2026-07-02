.libPaths(c("C:/Users/JEEVAN HS/OneDrive/Documents/Playground/r-lib", .libPaths()))
source(file.path("R", "finance_utils.R"))

forecast_days <- 7
outputs_dir <- "outputs"

cat("\n================ Personal Expense Manager ================\n")
cat("This run will ask for your budget and expenses,\n")
cat("then generate graphs and summary files automatically.\n")
cat("==========================================================\n")

monthly_budget_threshold <- prompt_numeric(
  "\nEnter your total monthly budget: ",
  allow_zero = FALSE
)

category_budgets <- collect_category_budgets()

if (length(category_budgets) == 0) {
  cat("\nNo category budgets entered. The project will still run with total budget only.\n")
}

raw_expenses <- collect_expenses_interactively()

if (nrow(raw_expenses) == 0) {
  stop("At least one expense is required to continue.")
}

expenses_file <- file.path(outputs_dir, "entered_expenses.csv")
dir.create(outputs_dir, showWarnings = FALSE)
write.csv(raw_expenses, expenses_file, row.names = FALSE)

expenses <- load_and_clean_expenses(expenses_file)
analysis_month <- latest_month_in_data(expenses)

monthly_df <- monthly_spending(expenses)
yearly_df <- yearly_spending(expenses)
category_df <- category_spending(expenses)
daily_df <- daily_spending(expenses)
year_focus <- yearly_insights(expenses)

budget_view <- category_budget_summary(
  expenses,
  category_budgets = category_budgets,
  monthly_budget_threshold = monthly_budget_threshold,
  target_month = analysis_month
)

p_month <- plot_monthly_trend(monthly_df)
ggsave(
  filename = file.path(outputs_dir, "monthly_spending_trend.png"),
  plot = p_month,
  width = 9,
  height = 5,
  dpi = 160
)

p_bar <- plot_category_bar(category_df)
ggsave(
  filename = file.path(outputs_dir, "category_spending_bar.png"),
  plot = p_bar,
  width = 9,
  height = 5.5,
  dpi = 160
)

p_pie <- plot_category_pie(category_df, top_n = 8)
ggsave(
  filename = file.path(outputs_dir, "category_spending_pie.png"),
  plot = p_pie,
  width = 9,
  height = 6,
  dpi = 160
)

p_donut <- plot_category_share_donut(category_df)
ggsave(
  filename = file.path(outputs_dir, "category_share_donut.png"),
  plot = p_donut,
  width = 9,
  height = 6,
  dpi = 160
)

p_budget <- plot_budget_vs_actual(budget_view$category_summary)
ggsave(
  filename = file.path(outputs_dir, "budget_vs_actual.png"),
  plot = p_budget,
  width = 9.5,
  height = 6,
  dpi = 160
)

p_pace <- plot_budget_pace(
  budget_view$month_expenses,
  monthly_budget_threshold = monthly_budget_threshold,
  target_month = analysis_month
)
ggsave(
  filename = file.path(outputs_dir, "daily_budget_pace.png"),
  plot = p_pace,
  width = 10,
  height = 6,
  dpi = 160
)

p_weekday <- plot_weekday_spending(budget_view$month_expenses)
ggsave(
  filename = file.path(outputs_dir, "weekday_spending.png"),
  plot = p_weekday,
  width = 9,
  height = 5.5,
  dpi = 160
)

p_year_month <- plot_yearly_month_bar(year_focus$year_df)
ggsave(
  filename = file.path(outputs_dir, "yearly_spending_by_month.png"),
  plot = p_year_month,
  width = 10,
  height = 5.8,
  dpi = 160
)

p_season <- plot_seasonal_spending(year_focus$season_summary)
ggsave(
  filename = file.path(outputs_dir, "seasonal_spending.png"),
  plot = p_season,
  width = 9,
  height = 5.5,
  dpi = 160
)

model <- fit_arima_and_forecast(daily_df, h = forecast_days)
fc <- model$forecast
pred_tbl <- forecast_table(daily_df, fc)

write.csv(
  budget_view$category_summary,
  file.path(outputs_dir, "category_budget_summary.csv"),
  row.names = FALSE
)
write.csv(
  year_focus$year_df,
  file.path(outputs_dir, "yearly_spending_summary.csv"),
  row.names = FALSE
)
write.csv(
  pred_tbl,
  file.path(outputs_dir, "next_7_days_forecast.csv"),
  row.names = FALSE
)

png(
  filename = file.path(outputs_dir, "next_7_days_forecast_plot.png"),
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

cat("\n================ Summary ================\n")
cat("Analysis month:", format(alert$current_month, "%Y-%m"), "\n")
cat("Total monthly budget:", monthly_budget_threshold, "\n")
cat("Spent this month:", round(alert$spent, 2), "\n")
cat("Remaining budget:", round(monthly_budget_threshold - alert$spent, 2), "\n")
cat("Top category:", budget_view$top_category, "\n")
cat("Yearly spend:", round(year_focus$year_total, 2), "\n")
cat("Highest spend month:", format(year_focus$peak_month$Month, "%B"), "-", round(year_focus$peak_month$Total, 2), "\n")
cat("Festive season share:", round(year_focus$festive_share * 100, 1), "%\n")
cat("Yearly note:", year_focus$festive_note, "\n")

if (alert$exceeded) {
  cat("Budget status: Over budget\n")
} else {
  cat("Budget status: Within budget\n")
}

cat("\nCategory summary:\n")
print(budget_view$category_summary)

cat("\nYearly month summary:\n")
print(year_focus$year_df[, c("MonthLabel", "Total", "Quarter", "Season")])

cat("\nForecast for next", forecast_days, "days:\n")
print(pred_tbl)

cat("\nForecast model:\n")
if (!is.null(model$fit$method)) {
  cat(model$fit$method, "\n")
} else {
  print(summary(model$fit))
}

cat("\nSaved files in outputs/ folder:\n")
cat("- entered_expenses.csv\n")
cat("- category_budget_summary.csv\n")
cat("- monthly_spending_trend.png\n")
cat("- category_spending_bar.png\n")
cat("- category_spending_pie.png\n")
cat("- category_share_donut.png\n")
cat("- budget_vs_actual.png\n")
cat("- daily_budget_pace.png\n")
cat("- weekday_spending.png\n")
cat("- yearly_spending_by_month.png\n")
cat("- seasonal_spending.png\n")
cat("- yearly_spending_summary.csv\n")
cat("- next_7_days_forecast.csv\n")
cat("- next_7_days_forecast_plot.png\n")
