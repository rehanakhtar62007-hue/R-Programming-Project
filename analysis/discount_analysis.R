# Reproduces every number in README.md and docs/data_quality_log.md (base R only).
# Run from the repo root:  Rscript analysis/discount_analysis.R [path/to/data.csv]

args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args)) args[1] else "retail_data.csv"
d <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)

as_dmy <- function(x) as.Date(x, format = "%d-%m-%Y")
order_date <- as_dmy(d[["Order Date"]])
ship_date  <- as_dmy(d[["Ship Date"]])
sales_date <- as_dmy(d[["Sales Date"]])
pct <- function(x) sprintf("%.1f%%", 100 * x)
crore <- function(x) sprintf("Rs %.2f crore", x / 1e7)

cat("\n== Data quality ==\n")
cat("Rows:", nrow(d), " Columns:", ncol(d), "\n")
cat("Missing values:", sum(is.na(d) | d == ""), " Duplicate rows:", sum(duplicated(d)), "\n")
cat("Unparsed dates:", sum(is.na(order_date), is.na(ship_date), is.na(sales_date)), "\n")
cat("Order dates:", format(range(order_date)), "\n")
cat("Days to ship:", range(ship_date - order_date), "\n")
cat("Unique customers:", length(unique(d[["Customer ID"]])), "\n")
cat("Unique product IDs:", length(unique(d[["Product ID"]])), "\n")
cat("Year column differs from order year:", pct(mean(d$Year != as.integer(format(order_date, "%Y")))), "\n")
cat("Sales Date before Order Date:", pct(mean(sales_date < order_date)), "\n")
cat("States listed in more than one region:",
    sum(tapply(d$Region, d$State, function(x) length(unique(x))) > 1), "of", length(unique(d$State)), "\n")
cat("Product names built as 'Sub-Category - number':",
    pct(mean(startsWith(d[["Product Name"]], paste0(d[["Sub-Category"]], " - ")) &
             grepl(" - [0-9]+$", d[["Product Name"]]))), "\n")
cat("Loss-making orders:", sum(d$Profit <= 0), "\n")
cat("Correlation of Sales with Quantity:", round(cor(d$Sales, d$Quantity), 4), "\n")
for (col in c("Sales", "Quantity", "Discount")) {
  br <- seq(min(d[[col]]), max(d[[col]]), length.out = 11)
  n <- table(cut(d[[col]], br, include.lowest = TRUE))
  cat(col, "rows per tenth of its range:", range(n), "\n")
}

cat("\n== Totals ==\n")
cat("Sales:", crore(sum(d$Sales)), " Profit:", crore(sum(d$Profit)),
    " Margin:", pct(sum(d$Profit) / sum(d$Sales)), "\n")

cat("Sales by order year:\n")
print(round(tapply(d$Sales, format(order_date, "%Y"), sum) / 1e7, 2))

cat("\n== Discount bands ==\n")
band <- cut(d$Discount, c(-Inf, .1, .2, .3, .4, Inf),
            labels = c("0-10%", "10-20%", "20-30%", "30-40%", "40-50%"))
tab <- data.frame(
  orders    = as.vector(table(band)),
  avg_sales = as.vector(tapply(d$Sales, band, mean)),
  avg_units = as.vector(tapply(d$Quantity, band, mean)),
  margin    = as.vector(tapply(d$Profit, band, sum) / tapply(d$Sales, band, sum)),
  row.names = levels(band)
)
print(transform(tab, avg_sales = round(avg_sales), avg_units = round(avg_units, 2), margin = pct(margin)))

fit <- lm(I(Profit / Sales) ~ Discount, data = d)
slope <- unname(coef(fit)[2])
cat("Margin change per 10 points of discount:", sprintf("%.2f points", slope * 10), "\n")
cat("R-squared:", round(summary(fit)$r.squared, 2), "\n")

cat("\n== Margin range within each dimension ==\n")
for (col in c("Category of Goods", "Sub-Category", "Region", "Outlet Type", "City Type", "Segment", "Ship Mode", "State")) {
  m <- tapply(d$Profit, d[[col]], sum) / tapply(d$Sales, d[[col]], sum)
  cat(sprintf("%-18s %s to %s\n", col, pct(min(m)), pct(max(m))))
}

cat("\n== Scenario: cap discounts at 20% (ASSUMES sales do not change) ==\n")
over <- pmax(d$Discount - 0.20, 0)
gain <- sum(-slope * over * d$Sales)
cat("Orders above the cap:", sum(over > 0), "\n")
cat("Extra profit, 2019-2023:", crore(gain), "=", pct(gain / sum(d$Profit)), "of total profit\n")

cat("\n== Why the elasticity tab is unreliable ==\n")
elasticity <- function(q) {
  price <- d$Sales / (q * (1 - d$Discount))
  unname(coef(lm(log(q) ~ log(price) + d$Discount))[2])
}
set.seed(2026)
cat("Elasticity, real quantities:    ", round(elasticity(d$Quantity), 2), "\n")
cat("Elasticity, quantities shuffled:", round(elasticity(sample(d$Quantity)), 2), "\n")

png("images/discount_margin.png", width = 1200, height = 700, res = 150)
par(mar = c(4.5, 4.5, 3.5, 1))
x <- barplot(100 * tab$margin, names.arg = rownames(tab), col = "#2563EB", border = NA,
             ylim = c(0, 22), xlab = "Discount band", ylab = "Profit margin (%)",
             main = "Higher discounts, lower margin")
text(x, 100 * tab$margin, pct(tab$margin), pos = 3)
invisible(dev.off())
