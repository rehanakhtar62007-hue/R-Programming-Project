# Indian Retail Intelligence Hub

An R Shiny dashboard for analysing Indian retail sales, built for R programming coursework (CIA 3).

**Main finding:** not written up yet. It will be added once the results are checked against the dataset.

## Business questions
1. How are sales and profit distributed, and how do they trend over time?
2. Which products, categories and sub-categories create the most value?
3. Which customers are high-value or at risk (RFM)?
4. How do region, outlet type, discount and shipping relate to profit?
5. Can sales, profit and loss-making orders be predicted?

## What is in the app
| Tab | Methods |
|---|---|
| Overview | KPIs, trends, distributions |
| Product Value | Pareto and ABC, price elasticity |
| Customer RFM | RFM segments, K-means, PCA |
| Operations | Hypothesis tests, two-way ANOVA, anomaly detection |
| Prediction | Holt-Winters, ARIMA, regression, six classifiers |

## Run it
1. Install R and RStudio.
2. Put your CSV next to `app.R` and name it `retail_data.csv`.
3. Open `app.R` and click **Run App**. Missing packages install on first run.

## Data
The dataset (about 100K rows) is not included in this repo.

Required columns: `Order ID`, `Order Date`, `Ship Date`, `Customer ID`, `Product Name`,
`Category of Goods`, `Sub-Category`, `Region`, `Outlet Type`, `Sales`, `Profit`, `Quantity`, `Discount`

## Known limitations
- **Price elasticity is likely biased.** List price is derived as Sales / (Quantity x (1 - Discount)), then Quantity is regressed on it. Quantity sits on both sides, so treat these estimates with caution.
- **Dates** are parsed with several formats at once, so day and month could be swapped for ambiguous values.
- **Some insight text is fixed**, for example the claim that bootstrap intervals confirm the parametric tests. It is not computed from the data.
- Results show association, not cause.
