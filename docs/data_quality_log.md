# Data-quality log

Dataset: 100,000 rows, 25 columns, orders from 1 Jan 2019 to 31 Dec 2023.
All results below come from `analysis/discount_analysis.R`.

## Passed
| Check | Result |
|---|---|
| Missing values | 0 |
| Duplicate rows | 0 |
| Dates that fail to parse | 0 |
| Days from order to shipping | 1 to 7 |

## Problems found
| Check | Result | Effect | Handling |
|---|---|---|---|
| `Year` vs year of `Order Date` | Differs in 80.0% of rows | `Year` is unreliable | Year is taken from `Order Date` |
| `Sales Date` vs `Order Date` | Sale is before the order in 49.9% of rows | `Sales Date` is unreliable | Not used |
| State to region | 10 of 10 states appear in more than one region | Region or state comparisons mean little | No recommendation by region |
| Customer IDs | 100,000 unique in 100,000 rows | No repeat purchases | RFM frequency ignored as evidence |
| Product IDs | 100,000 unique in 100,000 rows | No product history | No product-level recommendation |
| Product names | 100% are "Sub-Category - number" | Names add no information | Grouped by sub-category |
| Loss-making orders | 0 | Loss prediction is impossible | App predicts high vs low margin instead |

## Signs the data is synthetic
- Sales, quantity and discount are spread almost evenly across their ranges.
- Sales has no relationship with quantity (correlation -0.0022).
- Margin is nearly identical across every category, region and segment.
- The problems in the table above are unlikely in real sales records.

This is an inference from the data, not a confirmed fact about its source.

## Open questions
- Where the dataset came from and under what licence.
- Whether `Sales` is before or after discount.
