# ============================================================
# INDIAN RETAIL INTELLIGENCE HUB — R CIA 3
# Complete app: paste this ENTIRE file into app.R and click "Run App".
#
# DATASET LOADS AUTOMATICALLY — the app opens straight on the Overview dashboard.
#   It looks for your CSV in this order:
#     1. DATA_FILE below (put a full path there to be 100% sure)
#     2. retail_data.csv / any *retail*.csv next to app.R
#     3. any *retail*.csv in Downloads, Desktop or Documents
#   Only if nothing is found does a file picker appear — ONCE. The chosen path
#   is remembered, so you are never asked again.
# ============================================================

options(shiny.maxRequestSize = 100 * 1024^2)

DATA_FILE <- "retail_data.csv"   # <- or a full path, e.g. "C:/Users/you/Desktop/Indian_Retail.csv"

packages <- c(
  "shiny", "bslib", "dplyr", "plotly",
  "DT", "scales", "lubridate", "forcats",
  "randomForest", "rpart", "MASS", "nnet", "class", "cluster"
)

missing <- packages[!packages %in% rownames(installed.packages())]

if (length(missing) > 0) {
  install.packages(missing, dependencies = TRUE)
}

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(DT)
library(scales)
library(lubridate)
library(forcats)
library(randomForest)
library(rpart)
# MASS, nnet, class and cluster are called with pkg:: so they never mask dplyr::select()

REMEMBERED_PATH_FILE <- file.path(path.expand("~"), ".retail_hub_dataset_path")

find_data_file <- function() {
  if (file.exists(DATA_FILE)) return(normalizePath(DATA_FILE))
  if (file.exists(REMEMBERED_PATH_FILE)) {
    p <- trimws(readLines(REMEMBERED_PATH_FILE, n = 1, warn = FALSE))
    if (length(p) == 1 && file.exists(p)) return(p)
  }
  pick <- function(dir, any_csv = FALSE) {
    if (!dir.exists(dir)) return(NULL)
    csvs <- list.files(dir, pattern = "\\.csv$", ignore.case = TRUE, full.names = TRUE)
    pref <- csvs[grepl("retail", basename(csvs), ignore.case = TRUE)]
    if (length(pref) > 0) return(pref[1])
    if (any_csv && length(csvs) > 0) return(csvs[1])
    NULL
  }
  hit <- pick(getwd(), any_csv = TRUE)
  if (!is.null(hit)) return(normalizePath(hit))
  home <- path.expand("~")
  for (dir in file.path(home, c("Downloads", "Desktop", "Documents", "OneDrive/Desktop", "OneDrive/Documents"))) {
    hit <- pick(dir)
    if (!is.null(hit)) return(normalizePath(hit))
  }
  NULL
}

# Resolved ONCE at start-up, before the dashboard opens
RETAIL_PATH <- find_data_file()
if (is.null(RETAIL_PATH) && interactive()) {
  message("Retail dataset not found automatically - please choose the CSV once (it will be remembered).")
  RETAIL_PATH <- tryCatch(normalizePath(file.choose()), error = function(e) NULL)
  if (!is.null(RETAIL_PATH)) try(writeLines(RETAIL_PATH, REMEMBERED_PATH_FILE), silent = TRUE)
}
if (is.null(RETAIL_PATH)) {
  stop("Retail CSV not found. Put it next to app.R as retail_data.csv, or set DATA_FILE to its full path.")
}

# -------------------- COLOURS --------------------
bg <- "#080B27"
panel <- "#12163A"
border <- "#303771"
text <- "#F2F4FF"
muted <- "#A6AED6"

purple <- "#A855F7"
blue <- "#3B82F6"
cyan <- "#22D3EE"
green <- "#44E6A8"
orange <- "#FFB347"
red <- "#FF6B81"

# -------------------- HELPERS --------------------
money <- function(x) {
  paste0("₹", scales::comma(round(x, 0)))
}

dark_plot <- function(plot) {
  plot |>
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(color = text),
      hoverlabel = list(
        bgcolor = "#252B61",
        bordercolor = purple,
        font = list(color = "white")
      )
    )
}

card <- function(title, ...) {
  div(
    class = "chart-card",
    h4(title),
    ...
  )
}

kpi <- function(title, output_id, colour, subtitle) {
  div(
    class = "kpi-card",
    style = paste0("background:", colour, ";"),
    div(class = "kpi-title", title),
    div(class = "kpi-value", textOutput(output_id)),
    div(class = "kpi-subtitle", subtitle)
  )
}


violet <- "#8B5CF6"
pink   <- "#F472B6"

stat_css <- tags$style(HTML("
  pre { background:#0D1030 !important; color:#DDE3FF !important;
        border:1px solid #303771 !important; border-radius:12px;
        padding:14px; font-size:12px; max-height:430px; overflow:auto; }
  .nav-pills .nav-link { color:#CBD0EF; border-radius:10px; margin-right:6px; }
  .nav-pills .nav-link.active { background:#A855F7 !important; color:#fff !important; }
  .hint { color:#A6AED6; font-size:12px; margin-top:8px; line-height:1.4; }
  .btn-train { background:#A855F7; border:none; color:white; width:100%;
               font-weight:600; margin-top:8px; }
  .control-label { color:#DDE3FF; }
"))

vline <- function(x, colour = "#FFB347") {
  list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = 1, yref = "paper",
       line = list(color = colour, width = 2, dash = "dash"))
}

hline <- function(y, colour = "#FFB347") {
  list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = y, y1 = y,
       line = list(color = colour, width = 2, dash = "dash"))
}

fmt_p <- function(p) {
  ifelse(is.na(p), "NA", ifelse(p < 0.0001, "<0.0001", formatC(p, format = "f", digits = 4)))
}

# ---------- hypothesis-testing helpers ----------
mk_row <- function(test, h0, stat, p, eff = NA, eff_label = "") {
  data.frame(
    Test = test, Null_Hypothesis = h0,
    Statistic = round(as.numeric(stat), 3),
    P_Value = as.numeric(p),
    Effect_Size = round(as.numeric(eff), 3),
    Effect_Measure = eff_label,
    stringsAsFactors = FALSE
  )
}

cohens_d <- function(x, y) {
  nx <- length(x); ny <- length(y)
  sp <- sqrt(((nx - 1) * var(x) + (ny - 1) * var(y)) / (nx + ny - 2))
  (mean(x) - mean(y)) / sp
}

cramers_v <- function(tab) {
  chi <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  sqrt(as.numeric(chi) / (sum(tab) * (min(dim(tab)) - 1)))
}

# Brown-Forsythe (median-centred Levene) test for equal variances
levene_test <- function(y, g) {
  g <- factor(g)
  z <- abs(y - ave(y, g, FUN = median))
  a <- anova(lm(z ~ g))
  list(stat = a$`F value`[1], p = a$`Pr(>F)`[1])
}

run_hypothesis_tests <- function(d) {
  rows <- list()
  add <- function(r) if (!is.null(r)) rows[[length(rows) + 1]] <<- r
  tryrow <- function(expr) add(tryCatch(expr, error = function(e) NULL))

  set.seed(2026)
  samp <- function(x, n = 5000) {
    x <- x[is.finite(x)]
    if (length(x) > n) sample(x, n) else x
  }
  skew <- function(x) mean((x - mean(x))^3) / sd(x)^3

  # ---- Normality ----
  tryrow({
    x <- samp(d$Sales); res <- shapiro.test(x)
    mk_row("Shapiro-Wilk · Sales", "Sales follow a normal distribution",
           res$statistic, res$p.value, skew(x), "Skewness")
  })
  tryrow({
    x <- samp(d$Profit); res <- shapiro.test(x)
    mk_row("Shapiro-Wilk · Profit", "Profit follows a normal distribution",
           res$statistic, res$p.value, skew(x), "Skewness")
  })

  # ---- Location tests ----
  tryrow({
    x <- d$Profit[is.finite(d$Profit)]; res <- t.test(x, mu = 0)
    mk_row("One-sample t · Profit", "Mean profit per transaction = ₹0",
           res$statistic, res$p.value, mean(x) / sd(x), "Cohen's d")
  })
  tryrow({
    x <- d$Profit[is.finite(d$Profit)]
    res <- suppressWarnings(wilcox.test(x, mu = 0))
    z <- abs(qnorm(max(res$p.value, 1e-300) / 2))
    mk_row("Wilcoxon signed-rank · Profit", "Median profit per transaction = ₹0",
           res$statistic, res$p.value, z / sqrt(length(x)), "Effect r")
  })

  # ---- Association ----
  tryrow({
    ok <- is.finite(d$Sales) & is.finite(d$Profit)
    res <- cor.test(d$Sales[ok], d$Profit[ok])
    mk_row("Pearson correlation · Sales vs Profit", "Correlation between Sales and Profit = 0",
           res$statistic, res$p.value, unname(res$estimate), "Pearson r")
  })
  tryrow({
    ok <- is.finite(d$Discount) & is.finite(d$Profit)
    res <- suppressWarnings(cor.test(d$Discount[ok], d$Profit[ok], method = "spearman", exact = FALSE))
    mk_row("Spearman correlation · Discount vs Profit", "Rank correlation between Discount and Profit = 0",
           res$statistic, res$p.value, unname(res$estimate), "Spearman rho")
  })

  # ---- Discounted vs non-discounted orders ----
  ok_d <- is.finite(d$Discount) & is.finite(d$Profit)
  a_d <- d$Profit[ok_d & d$Discount > 0]
  b_d <- d$Profit[ok_d & d$Discount == 0]

  tryrow({
    stopifnot(length(a_d) > 2, length(b_d) > 2)
    res <- t.test(a_d, b_d)
    mk_row("Welch t-test · Profit by discount", "Mean profit is equal for discounted and non-discounted orders",
           res$statistic, res$p.value, cohens_d(a_d, b_d), "Cohen's d")
  })
  tryrow({
    stopifnot(length(a_d) > 2, length(b_d) > 2)
    res <- suppressWarnings(wilcox.test(a_d, b_d))
    z <- abs(qnorm(max(res$p.value, 1e-300) / 2))
    mk_row("Mann-Whitney U · Profit by discount", "Profit distributions are identical for discounted and non-discounted orders",
           res$statistic, res$p.value, z / sqrt(length(a_d) + length(b_d)), "Effect r")
  })
  tryrow({
    stopifnot(length(a_d) > 2, length(b_d) > 2)
    res <- suppressWarnings(ks.test(a_d, b_d))
    mk_row("Kolmogorov-Smirnov · Profit by discount", "Both groups share the same profit distribution",
           res$statistic, res$p.value, unname(res$statistic), "KS distance D")
  })

  # ---- Group comparisons ----
  anova_row <- function(label, h0, y, g) tryrow({
    ok <- is.finite(y) & !is.na(g)
    df <- data.frame(y = y[ok], g = factor(g[ok]))
    stopifnot(nlevels(df$g) >= 2)
    a <- summary(aov(y ~ g, data = df))[[1]]
    mk_row(label, h0, a$`F value`[1], a$`Pr(>F)`[1],
           a$`Sum Sq`[1] / sum(a$`Sum Sq`), "Eta-squared")
  })
  anova_row("ANOVA · Sales by Category", "Mean sales are equal across categories", d$Sales, d$Category)
  anova_row("ANOVA · Profit by Region", "Mean profit is equal across regions", d$Profit, d$Region)

  tryrow({
    ok <- is.finite(d$Profit) & !is.na(d$Category)
    df <- data.frame(y = d$Profit[ok], g = factor(d$Category[ok]))
    k <- nlevels(df$g); n <- nrow(df); stopifnot(k >= 2)
    res <- kruskal.test(y ~ g, data = df)
    mk_row("Kruskal-Wallis · Profit by Category", "Profit distributions are equal across categories",
           res$statistic, res$p.value, (res$statistic - k + 1) / (n - k), "Epsilon-squared")
  })
  tryrow({
    ok <- is.finite(d$Profit) & !is.na(d$Category)
    lv <- levene_test(d$Profit[ok], d$Category[ok])
    mk_row("Brown-Forsythe · Profit by Category", "Profit variance is equal across categories",
           lv$stat, lv$p, NA, "")
  })

  # ---- Independence (chi-square) ----
  chi_row <- function(v, label) tryrow({
    ok <- !is.na(d[[v]]) & !is.na(d$Profitable)
    tab <- table(as.character(d[[v]][ok]), as.character(d$Profitable[ok]))
    stopifnot(all(dim(tab) >= 2))
    res <- suppressWarnings(chisq.test(tab))
    mk_row(label, paste0("Profitability is independent of ", v),
           res$statistic, res$p.value, cramers_v(tab), "Cramér's V")
  })
  chi_row("Category", "Chi-square · Category × Profitability")
  chi_row("Region",   "Chi-square · Region × Profitability")
  chi_row("Outlet",   "Chi-square · Outlet × Profitability")

  # ---- Extra robustness tests ----
  tryrow({
    ok <- is.finite(d$Profit) & !is.na(d$Category)
    stopifnot(length(unique(d$Category[ok])) >= 2)
    res <- oneway.test(y ~ g, data = data.frame(y = d$Profit[ok], g = factor(d$Category[ok])), var.equal = FALSE)
    mk_row("Welch ANOVA · Profit by Category", "Mean profit is equal across categories (unequal variances allowed)",
           res$statistic, res$p.value, NA, "")
  })
  tryrow({
    ok <- is.finite(d$Profit) & !is.na(d$Region)
    stopifnot(length(unique(d$Region[ok])) >= 2)
    res <- fligner.test(d$Profit[ok], factor(d$Region[ok]))
    mk_row("Fligner-Killeen · Profit by Region", "Profit variance is equal across regions",
           res$statistic, res$p.value, NA, "")
  })
  tryrow({
    ok <- is.finite(d$Shipping_Days) & is.finite(d$Profit)
    stopifnot(sum(ok) > 10)
    res <- suppressWarnings(cor.test(d$Shipping_Days[ok], d$Profit[ok], method = "spearman", exact = FALSE))
    mk_row("Spearman correlation · Shipping days vs Profit", "Rank correlation between Shipping days and Profit = 0",
           res$statistic, res$p.value, unname(res$estimate), "Spearman rho")
  })

  # ---- Proportion ----
  tryrow({
    ok <- !is.na(d$Profitable)
    x <- sum(d$Profitable[ok] == "Profit"); n <- sum(ok)
    res <- prop.test(x, n, p = 0.5)
    mk_row("Proportion test · Profitable share", "Share of profitable transactions = 50%",
           res$statistic, res$p.value, x / n, "Observed share")
  })

  if (length(rows) == 0) return(NULL)
  out <- do.call(rbind, rows)
  out$Adj_P_Holm <- p.adjust(out$P_Value, method = "holm")
  out
}

# ---------- regression helpers ----------
fit_metrics <- function(y, fitted, p) {
  res <- y - fitted
  n <- length(y)
  r2 <- 1 - sum(res^2) / sum((y - mean(y))^2)
  list(
    r2 = r2,
    adj = 1 - (1 - r2) * (n - 1) / max(n - p - 1, 1),
    rmse = sqrt(mean(res^2)),
    mae = mean(abs(res))
  )
}

cv_rmse <- function(formula, data, type, k = 5) {
  set.seed(42)
  idx <- sample(rep(seq_len(k), length.out = nrow(data)))
  errs <- vapply(seq_len(k), function(i) {
    tr <- data[idx != i, ]; te <- data[idx == i, ]
    m <- tryCatch(refit_model(type, formula, tr), error = function(e) NULL)
    p <- tryCatch(as.numeric(predict(m, te, type = "response")), error = function(e) rep(NA_real_, nrow(te)))
    sqrt(mean((te$Y - p)^2, na.rm = TRUE))
  }, numeric(1))
  mean(errs, na.rm = TRUE)
}

vif_table <- function(df, vars) {
  nums <- vars[vapply(vars, function(v) is.numeric(df[[v]]), logical(1))]
  if (length(nums) == 0 || length(vars) < 2) return(NULL)
  data.frame(
    Variable = nums,
    VIF = vapply(nums, function(v) {
      others <- setdiff(vars, v)
      r2 <- summary(lm(reformulate(others, response = v), data = df))$r.squared
      1 / (1 - r2)
    }, numeric(1)),
    stringsAsFactors = FALSE
  )
}

usable_vars <- function(d, candidates) {
  candidates[vapply(candidates, function(v) {
    x <- d[[v]]
    if (is.null(x) || mean(!is.na(x)) < 0.6) return(FALSE)
    if (is.numeric(x)) isTRUE(sd(x, na.rm = TRUE) > 0) else length(unique(x[!is.na(x)])) > 1
  }, logical(1))]
}

# ---------- machine-learning helpers ----------
class_metrics <- function(actual, prob, cutoff = 0.5) {
  pred <- ifelse(prob >= cutoff, "Profit", "Loss")
  tp <- sum(pred == "Profit" & actual == "Profit")
  tn <- sum(pred == "Loss"   & actual == "Loss")
  fp <- sum(pred == "Profit" & actual == "Loss")
  fn <- sum(pred == "Loss"   & actual == "Profit")
  prec <- if (tp + fp == 0) NA_real_ else tp / (tp + fp)
  rec  <- if (tp + fn == 0) NA_real_ else tp / (tp + fn)
  f1   <- if (is.na(prec) || is.na(rec) || prec + rec == 0) NA_real_ else 2 * prec * rec / (prec + rec)
  list(acc = (tp + tn) / length(actual), prec = prec, rec = rec, f1 = f1)
}

auc_calc <- function(actual, prob) {
  pos <- prob[actual == "Profit"]; neg <- prob[actual == "Loss"]
  if (length(pos) == 0 || length(neg) == 0) return(NA_real_)
  r <- rank(c(pos, neg))
  (sum(r[seq_along(pos)]) - length(pos) * (length(pos) + 1) / 2) / (length(pos) * length(neg))
}

roc_points <- function(actual, prob) {
  pos <- prob[actual == "Profit"]; neg <- prob[actual == "Loss"]
  th <- c(Inf, sort(unique(quantile(prob, probs = seq(0, 1, length.out = 201))), decreasing = TRUE), -Inf)
  data.frame(
    FPR = vapply(th, function(t) mean(neg >= t), numeric(1)),
    TPR = vapply(th, function(t) mean(pos >= t), numeric(1))
  )
}

reg_scores <- function(actual, pred) {
  c(RMSE = sqrt(mean((actual - pred)^2)),
    MAE  = mean(abs(actual - pred)),
    R2   = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2))
}

gini_coef <- function(x) {
  x <- sort(x[is.finite(x) & x >= 0]); n <- length(x)
  if (n < 2 || sum(x) == 0) return(NA_real_)
  (2 * sum(seq_len(n) * x)) / (n * sum(x)) - (n + 1) / n
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || all(is.na(a))) b else a

# ---------- KPI gradients ----------
g1 <- "linear-gradient(135deg,#4A267A,#7C3AED)"
g2 <- "linear-gradient(135deg,#174F91,#2563EB)"
g3 <- "linear-gradient(135deg,#0B6A74,#0891B2)"
g4 <- "linear-gradient(135deg,#71404E,#BE3758)"

# ---------- clustering helpers ----------
adj_rand <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  if (n < 2) return(NA_real_)
  s  <- sum(choose(tab, 2))
  ra <- sum(choose(rowSums(tab), 2)); cb <- sum(choose(colSums(tab), 2))
  e  <- ra * cb / choose(n, 2); mx <- (ra + cb) / 2
  if (mx == e) return(NA_real_)
  (s - e) / (mx - e)
}

calinski <- function(fit, n) {
  k <- length(fit$size)
  if (k < 2 || n <= k) return(NA_real_)
  (fit$betweenss / (k - 1)) / (fit$tot.withinss / (n - k))
}

dendro_segments <- function(hc) {
  n <- length(hc$order)
  leafx <- match(seq_len(n), hc$order)
  nodex <- numeric(n - 1)
  getx <- function(j) if (j < 0) leafx[-j] else nodex[j]
  gety <- function(j) if (j < 0) 0 else hc$height[j]
  segs <- vector("list", n - 1)
  for (i in seq_len(n - 1)) {
    a <- hc$merge[i, 1]; b <- hc$merge[i, 2]
    xa <- getx(a); xb <- getx(b); h <- hc$height[i]
    nodex[i] <- (xa + xb) / 2
    segs[[i]] <- data.frame(x = c(xa, xa, xb, xb, NA), y = c(gety(a), h, h, gety(b), NA))
  }
  do.call(rbind, segs)
}

# ---------- PCA adequacy ----------
kmo_bartlett <- function(x) {
  R <- cor(x); p <- ncol(R); n <- nrow(x)
  kmo <- tryCatch({
    Ri <- solve(R)
    P <- -Ri / sqrt(outer(diag(Ri), diag(Ri)))
    off <- row(R) != col(R)
    sum(R[off]^2) / (sum(R[off]^2) + sum(P[off]^2))
  }, error = function(e) NA_real_)
  chi <- -(n - 1 - (2 * p + 5) / 6) * log(max(det(R), 1e-300))
  df <- p * (p - 1) / 2
  list(kmo = kmo, chi = chi, df = df, p = pchisq(chi, df, lower.tail = FALSE))
}

# ---------- model-matrix helper for ML (dummy-coded, train-scaled) ----------
scaled_mm <- function(df_x, train_idx) {
  mm <- model.matrix(~ ., data = df_x)[, -1, drop = FALSE]
  mu <- colMeans(mm[train_idx, , drop = FALSE])
  s <- apply(mm[train_idx, , drop = FALSE], 2, sd)
  s[!is.finite(s) | s == 0] <- 1
  z <- sweep(sweep(mm, 2, mu, "-"), 2, s, "/")
  list(train = z[train_idx, , drop = FALSE], test = z[-train_idx, , drop = FALSE])
}

# Fits six classifiers and returns P(Profit) for the test rows
classifier_probs <- function(train, test, Xtr, Xte, ntree = 150) {
  y <- train$Profitable
  base <- mean(y == "Profit")
  safe <- function(expr) tryCatch({
    v <- as.numeric(expr)
    if (length(v) != nrow(test)) stop("length")
    pmin(pmax(v, 0), 1)
  }, error = function(e) rep(base, nrow(test)))

  glm_fit  <- tryCatch(suppressWarnings(glm(Profitable ~ ., data = train, family = binomial)),
                       error = function(e) NULL)
  tree_fit <- tryCatch(rpart(Profitable ~ ., data = train, method = "class",
                             control = rpart.control(cp = 0.005, maxdepth = 5)),
                       error = function(e) NULL)
  rf_fit   <- tryCatch(randomForest(Profitable ~ ., data = train, ntree = ntree, importance = TRUE),
                       error = function(e) NULL)

  lda_cols <- apply(Xtr, 2, function(cl) all(tapply(cl, y, sd) > 1e-8, na.rm = TRUE))
  lda_fit  <- tryCatch(suppressWarnings(MASS::lda(Xtr[, lda_cols, drop = FALSE], grouping = y)),
                       error = function(e) NULL)
  nn_fit   <- tryCatch({
    set.seed(1)
    nnet::nnet(Xtr, as.numeric(y == "Profit"), size = 5, decay = 0.01,
               maxit = 300, entropy = TRUE, trace = FALSE)
  }, error = function(e) NULL)

  k <- max(5, min(25, round(sqrt(nrow(Xtr)) / 2)))

  probs <- list(
    "Logistic Regression" = safe(suppressWarnings(predict(glm_fit, test, type = "response"))),
    "LDA" = safe(predict(lda_fit, Xte[, lda_cols, drop = FALSE])$posterior[, "Profit"]),
    "Decision Tree" = if (is.null(tree_fit)) NULL else safe(predict(tree_fit, test, type = "prob")[, "Profit"]),
    "Random Forest" = if (is.null(rf_fit)) NULL else safe(predict(rf_fit, test, type = "prob")[, "Profit"]),
    "Neural Network" = safe(predict(nn_fit, Xte)),
    "k-Nearest Neighbours" = safe({
      set.seed(3)  # tiny jitter breaks the exact ties created by dummy-coded categories
      jit <- function(M) M + matrix(rnorm(length(M), sd = 1e-6), nrow(M))
      kn <- class::knn(jit(Xtr), jit(Xte), cl = y, k = k, prob = TRUE)
      pr <- attr(kn, "prob")
      ifelse(kn == "Profit", pr, 1 - pr)
    })
  )
  probs <- probs[!vapply(probs, is.null, logical(1))]
  list(probs = probs, models = list(glm = glm_fit, tree = tree_fit, rf = rf_fit), k = k)
}

cv_auc <- function(df, vars, seed, k = 5, max_n = 2000) {
  set.seed(seed)
  if (nrow(df) > max_n) df <- df[sample(nrow(df), max_n), ]
  folds <- sample(rep(seq_len(k), length.out = nrow(df)))
  res <- lapply(seq_len(k), function(i) {
    tr_idx <- which(folds != i)
    tr <- df[tr_idx, ]; te <- df[-tr_idx, ]
    if (length(unique(tr$Profitable)) < 2 || length(unique(te$Profitable)) < 2) return(NULL)
    X <- scaled_mm(df[, vars, drop = FALSE], tr_idx)
    cp <- classifier_probs(tr, te, X$train, X$test, ntree = 60)$probs
    vapply(cp, function(p) auc_calc(te$Profitable, p), numeric(1))
  })
  res <- res[!vapply(res, is.null, logical(1))]
  if (length(res) == 0) return(NULL)
  res <- do.call(rbind, res)
  data.frame(Model = colnames(res), CV_AUC = colMeans(res, na.rm = TRUE),
             CV_SD = apply(res, 2, sd, na.rm = TRUE), stringsAsFactors = FALSE)
}

# ---------- regression refit helper (used by cross-validation) ----------
refit_model <- function(type, formula, data) {
  switch(type,
         robust  = MASS::rlm(formula, data = data, maxit = 50),
         poisson = glm(formula, data = data, family = poisson),
         negbin  = MASS::glm.nb(formula, data = data),
         lm(formula, data = data))
}

resid_of <- function(fit) {
  if (inherits(fit, "glm")) residuals(fit, type = "pearson") else residuals(fit)
}

# ---------- forecasting helpers ----------
fit_hw <- function(x) tryCatch(
  if (length(x) >= 24) HoltWinters(x) else HoltWinters(x, gamma = FALSE),
  error = function(e) NULL
)

# Small ARIMA search: d is fixed (chosen by a trend test) so AIC values are comparable
fit_arima <- function(x, d = 0) {
  best <- NULL; best_aic <- Inf; label <- NA_character_; npar <- 0
  grid <- expand.grid(p = 0:2, q = 0:2)
  seas <- list(c(0, 0, 0))
  if (length(x) >= 36) seas <- c(seas, list(c(1, 0, 0)))
  for (s in seas) for (i in seq_len(nrow(grid))) {
    o <- c(grid$p[i], d, grid$q[i])
    f <- tryCatch(suppressWarnings(
      arima(x, order = o, seasonal = list(order = s, period = 12), method = "ML")),
      error = function(e) NULL)
    if (!is.null(f) && is.finite(f$aic) && f$aic < best_aic) {
      best <- f; best_aic <- f$aic; npar <- grid$p[i] + grid$q[i] + s[1]
      label <- paste0("ARIMA(", paste(o, collapse = ","), ")",
                      if (s[1] > 0) "(1,0,0)[12]" else "")
    }
  }
  if (is.null(best)) NULL else list(fit = best, label = label, npar = npar)
}

err_scores <- function(act, pred) {
  nz <- act != 0
  c(RMSE = sqrt(mean((act - pred)^2)),
    MAE = mean(abs(act - pred)),
    MAPE = if (any(nz)) mean(abs((act - pred)[nz] / act[nz])) else NA_real_)
}



# ============================================================
# USER INTERFACE
# ============================================================

ui <- fluidPage(
  theme = bs_theme(
    version = 5,
    bg = bg,
    fg = text,
    primary = purple
  ),

  tags$head(
    tags$style(HTML("
      body {
        background:
          radial-gradient(circle at top right, #211858, #080B27 55%) !important;
        color: #F2F4FF !important;
      }

      .navbar {
        background: #0C1030 !important;
        border-bottom: 1px solid #303771 !important;
      }

      .navbar-brand {
        color: #C4B5FD !important;
        font-weight: 700;
      }

      .navbar-nav > li > a {
        color: #CBD0EF !important;
      }

      .navbar-nav > li.active > a,
      .navbar-nav > li > a:hover {
        color: #C4B5FD !important;
        background: transparent !important;
        border-bottom: 2px solid #A855F7;
      }

      .sidebar {
        background: linear-gradient(180deg, #151A42, #0D1030) !important;
        border: 1px solid #303771;
        border-radius: 16px;
      }

      .form-control,
      .selectize-input {
        background: #1B2050 !important;
        color: white !important;
        border: 1px solid #454F92 !important;
      }

      .selectize-dropdown {
        background: #1B2050 !important;
        color: white !important;
      }

      .kpi-card {
        padding: 18px;
        border-radius: 16px;
        min-height: 130px;
        margin-bottom: 16px;
        border: 1px solid rgba(255,255,255,.10);
      }

      .kpi-title {
        font-size: 12px;
        color: #D4D8F2;
      }

      .kpi-value {
        font-size: 27px;
        font-weight: 700;
        margin-top: 14px;
      }

      .kpi-subtitle {
        font-size: 11px;
        color: #D4D8F2;
        margin-top: 8px;
      }

      .chart-card {
        background: linear-gradient(145deg, #171C47, #101432);
        border: 1px solid #303771;
        border-radius: 16px;
        padding: 18px;
        margin-bottom: 18px;
      }

      .chart-card h4 {
        font-size: 16px;
        font-weight: 600;
      }

      .insight-card {
        background: linear-gradient(135deg, #44218A, #233A82);
        border: 1px solid #8B5CF6;
        border-radius: 16px;
        padding: 22px;
        min-height: 340px;
      }

      .insight-card li {
        margin-bottom: 14px;
        line-height: 1.5;
      }

      table.dataTable,
      table.dataTable tbody tr {
        background: #12163A !important;
        color: white !important;
      }

      table.dataTable thead th {
        background: #252B61 !important;
        color: #DDD6FE !important;
      }

      .nav-pills { margin-bottom: 6px; }
      .nav-pills .nav-link { font-weight: 600; }

      /* ---------- HERO BANNER ---------- */
      .hero {
        position: relative; overflow: hidden; text-align: center;
        margin: 18px 0 14px; padding: 46px 20px 34px; border-radius: 26px;
        background:
          radial-gradient(circle at 15% 20%, rgba(168,85,247,.35), transparent 45%),
          radial-gradient(circle at 85% 80%, rgba(34,211,238,.25), transparent 45%),
          linear-gradient(135deg, #17123F, #0C1235 60%, #0A1A3A);
        border: 1px solid rgba(196,181,253,.35);
        box-shadow: 0 0 60px rgba(168,85,247,.25), inset 0 0 40px rgba(255,255,255,.03);
      }
      .hero-eyebrow {
        display: inline-block; padding: 6px 16px; border-radius: 999px; margin-bottom: 14px;
        font-size: 12px; letter-spacing: 3px; font-weight: 700; color: #E9D5FF;
        background: rgba(168,85,247,.18); border: 1px solid rgba(196,181,253,.45);
      }
      .hero-title {
        font-size: clamp(34px, 5.6vw, 68px); font-weight: 900; line-height: 1.05; margin: 0;
        letter-spacing: -1px;
        background: linear-gradient(90deg, #C4B5FD, #F0ABFC, #67E8F9, #C4B5FD);
        background-size: 300% auto;
        -webkit-background-clip: text; background-clip: text; color: transparent;
        animation: heroShine 8s linear infinite;
        filter: drop-shadow(0 4px 24px rgba(168,85,247,.45));
      }
      @keyframes heroShine { to { background-position: 300% center; } }
      .hero-sub { margin: 14px auto 0; max-width: 760px; font-size: 17px; color: #CBD0EF; }
      .hero-chips { margin-top: 22px; display: flex; flex-wrap: wrap; gap: 12px; justify-content: center; }
      .hero-chip {
        min-width: 150px; padding: 10px 18px; border-radius: 14px;
        background: rgba(255,255,255,.05); border: 1px solid rgba(196,181,253,.25);
      }
      .hero-chip b { display: block; font-size: 22px; color: #FFFFFF; }
      .hero-chip span { font-size: 11px; letter-spacing: 1px; color: #A6AED6; text-transform: uppercase; }

      /* centre the main tabs under the banner */
      .navbar .container-fluid { justify-content: center; }
      .navbar-collapse { flex-grow: 0; }
      .navbar-brand { display: none; }
      .navbar-nav > li > a, .navbar-nav .nav-link { font-size: 15px; font-weight: 600; padding: 12px 18px !important; }

      /* readable messages on the dark theme */
      .shiny-output-error-validation { color: #FFB347 !important; font-size: 14px; padding: 18px; }
      .shiny-output-error { color: #FF6B81 !important; }
      .recalculating { opacity: 0.35; transition: opacity .3s; }
      .busy-pill {
        display: none; position: fixed; top: 16px; right: 18px; z-index: 9999;
        padding: 9px 18px; border-radius: 999px; font-weight: 700; font-size: 13px;
        background: #A855F7; color: #fff; box-shadow: 0 6px 24px rgba(168,85,247,.5);
      }
      html.shiny-busy .busy-pill { display: block; }
      .ml-status {
        border-radius: 14px; padding: 14px 18px; margin-bottom: 16px; font-size: 14px;
        border: 1px solid; line-height: 1.5;
      }
      .ml-status.ok { background: rgba(68,230,168,.08); border-color: #44E6A8; color: #CFFBEA; }
      .ml-status.err { background: rgba(255,107,129,.08); border-color: #FF6B81; color: #FFD6DD; }
      .btn-cv { background: transparent; border: 1px solid #22D3EE; color: #22D3EE; width: 100%;
                font-weight: 600; margin-top: 8px; }
    ")),
    stat_css
  ),

  div(class = "busy-pill", "⏳ Calculating…"),
  
  div(
    class = "hero",
    div(class = "hero-eyebrow", "✦ R SHINY ANALYTICS DASHBOARD ✦"),
    h1(class = "hero-title", "Indian Retail Intelligence Hub"),
    p(class = "hero-sub", "Statistical modelling, hypothesis testing, forecasting and machine learning on Indian retail sales, in one interactive dashboard."),
    uiOutput("hero_stats")
  ),
  
  navbarPage(
    title = "✦",

    tabPanel(
      "1. Overview",
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          h4(style = "color:#C4B5FD;", "Dashboard Controls"),
          uiOutput("filters")
        ),
        mainPanel(width = 9, uiOutput("overview_ui"))
      )
    ),

    tabPanel(
      "2. Product Value", br(),
      tabsetPanel(
        type = "pills",
        tabPanel("Product Dashboard", br(), uiOutput("product_ui")),
        tabPanel("Pareto & ABC", br(), uiOutput("pareto_ui")),
        tabPanel("Price Elasticity", br(), uiOutput("elastic_ui"))
      )
    ),

    tabPanel(
      "3. Customer RFM", br(),
      tabsetPanel(
        type = "pills",
        tabPanel("RFM Dashboard", br(), uiOutput("rfm_ui")),
        tabPanel("K-Means Clustering", br(), uiOutput("cluster_ui")),
        tabPanel("Principal Components", br(), uiOutput("pca_ui"))
      )
    ),

    tabPanel(
      "4. Operations", br(),
      tabsetPanel(
        type = "pills",
        tabPanel("Operations Dashboard", br(), uiOutput("operations_ui")),
        tabPanel("Hypothesis Testing", br(), uiOutput("hyp_ui")),
        tabPanel("Two-Way ANOVA & Power", br(), uiOutput("anova2_ui")),
        tabPanel("Anomalies & Correlation", br(), uiOutput("anomaly_ui"))
      )
    ),

    tabPanel(
      "5. Prediction", br(),
      tabsetPanel(
        type = "pills",
        tabPanel("Prediction Dashboard", br(), uiOutput("prediction_ui")),
        tabPanel("Time-Series Forecasting", br(), uiOutput("forecast_ui")),
        tabPanel("Regression Lab", br(), uiOutput("reg_ui")),
        tabPanel("Machine Learning", br(), uiOutput("ml_ui"))
      )
    ),

    tabPanel("Data Preview", br(), uiOutput("preview_ui"))
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {

  # ---------- Dataset: loaded automatically at start-up (no upload step) ----------
  data_path <- reactiveVal(RETAIL_PATH)
  data_version <- reactiveVal(0)
  has_data <- reactive(!is.null(data_path()))

  no_data_msg <- function() {
    div(style = "padding:60px; text-align:center;",
        h3("Dataset could not be loaded"),
        p(class = "hint", "Check that the CSV path set in DATA_FILE at the top of app.R is correct."))
  }

  output$hero_stats <- renderUI({
    d <- tryCatch(retail_data(), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    chip <- function(v, l) div(class = "hero-chip", tags$b(v), tags$span(l))
    yrs <- range(d$Year, na.rm = TRUE)
    div(
      class = "hero-chips",
      chip(comma(nrow(d)), "Transactions"),
      chip(money(sum(d$Sales, na.rm = TRUE)), "Total sales"),
      chip(money(sum(d$Profit, na.rm = TRUE)), "Total profit"),
      if ("Customer ID" %in% names(d)) chip(comma(n_distinct(d[["Customer ID"]])), "Customers"),
      if (all(is.finite(yrs))) chip(if (yrs[1] == yrs[2]) yrs[1] else paste(yrs[1], "–", yrs[2]), "Years covered")
    )
  })
  
  retail_data <- reactive({
    req(data_path())
    data_version()

    d <- read.csv(
      data_path(),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    d$Sales <- suppressWarnings(as.numeric(d$Sales))
    d$Profit <- suppressWarnings(as.numeric(d$Profit))
    d$Quantity <- suppressWarnings(as.numeric(d$Quantity))
    d$Discount <- suppressWarnings(as.numeric(d$Discount))

    d$Order_Date <- suppressWarnings(
      as.Date(
        parse_date_time(
          as.character(d[["Order Date"]]),
          orders = c("dmy", "mdy", "ymd", "d-m-Y", "m-d-Y", "d/m/Y", "m/d/Y")
        )
      )
    )

    if ("Ship Date" %in% names(d)) {
      d$Ship_Date <- suppressWarnings(
        as.Date(
          parse_date_time(
            as.character(d[["Ship Date"]]),
            orders = c("dmy", "mdy", "ymd", "d-m-Y", "m-d-Y", "d/m/Y", "m/d/Y")
          )
        )
      )

      d$Shipping_Days <- as.numeric(d$Ship_Date - d$Order_Date)
    } else {
      d$Shipping_Days <- NA_real_
    }

    d$Year <- year(d$Order_Date)

    d
  })

  output$filters <- renderUI({
    req(retail_data())

    d <- retail_data()

    tagList(
      selectInput(
        "category",
        "Category",
        choices = c("All Categories", sort(unique(d[["Category of Goods"]])))
      ),

      selectInput(
        "region",
        "Region",
        choices = c("All Regions", sort(unique(d$Region)))
      ),

      selectInput(
        "year",
        "Year",
        choices = c("All Years", sort(unique(d$Year[!is.na(d$Year)])))
      )
    )
  })

  filtered_data <- reactive({
    d <- retail_data()

    if (!is.null(input$category) &&
        input$category != "All Categories") {
      d <- d[d[["Category of Goods"]] == input$category, ]
    }

    if (!is.null(input$region) &&
        input$region != "All Regions") {
      d <- d[d$Region == input$region, ]
    }

    if (!is.null(input$year) &&
        input$year != "All Years") {
      d <- d[d$Year == as.numeric(input$year), ]
    }

    d
  })
  # ==========================================================
  # PROBLEM STATEMENT 1
  # Patterns, spreads, and key Sales/Profit features
  # ==========================================================

  output$transactions <- renderText({
    comma(nrow(filtered_data()))
  })

  output$avg_value <- renderText({
    money(mean(filtered_data()$Sales, na.rm = TRUE))
  })

  output$volatility <- renderText({
    money(sd(filtered_data()$Sales, na.rm = TRUE))
  })

  output$profitable_rate <- renderText({
    percent(mean(filtered_data()$Profit > 0, na.rm = TRUE), accuracy = 0.1)
  })

  output$overview_ui <- renderUI({
    if (!has_data()) {
      return(
        div(
          style = "padding:120px; text-align:center;",
          h1("Indian Retail Intelligence Hub"),
          p("Dataset could not be loaded. Check the DATA_FILE path at the top of app.R.")
        )
      )
    }

    tagList(
      fluidRow(
        column(
          3,
          kpi(
            "TOTAL TRANSACTIONS",
            "transactions",
            "linear-gradient(135deg,#4A267A,#7C3AED)",
            "Records analysed"
          )
        ),

        column(
          3,
          kpi(
            "AVG. SALES VALUE",
            "avg_value",
            "linear-gradient(135deg,#174F91,#2563EB)",
            "Average transaction sales"
          )
        ),

        column(
          3,
          kpi(
            "SALES VOLATILITY",
            "volatility",
            "linear-gradient(135deg,#0B6A74,#0891B2)",
            "Standard deviation of sales"
          )
        ),

        column(
          3,
          kpi(
            "PROFITABLE RATE",
            "profitable_rate",
            "linear-gradient(135deg,#71404E,#BE3758)",
            "Positive-profit transactions"
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Sales and Profit Trend",
            plotlyOutput("overview_trend", height = "350px")
          )
        ),

        column(
          5,
          card(
            "Sales Distribution and Spread",
            plotlyOutput("sales_distribution", height = "350px")
          )
        )
      ),

      fluidRow(
        column(
          6,
          card(
            "Category Sales and Profit",
            plotlyOutput("category_performance", height = "360px")
          )
        ),

        column(
          6,
          card(
            "Profit Spread by Category",
            plotlyOutput("profit_spread", height = "360px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Sales Versus Profit Relationship",
            plotlyOutput("overview_scatter", height = "390px")
          )
        ),

        column(
          5,
          uiOutput("overview_insights")
        )
      )
    )
  })

  output$overview_trend <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Order_Date)) |>
      mutate(Month = floor_date(Order_Date, "month")) |>
      group_by(Month) |>
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        Profit = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      )

    validate(need(nrow(d) > 0, "Order Date is unavailable."))

    dark_plot(
      plot_ly(d, x = ~Month) |>
        add_lines(
          y = ~Sales,
          name = "Sales",
          line = list(color = cyan, width = 3)
        ) |>
        add_lines(
          y = ~Profit,
          name = "Profit",
          line = list(color = green, width = 3)
        ) |>
        layout(
          xaxis = list(title = "", color = muted),
          yaxis = list(
            title = "Amount (₹)",
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0.35, y = 1.12)
        )
    )
  })

  output$sales_distribution <- renderPlotly({
    dark_plot(
      plot_ly(
        filtered_data(),
        x = ~Sales,
        type = "histogram",
        nbinsx = 35,
        marker = list(color = purple)
      ) |>
        layout(
          xaxis = list(title = "Sales (₹)", color = muted),
          yaxis = list(
            title = "Transactions",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$category_performance <- renderPlotly({
    d <- filtered_data() |>
      group_by(Category = `Category of Goods`) |>
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        Profit = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      )

    dark_plot(
      plot_ly(
        d,
        x = ~Category,
        y = ~Sales,
        type = "bar",
        name = "Sales",
        marker = list(color = blue)
      ) |>
        add_trace(
          y = ~Profit,
          type = "bar",
          name = "Profit",
          marker = list(color = green)
        ) |>
        layout(
          barmode = "group",
          xaxis = list(title = "", color = muted, tickangle = -20),
          yaxis = list(
            title = "Amount (₹)",
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0.3, y = 1.12)
        )
    )
  })

  output$profit_spread <- renderPlotly({
    dark_plot(
      plot_ly(
        filtered_data(),
        x = ~`Category of Goods`,
        y = ~Profit,
        type = "box",
        color = ~`Category of Goods`,
        boxpoints = "outliers"
      ) |>
        layout(
          xaxis = list(title = "", color = muted),
          yaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$overview_scatter <- renderPlotly({
    dark_plot(
      plot_ly(
        filtered_data(),
        x = ~Sales,
        y = ~Profit,
        color = ~`Category of Goods`,
        type = "scatter",
        mode = "markers",
        marker = list(size = 8, opacity = 0.55)
      ) |>
        layout(
          xaxis = list(
            title = "Sales (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0, y = 1.12)
        )
    )
  })

  output$overview_insights <- renderUI({
    d <- filtered_data()

    top_category <- d |>
      group_by(Category = `Category of Goods`) |>
      summarise(Sales = sum(Sales), .groups = "drop") |>
      slice_max(Sales, n = 1, with_ties = FALSE)

    div(
      class = "insight-card",
      h4("✦ Overview Insights"),
      tags$ul(
        tags$li(
          paste0(
            top_category$Category[1],
            " is the leading category by sales at ",
            money(top_category$Sales[1]), "."
          )
        ),
        tags$li(
          paste0(
            "Sales typically vary by ",
            money(sd(d$Sales, na.rm = TRUE)),
            " from their average value."
          )
        ),
        tags$li(
          "Retail businesses use trends and distribution analysis to manage inventory, pricing, and demand fluctuations."
        )
      )
    )
  })

  # ==========================================================
  # PROBLEM STATEMENT 2
  # Product, category, and sub-category value analysis
  # ==========================================================

  output$product_ui <- renderUI({
    if (!has_data()) return(no_data_msg())

    tagList(
      fluidRow(
        column(
          3,
          kpi(
            "UNIQUE PRODUCTS",
            "product_count",
            "linear-gradient(135deg,#4A267A,#7C3AED)",
            "Products in portfolio"
          )
        ),

        column(
          3,
          kpi(
            "TOP PRODUCT SALES",
            "top_product_sales",
            "linear-gradient(135deg,#174F91,#2563EB)",
            "Highest product revenue"
          )
        ),

        column(
          3,
          kpi(
            "BEST PRODUCT PROFIT",
            "top_product_profit",
            "linear-gradient(135deg,#0B6A74,#0891B2)",
            "Highest product profit"
          )
        ),

        column(
          3,
          kpi(
            "HIGH-VALUE PRODUCTS",
            "high_value_products",
            "linear-gradient(135deg,#71404E,#BE3758)",
            "Above-median sales and profit"
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Top Products by Sales",
            plotlyOutput("top_products_chart", height = "370px")
          )
        ),

        column(
          5,
          card(
            "Sales Share by Category",
            plotlyOutput("product_category_donut", height = "370px")
          )
        )
      ),

      fluidRow(
        column(
          6,
          card(
            "Sub-Category Profit Ranking",
            plotlyOutput("subcategory_profit_chart", height = "360px")
          )
        ),

        column(
          6,
          card(
            "Product Value Matrix",
            plotlyOutput("product_value_matrix", height = "360px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Top Products by Profit",
            plotlyOutput("top_profit_products_chart", height = "390px")
          )
        ),

        column(
          5,
          uiOutput("product_insights")
        )
      )
    )
  })

  product_summary <- reactive({
    filtered_data() |>
      group_by(
        Product = `Product Name`,
        Category = `Category of Goods`,
        Sub_Category = `Sub-Category`
      ) |>
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        Profit = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      )
  })

  output$product_count <- renderText({
    comma(nrow(product_summary()))
  })

  output$top_product_sales <- renderText({
    money(max(product_summary()$Sales, na.rm = TRUE))
  })

  output$top_product_profit <- renderText({
    money(max(product_summary()$Profit, na.rm = TRUE))
  })

  output$high_value_products <- renderText({
    d <- product_summary()

    comma(sum(
      d$Sales >= median(d$Sales) &
        d$Profit >= median(d$Profit)
    ))
  })

  output$top_products_chart <- renderPlotly({
    d <- product_summary() |>
      slice_max(Sales, n = 12, with_ties = FALSE) |>
      arrange(Sales)

    dark_plot(
      plot_ly(
        d,
        x = ~Sales,
        y = ~fct_reorder(Product, Sales),
        type = "bar",
        orientation = "h",
        marker = list(color = purple)
      ) |>
        layout(
          xaxis = list(
            title = "Sales (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          margin = list(l = 190, r = 20, t = 20, b = 50)
        )
    )
  })

  output$product_category_donut <- renderPlotly({
    d <- filtered_data() |>
      group_by(Category = `Category of Goods`) |>
      summarise(Sales = sum(Sales), .groups = "drop")

    dark_plot(
      plot_ly(
        d,
        labels = ~Category,
        values = ~Sales,
        type = "pie",
        hole = 0.62,
        textinfo = "percent",
        textposition = "inside",
        marker = list(
          colors = c(purple, blue, cyan, green, orange, red),
          line = list(color = panel, width = 3)
        )
      ) |>
        layout(
          showlegend = FALSE,
          annotations = list(
            text = "Category<br>Sales Share",
            x = 0.5,
            y = 0.5,
            showarrow = FALSE,
            font = list(color = text, size = 15)
          )
        )
    )
  })

  output$subcategory_profit_chart <- renderPlotly({
    d <- product_summary() |>
      group_by(Sub_Category) |>
      summarise(
        Sales = sum(Sales),
        Profit = sum(Profit),
        .groups = "drop"
      ) |>
      slice_max(Profit, n = 10, with_ties = FALSE) |>
      arrange(Profit)

    dark_plot(
      plot_ly(
        d,
        x = ~Profit,
        y = ~fct_reorder(Sub_Category, Profit),
        type = "bar",
        orientation = "h",
        marker = list(color = green)
      ) |>
        layout(
          xaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          margin = list(l = 145, r = 20, t = 20, b = 50)
        )
    )
  })

  output$product_value_matrix <- renderPlotly({
    d <- product_summary() |>
      mutate(
        Value_Segment = case_when(
          Sales >= median(Sales) & Profit >= median(Profit) ~ "High Value",
          Sales >= median(Sales) & Profit < median(Profit) ~ "High Sales / Low Profit",
          Sales < median(Sales) & Profit >= median(Profit) ~ "High Profit / Low Sales",
          TRUE ~ "Low Value"
        )
      )

    dark_plot(
      plot_ly(
        d,
        x = ~Sales,
        y = ~Profit,
        color = ~Value_Segment,
        type = "scatter",
        mode = "markers",
        marker = list(size = 9, opacity = 0.7),
        text = ~Product,
        hovertemplate = "%{text}<br>Sales ₹%{x:,.0f}<br>Profit ₹%{y:,.0f}<extra></extra>"
      ) |>
        layout(
          xaxis = list(
            title = "Sales (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0, y = 1.12)
        )
    )
  })

  output$top_profit_products_chart <- renderPlotly({
    d <- product_summary() |>
      slice_max(Profit, n = 15, with_ties = FALSE) |>
      arrange(Profit)

    dark_plot(
      plot_ly(
        d,
        x = ~Profit,
        y = ~fct_reorder(Product, Profit),
        type = "bar",
        orientation = "h",
        marker = list(color = cyan)
      ) |>
        layout(
          xaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          margin = list(l = 190, r = 20, t = 20, b = 50)
        )
    )
  })

  output$product_insights <- renderUI({
    d <- product_summary()

    top_sales <- d |> slice_max(Sales, n = 1, with_ties = FALSE)
    top_profit <- d |> slice_max(Profit, n = 1, with_ties = FALSE)

    div(
      class = "insight-card",
      h4("✦ Product Value Insights"),
      tags$ul(
        tags$li(
          paste0(
            top_sales$Product[1],
            " generates the highest product sales at ",
            money(top_sales$Sales[1]), "."
          )
        ),
        tags$li(
          paste0(
            top_profit$Product[1],
            " delivers the highest product profit at ",
            money(top_profit$Profit[1]), "."
          )
        ),
        tags$li(
          "High-sales but low-profit products should be reviewed for pricing, sourcing cost, and discounting."
        )
      )
    )
  })
  # ==========================================================
  # PROBLEM STATEMENT 3
  # Customer Recency, Frequency and Monetary Value (RFM)
  # ==========================================================

  rfm_data <- reactive({
    d <- filtered_data() |>
      filter(
        !is.na(`Customer ID`),
        !is.na(`Order ID`),
        !is.na(Order_Date)
      )

    validate(
      need(
        nrow(d) > 0,
        "Customer ID, Order ID, and Order Date are required for RFM analysis."
      )
    )

    reference_date <- max(d$Order_Date, na.rm = TRUE)

    rfm <- d |>
      group_by(Customer = `Customer ID`) |>
      summarise(
        Recency = as.numeric(reference_date - max(Order_Date)),
        Frequency = n_distinct(`Order ID`),
        Monetary = sum(Sales, na.rm = TRUE),
        .groups = "drop"
      )

    rfm |>
      mutate(
        Segment = case_when(
          Monetary >= quantile(Monetary, 0.75, na.rm = TRUE) &
            Recency <= quantile(Recency, 0.35, na.rm = TRUE) ~
            "High-Value Active",

          Monetary >= quantile(Monetary, 0.75, na.rm = TRUE) &
            Recency > quantile(Recency, 0.35, na.rm = TRUE) ~
            "High-Value At-Risk",

          Recency >= quantile(Recency, 0.75, na.rm = TRUE) ~
            "At-Risk Customers",

          TRUE ~
            "Mid / Low Value"
        )
      )
  })

  output$rfm_ui <- renderUI({
    if (!has_data()) return(no_data_msg())

    tagList(
      fluidRow(
        column(
          3,
          kpi(
            "TOTAL CUSTOMERS",
            "rfm_customers",
            "linear-gradient(135deg,#4A267A,#7C3AED)",
            "Customers analysed"
          )
        ),

        column(
          3,
          kpi(
            "AVG. RECENCY",
            "rfm_recency",
            "linear-gradient(135deg,#174F91,#2563EB)",
            "Days since purchase"
          )
        ),

        column(
          3,
          kpi(
            "AVG. FREQUENCY",
            "rfm_frequency",
            "linear-gradient(135deg,#0B6A74,#0891B2)",
            "Orders per customer"
          )
        ),

        column(
          3,
          kpi(
            "ACTIVE HIGH-VALUE",
            "rfm_active_value",
            "linear-gradient(135deg,#71404E,#BE3758)",
            "Best customer segment"
          )
        )
      ),

      fluidRow(
        column(
          6,
          card(
            "Customers by RFM Segment",
            plotlyOutput("rfm_segment_chart", height = "360px")
          )
        ),

        column(
          6,
          card(
            "Customer Value by Segment",
            plotlyOutput("rfm_value_chart", height = "360px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Recency Versus Monetary Value",
            plotlyOutput("rfm_scatter_chart", height = "370px")
          )
        ),

        column(
          5,
          card(
            "Customer Purchase Frequency",
            plotlyOutput("rfm_frequency_chart", height = "370px")
          )
        )
      ),

      fluidRow(
        column(
          6,
          card(
            "Recency Distribution",
            plotlyOutput("rfm_recency_chart", height = "350px")
          )
        ),

        column(
          6,
          card(
            "Customer Segment Sales Share",
            plotlyOutput("rfm_donut_chart", height = "350px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Customer RFM Explorer",
            DTOutput("rfm_customer_table")
          )
        ),

        column(
          5,
          uiOutput("rfm_insights")
        )
      )
    )
  })

  # -------------------- RFM KPIs --------------------

  output$rfm_customers <- renderText({
    comma(nrow(rfm_data()))
  })

  output$rfm_recency <- renderText({
    paste0(round(mean(rfm_data()$Recency, na.rm = TRUE)), " days")
  })

  output$rfm_frequency <- renderText({
    round(mean(rfm_data()$Frequency, na.rm = TRUE), 1)
  })

  output$rfm_active_value <- renderText({
    percent(
      mean(rfm_data()$Segment == "High-Value Active"),
      accuracy = 0.1
    )
  })

  # -------------------- RFM CHARTS --------------------

  output$rfm_segment_chart <- renderPlotly({
    d <- rfm_data() |>
      count(Segment) |>
      arrange(n)

    dark_plot(
      plot_ly(
        d,
        x = ~n,
        y = ~fct_reorder(Segment, n),
        type = "bar",
        orientation = "h",
        marker = list(
          color = c(purple, orange, red, blue)
        )
      ) |>
        layout(
          xaxis = list(
            title = "Customers",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          showlegend = FALSE
        )
    )
  })

  output$rfm_value_chart <- renderPlotly({
    d <- rfm_data() |>
      group_by(Segment) |>
      summarise(
        Monetary = sum(Monetary, na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(Monetary)

    dark_plot(
      plot_ly(
        d,
        x = ~Monetary,
        y = ~fct_reorder(Segment, Monetary),
        type = "bar",
        orientation = "h",
        marker = list(color = green)
      ) |>
        layout(
          xaxis = list(
            title = "Total Customer Value (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          showlegend = FALSE
        )
    )
  })

  output$rfm_scatter_chart <- renderPlotly({
    d <- rfm_data()

    dark_plot(
      plot_ly(
        d,
        x = ~Recency,
        y = ~Monetary,
        color = ~Segment,
        type = "scatter",
        mode = "markers",
        marker = list(size = 9, opacity = 0.7),
        text = ~Customer,
        hovertemplate = paste0(
          "%{text}",
          "<br>Recency: %{x} days",
          "<br>Monetary Value: ₹%{y:,.0f}",
          "<extra></extra>"
        )
      ) |>
        layout(
          xaxis = list(
            title = "Recency (Days)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(
            title = "Monetary Value (₹)",
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0, y = 1.12)
        )
    )
  })

  output$rfm_frequency_chart <- renderPlotly({
    d <- rfm_data()

    dark_plot(
      plot_ly(
        d,
        x = ~Frequency,
        type = "histogram",
        nbinsx = 20,
        marker = list(color = cyan)
      ) |>
        layout(
          xaxis = list(
            title = "Number of Orders",
            color = muted
          ),
          yaxis = list(
            title = "Customers",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$rfm_recency_chart <- renderPlotly({
    d <- rfm_data()

    dark_plot(
      plot_ly(
        d,
        x = ~Recency,
        type = "histogram",
        nbinsx = 25,
        marker = list(color = orange)
      ) |>
        layout(
          xaxis = list(
            title = "Days Since Last Purchase",
            color = muted
          ),
          yaxis = list(
            title = "Customers",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$rfm_donut_chart <- renderPlotly({
    d <- rfm_data() |>
      group_by(Segment) |>
      summarise(
        Monetary = sum(Monetary, na.rm = TRUE),
        .groups = "drop"
      )

    dark_plot(
      plot_ly(
        d,
        labels = ~Segment,
        values = ~Monetary,
        type = "pie",
        hole = 0.62,
        textinfo = "percent",
        textposition = "inside",
        marker = list(
          colors = c(green, orange, red, blue),
          line = list(color = panel, width = 3)
        )
      ) |>
        layout(
          showlegend = FALSE,
          annotations = list(
            text = "Customer<br>Value",
            x = 0.5,
            y = 0.5,
            showarrow = FALSE,
            font = list(color = text, size = 16)
          )
        )
    )
  })

  output$rfm_customer_table <- renderDT({
    d <- rfm_data() |>
      arrange(desc(Monetary))

    datatable(
      d,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })

  output$rfm_insights <- renderUI({
    d <- rfm_data()

    segment_counts <- d |>
      count(Segment) |>
      slice_max(n, n = 1, with_ties = FALSE)

    at_risk_value <- d |>
      filter(Segment %in% c("High-Value At-Risk", "At-Risk Customers")) |>
      summarise(Value = sum(Monetary, na.rm = TRUE))

    div(
      class = "insight-card",
      h4("✦ RFM Customer Insights"),

      tags$ul(
        tags$li(
          paste0(
            segment_counts$Segment[1],
            " is the largest customer group with ",
            comma(segment_counts$n[1]),
            " customers."
          )
        ),

        tags$li(
          paste0(
            "Customers in the at-risk segments account for ",
            money(at_risk_value$Value[1]),
            " of past sales."
          )
        ),

        tags$li(
          if (max(d$Frequency, na.rm = TRUE) <= 1)
            "Every customer here has only one order, so segments reflect recency and spend only. Repeat-purchase data is needed before planning loyalty or retention offers."
          else
            "Use targeted retention offers for at-risk groups and loyalty campaigns for high-value active customers."
        )
      )
    )
  })
  # ==========================================================
  # PROBLEM STATEMENT 4
  # Region, outlet, discount and shipping operational factors
  # ==========================================================

  output$operations_ui <- renderUI({
    if (!has_data()) return(no_data_msg())

    tagList(
      fluidRow(
        column(
          3,
          kpi(
            "ACTIVE REGIONS",
            "ops_regions",
            "linear-gradient(135deg,#4A267A,#7C3AED)",
            "Regions in current selection"
          )
        ),

        column(
          3,
          kpi(
            "OUTLET TYPES",
            "ops_outlets",
            "linear-gradient(135deg,#174F91,#2563EB)",
            "Operating outlet formats"
          )
        ),

        column(
          3,
          kpi(
            "AVG. DISCOUNT",
            "ops_discount",
            "linear-gradient(135deg,#0B6A74,#0891B2)",
            "Discount applied to orders"
          )
        ),

        column(
          3,
          kpi(
            "AVG. SHIPPING DAYS",
            "ops_shipping",
            "linear-gradient(135deg,#71404E,#BE3758)",
            "Order-to-shipping duration"
          )
        )
      ),

      fluidRow(
        column(
          6,
          card(
            "Sales by Region",
            plotlyOutput("ops_region_sales", height = "360px")
          )
        ),

        column(
          6,
          card(
            "Profit by Region",
            plotlyOutput("ops_region_profit", height = "360px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Sales and Profit by Outlet Type",
            plotlyOutput("ops_outlet_performance", height = "360px")
          )
        ),

        column(
          5,
          card(
            "Profit Margin by Outlet Type",
            plotlyOutput("ops_outlet_margin", height = "360px")
          )
        )
      ),

      fluidRow(
        column(
          6,
          card(
            "Discount Versus Profit",
            plotlyOutput("ops_discount_profit", height = "360px")
          )
        ),

        column(
          6,
          card(
            "Profit Margin by Discount Band",
            plotlyOutput("ops_discount_band", height = "360px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Shipping Days Versus Profit",
            plotlyOutput("ops_shipping_profit", height = "380px")
          )
        ),

        column(
          5,
          uiOutput("operations_insights")
        )
      )
    )
  })

  # -------------------- OPERATIONS KPIs --------------------

  output$ops_regions <- renderText({
    comma(n_distinct(na.omit(filtered_data()$Region)))
  })

  output$ops_outlets <- renderText({
    comma(n_distinct(na.omit(filtered_data()[["Outlet Type"]])))
  })

  output$ops_discount <- renderText({
    percent(
      mean(filtered_data()$Discount, na.rm = TRUE),
      accuracy = 0.1
    )
  })

  output$ops_shipping <- renderText({
    paste0(
      round(mean(filtered_data()$Shipping_Days, na.rm = TRUE), 1),
      " days"
    )
  })

  # -------------------- OPERATIONS CHARTS --------------------

  output$ops_region_sales <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Region)) |>
      group_by(Region) |>
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(Sales)

    dark_plot(
      plot_ly(
        d,
        x = ~Sales,
        y = ~fct_reorder(Region, Sales),
        type = "bar",
        orientation = "h",
        marker = list(color = cyan)
      ) |>
        layout(
          xaxis = list(
            title = "Sales (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          showlegend = FALSE
        )
    )
  })

  output$ops_region_profit <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Region)) |>
      group_by(Region) |>
      summarise(
        Profit = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      ) |>
      arrange(Profit)

    dark_plot(
      plot_ly(
        d,
        x = ~Profit,
        y = ~fct_reorder(Region, Profit),
        type = "bar",
        orientation = "h",
        marker = list(color = green)
      ) |>
        layout(
          xaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          showlegend = FALSE
        )
    )
  })

  output$ops_outlet_performance <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(`Outlet Type`)) |>
      group_by(Outlet = `Outlet Type`) |>
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        Profit = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      )

    dark_plot(
      plot_ly(
        d,
        x = ~Outlet,
        y = ~Sales,
        type = "bar",
        name = "Sales",
        marker = list(color = blue)
      ) |>
        add_trace(
          y = ~Profit,
          type = "bar",
          name = "Profit",
          marker = list(color = green)
        ) |>
        layout(
          barmode = "group",
          xaxis = list(title = "", color = muted),
          yaxis = list(
            title = "Amount (₹)",
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0.3, y = 1.12)
        )
    )
  })

  output$ops_outlet_margin <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(`Outlet Type`)) |>
      group_by(Outlet = `Outlet Type`) |>
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        Profit = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        Margin = ifelse(Sales == 0, 0, Profit / Sales * 100)
      ) |>
      arrange(Margin)

    dark_plot(
      plot_ly(
        d,
        x = ~Margin,
        y = ~fct_reorder(Outlet, Margin),
        type = "bar",
        orientation = "h",
        marker = list(color = purple)
      ) |>
        layout(
          xaxis = list(
            title = "Profit Margin %",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          showlegend = FALSE
        )
    )
  })

  output$ops_discount_profit <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Discount))

    validate(need(nrow(d) > 0, "Discount data is unavailable."))

    dark_plot(
      plot_ly(
        d,
        x = ~Discount,
        y = ~Profit,
        type = "scatter",
        mode = "markers",
        marker = list(
          color = orange,
          size = 8,
          opacity = 0.45
        )
      ) |>
        layout(
          xaxis = list(
            title = "Discount",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$ops_discount_band <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Discount)) |>
      mutate(
        Discount_Band = cut(
          Discount * 100,
          breaks = c(-0.1, 10, 20, 30, 40, 100),
          labels = c("0–10%", "10–20%", "20–30%", "30–40%", "40%+")
        )
      ) |>
      group_by(Discount_Band) |>
      summarise(
        Sales = sum(Sales, na.rm = TRUE),
        Profit = sum(Profit, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        Margin = ifelse(Sales == 0, 0, Profit / Sales * 100)
      )

    validate(need(nrow(d) > 0, "Discount data is unavailable."))

    dark_plot(
      plot_ly(
        d,
        x = ~Discount_Band,
        y = ~Margin,
        type = "bar",
        marker = list(color = violet)
      ) |>
        layout(
          xaxis = list(title = "Discount Band", color = muted),
          yaxis = list(
            title = "Profit Margin %",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$ops_shipping_profit <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Shipping_Days), is.finite(Shipping_Days))

    validate(
      need(
        nrow(d) > 0,
        "Shipping analysis requires Order Date and Ship Date columns."
      )
    )

    dark_plot(
      plot_ly(
        d,
        x = ~Shipping_Days,
        y = ~Profit,
        type = "scatter",
        mode = "markers",
        marker = list(
          color = purple,
          size = 8,
          opacity = 0.45
        )
      ) |>
        layout(
          xaxis = list(
            title = "Shipping Days",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(
            title = "Profit (₹)",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$operations_insights <- renderUI({
    d <- filtered_data()

    region_data <- d |>
      filter(!is.na(Region)) |>
      group_by(Region) |>
      summarise(
        Sales = sum(Sales),
        Profit = sum(Profit),
        .groups = "drop"
      )

    top_region <- region_data |>
      slice_max(Sales, n = 1, with_ties = FALSE)

    discount_correlation <- suppressWarnings(
      cor(d$Discount, d$Profit, use = "complete.obs")
    )

    div(
      class = "insight-card",
      h4("✦ Operational Insights"),

      tags$ul(
        tags$li(
          paste0(
            top_region$Region[1],
            " is the strongest region by sales at ",
            money(top_region$Sales[1]), "."
          )
        ),

        tags$li(
          paste0(
            "The Discount–Profit correlation is ",
            round(discount_correlation, 2),
            ", indicating the strength and direction of their relationship."
          )
        ),

        tags$li(
          "Compare outlet margins and shipping performance to improve operational efficiency, not only total sales."
        )
      )
    )
  })
  # ==========================================================
  # PROBLEM STATEMENT 5 — FIXED PREDICTION MODEL
  # ==========================================================

  output$prediction_ui <- renderUI({
    tagList(
      fluidRow(
        column(
          3,
          kpi(
            "MONTHLY GROWTH",
            "model_growth",
            "linear-gradient(135deg,#4A267A,#7C3AED)",
            "Latest month-on-month change"
          )
        ),

        column(
          3,
          kpi(
            "MODEL R-SQUARED",
            "model_r_squared",
            "linear-gradient(135deg,#174F91,#2563EB)",
            "Explained variation"
          )
        ),

        column(
          3,
          kpi(
            "MODEL RMSE",
            "model_rmse",
            "linear-gradient(135deg,#0B6A74,#0891B2)",
            "Prediction error"
          )
        ),

        column(
          3,
          kpi(
            "MODEL RECORDS",
            "model_records",
            "linear-gradient(135deg,#71404E,#BE3758)",
            "Rows used in model"
          )
        )
      ),

      fluidRow(
        column(
          3,
          card(
            "Prediction Settings",
            selectInput(
              "model_target",
              "Predict",
              choices = c("Sales", "Profit"),
              selected = "Sales"
            )
          )
        ),

        column(
          9,
          card(
            "Sales and Profit Over Time",
            plotlyOutput("model_time_chart", height = "300px")
          )
        )
      ),

      fluidRow(
        column(
          6,
          card(
            "Monthly Sales Growth",
            plotlyOutput("model_growth_chart", height = "350px")
          )
        ),

        column(
          6,
          card(
            "Business Factor Importance",
            plotlyOutput("model_factor_chart", height = "350px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Actual Versus Predicted Values",
            plotlyOutput("model_prediction_chart", height = "400px")
          )
        ),

        column(
          5,
          card(
            "Model Residual Distribution",
            plotlyOutput("model_residual_chart", height = "400px")
          )
        )
      ),

      fluidRow(
        column(
          7,
          card(
            "Statistical Model Summary",
            verbatimTextOutput("model_summary")
          )
        ),

        column(
          5,
          uiOutput("model_insights")
        )
      )
    )
  })

  # -------------------- ROBUST MODEL --------------------
  model_fit <- reactive({
    req(input$model_target)

    d <- filtered_data()

    model_data <- data.frame(
      Target = if (input$model_target == "Sales") d$Sales else d$Profit,
      Category = as.factor(d[["Category of Goods"]]),
      stringsAsFactors = FALSE
    )

    # Add Quantity only if it has usable values.
    if ("Quantity" %in% names(d)) {
      quantity_values <- suppressWarnings(as.numeric(d$Quantity))

      if (sum(!is.na(quantity_values)) >= 30) {
        model_data$Quantity <- quantity_values
      }
    }

    # Add Discount only if it has usable values.
    if ("Discount" %in% names(d)) {
      discount_values <- suppressWarnings(as.numeric(d$Discount))

      if (sum(!is.na(discount_values)) >= 30) {
        model_data$Discount <- discount_values
      }
    }

    # Keep only complete rows for the selected predictors.
    model_data <- model_data[complete.cases(model_data), ]

    validate(
      need(nrow(model_data) >= 30, "At least 30 complete records are needed for prediction."),
      need(nlevels(model_data$Category) > 1, "More than one category is needed for prediction.")
    )

    predictors <- setdiff(names(model_data), "Target")

    formula_text <- paste(
      "Target ~",
      paste(predictors, collapse = " + ")
    )

    fitted_model <- lm(
      as.formula(formula_text),
      data = model_data
    )

    predicted_values <- predict(
      fitted_model,
      newdata = model_data
    )

    list(
      fit = fitted_model,
      data = model_data,
      predicted = predicted_values,
      target_name = input$model_target
    )
  })

  # -------------------- MODEL KPIs --------------------
  output$model_growth <- renderText({
    d <- filtered_data() |>
      filter(!is.na(Order_Date)) |>
      mutate(Month = floor_date(Order_Date, "month")) |>
      group_by(Month) |>
      summarise(Sales = sum(Sales), .groups = "drop") |>
      arrange(Month)

    if (nrow(d) < 2) return("0.0%")

    latest_growth <- (
      d$Sales[nrow(d)] - d$Sales[nrow(d) - 1]
    ) / d$Sales[nrow(d) - 1]

    percent(latest_growth, accuracy = 0.1)
  })

  output$model_r_squared <- renderText({
    result <- model_fit()
    paste0(round(summary(result$fit)$r.squared * 100, 1), "%")
  })

  output$model_rmse <- renderText({
    result <- model_fit()

    error_value <- sqrt(
      mean((result$data$Target - result$predicted)^2)
    )

    money(error_value)
  })

  output$model_records <- renderText({
    comma(nrow(model_fit()$data))
  })

  # -------------------- MODEL CHARTS --------------------
  output$model_time_chart <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Order_Date)) |>
      mutate(Month = floor_date(Order_Date, "month")) |>
      group_by(Month) |>
      summarise(
        Sales = sum(Sales),
        Profit = sum(Profit),
        .groups = "drop"
      )

    validate(need(nrow(d) > 0, "Order Date is unavailable."))

    dark_plot(
      plot_ly(d, x = ~Month) |>
        add_lines(
          y = ~Sales,
          name = "Sales",
          line = list(color = cyan, width = 3)
        ) |>
        add_lines(
          y = ~Profit,
          name = "Profit",
          line = list(color = green, width = 3)
        ) |>
        layout(
          xaxis = list(title = "", color = muted),
          yaxis = list(
            title = "Amount (₹)",
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0.35, y = 1.12)
        )
    )
  })

  output$model_growth_chart <- renderPlotly({
    d <- filtered_data() |>
      filter(!is.na(Order_Date)) |>
      mutate(Month = floor_date(Order_Date, "month")) |>
      group_by(Month) |>
      summarise(Sales = sum(Sales), .groups = "drop") |>
      arrange(Month) |>
      mutate(
        Growth = (Sales - lag(Sales)) / lag(Sales) * 100,
        Growth = ifelse(is.na(Growth) | is.infinite(Growth), 0, Growth),
        Bar_Colour = ifelse(Growth >= 0, green, red)
      )

    dark_plot(
      plot_ly(
        d,
        x = ~Month,
        y = ~Growth,
        type = "bar",
        marker = list(color = d$Bar_Colour)
      ) |>
        layout(
          xaxis = list(title = "", color = muted),
          yaxis = list(
            title = "Sales Growth %",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$model_factor_chart <- renderPlotly({
    result <- model_fit()

    coefficient_data <- as.data.frame(
      summary(result$fit)$coefficients
    )

    coefficient_data$Factor <- rownames(coefficient_data)

    names(coefficient_data) <- c(
      "Estimate",
      "Std_Error",
      "T_Value",
      "P_Value",
      "Factor"
    )

    coefficient_data <- coefficient_data |>
      filter(Factor != "(Intercept)") |>
      mutate(Impact = abs(Estimate)) |>
      arrange(Impact)

    dark_plot(
      plot_ly(
        coefficient_data,
        x = ~Estimate,
        y = ~fct_reorder(Factor, Estimate),
        type = "bar",
        orientation = "h",
        marker = list(
          color = ifelse(coefficient_data$Estimate >= 0, green, red)
        )
      ) |>
        layout(
          xaxis = list(
            title = "Estimated Effect",
            color = muted,
            gridcolor = border
          ),
          yaxis = list(title = "", color = muted),
          margin = list(l = 150, r = 20, t = 20, b = 50),
          showlegend = FALSE
        )
    )
  })

  output$model_prediction_chart <- renderPlotly({
    result <- model_fit()

    chart_data <- data.frame(
      Actual = result$data$Target,
      Predicted = result$predicted
    )

    minimum <- min(c(chart_data$Actual, chart_data$Predicted))
    maximum <- max(c(chart_data$Actual, chart_data$Predicted))

    dark_plot(
      plot_ly(
        chart_data,
        x = ~Actual,
        y = ~Predicted,
        type = "scatter",
        mode = "markers",
        marker = list(color = cyan, size = 8, opacity = 0.6)
      ) |>
        add_lines(
          x = c(minimum, maximum),
          y = c(minimum, maximum),
          name = "Perfect Prediction",
          line = list(color = green, dash = "dash", width = 2)
        ) |>
        layout(
          xaxis = list(
            title = paste("Actual", result$target_name, "(₹)"),
            color = muted,
            gridcolor = border
          ),
          yaxis = list(
            title = paste("Predicted", result$target_name, "(₹)"),
            color = muted,
            gridcolor = border
          ),
          legend = list(orientation = "h", x = 0.2, y = 1.12)
        )
    )
  })

  output$model_residual_chart <- renderPlotly({
    result <- model_fit()

    residual_data <- data.frame(
      Residual = result$data$Target - result$predicted
    )

    dark_plot(
      plot_ly(
        residual_data,
        x = ~Residual,
        type = "histogram",
        nbinsx = 30,
        marker = list(color = purple)
      ) |>
        layout(
          xaxis = list(title = "Prediction Residual", color = muted),
          yaxis = list(
            title = "Records",
            color = muted,
            gridcolor = border
          ),
          showlegend = FALSE
        )
    )
  })

  output$model_summary <- renderPrint({
    summary(model_fit()$fit)
  })

  output$model_insights <- renderUI({
    result <- model_fit()

    r_squared <- summary(result$fit)$r.squared

    div(
      class = "insight-card",
      h4("✦ Prediction Insights"),

      tags$ul(
        tags$li(
          paste0(
            "The model explains ",
            percent(r_squared, accuracy = 0.1),
            " of the variation in ",
            result$target_name,
            "."
          )
        ),

        tags$li(
          "Category is always included as a business driver, while Quantity and Discount are added only when valid data exists."
        ),

        tags$li(
          "Prediction results show association and should support decision-making, not replace business judgment."
        )
      )
    )
  })

  # ==========================================================
  # DATA PREVIEW TAB
  # ==========================================================

  output$preview_ui <- renderUI({
    if (!has_data()) return(no_data_msg())

    card(
      "Filtered Dataset Preview",
      DTOutput("data_preview_table")
    )
  })

  output$data_preview_table <- renderDT({
    datatable(
      filtered_data(),
      rownames = FALSE,
      options = list(pageLength = 12, scrollX = TRUE)
    )
  })


  # ==========================================================
  # SHARED CLEAN DATASET FOR ADVANCED MODULES
  # ==========================================================
  analysis_data <- reactive({
    d <- filtered_data()
    col <- function(nm) if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))

    out <- data.frame(
      Sales = d$Sales,
      Profit = d$Profit,
      Quantity = suppressWarnings(as.numeric(col("Quantity"))),
      Discount = suppressWarnings(as.numeric(col("Discount"))),
      Shipping_Days = suppressWarnings(as.numeric(col("Shipping_Days"))),
      Category = as.character(col("Category of Goods")),
      Sub_Category = as.character(col("Sub-Category")),
      Region = as.character(col("Region")),
      Outlet = as.character(col("Outlet Type")),
      Product = as.character(col("Product Name")),
      Order_Date = d$Order_Date,
      stringsAsFactors = FALSE
    )

    out$Margin <- ifelse(is.finite(out$Sales) & out$Sales > 0, out$Profit / out$Sales * 100, NA_real_)
    out$Profitable <- factor(ifelse(out$Profit > 0, "Profit", "Loss"), levels = c("Loss", "Profit"))
    out
  })

  numeric_choices <- c("Sales", "Profit", "Quantity", "Discount", "Shipping_Days", "Margin")

  # ==========================================================
  # TAB 4 › HYPOTHESIS TESTING
  # ==========================================================
  output$hyp_ui <- renderUI({
    if (!has_data()) return(no_data_msg())

    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("HYPOTHESES TESTED", "hyp_n_tests", "linear-gradient(135deg,#4A267A,#7C3AED)", "Parametric and non-parametric")),
        column(3, kpi("SIGNIFICANT AT α", "hyp_n_sig", "linear-gradient(135deg,#174F91,#2563EB)", "Reject H0 at chosen level")),
        column(3, kpi("SURVIVE HOLM CORRECTION", "hyp_n_holm", "linear-gradient(135deg,#0B6A74,#0891B2)", "After multiple-testing adjustment")),
        column(3, kpi("SALES DISTRIBUTION", "hyp_normality", "linear-gradient(135deg,#71404E,#BE3758)", "Shapiro-Wilk verdict"))
      ),

      fluidRow(
        column(
          3,
          card(
            "Test Settings",
            selectInput("hyp_alpha", "Significance level (α)",
                        choices = c("0.10" = 0.10, "0.05" = 0.05, "0.01" = 0.01), selected = 0.05),
            selectInput("hyp_var", "Numeric variable", choices = numeric_choices, selected = "Profit"),
            selectInput("hyp_group", "Compare across groups",
                        choices = c("Category", "Region", "Outlet", "Sub_Category")),
            p(class = "hint", "Holm correction controls the family-wise error rate when many tests are run together.")
          )
        ),
        column(9, card("Hypothesis Test Scoreboard", DTOutput("hyp_table")))
      ),

      fluidRow(
        column(6, card("Evidence Strength by Test", plotlyOutput("hyp_pvalue_chart", height = "430px"))),
        column(6, card("Bootstrap Distribution of the Mean (2,000 resamples)", plotlyOutput("hyp_boot_chart", height = "430px")))
      ),

      fluidRow(
        column(6, card("Group Means with 95% Confidence Intervals", plotlyOutput("hyp_group_ci", height = "360px"))),
        column(6, card("Distribution by Group", plotlyOutput("hyp_group_box", height = "360px")))
      ),

      fluidRow(
        column(5, card("Normal Q-Q Plot (selected variable)", plotlyOutput("hyp_qq", height = "380px"))),
        column(7, card("ANOVA · Kruskal-Wallis · Brown-Forsythe · Tukey HSD", verbatimTextOutput("hyp_group_text")))
      ),

      fluidRow(column(12, uiOutput("hyp_insights")))
    )
  })

  hyp_results <- reactive({
    r <- run_hypothesis_tests(analysis_data())
    validate(need(!is.null(r), "Not enough data to run hypothesis tests."))
    r
  })

  hyp_decided <- reactive({
    req(input$hyp_alpha)
    a <- as.numeric(input$hyp_alpha)
    r <- hyp_results()
    r$Decision <- ifelse(is.na(r$P_Value), "n/a",
                         ifelse(r$P_Value < a, "Reject H0", "Fail to reject H0"))
    r$Evidence <- ifelse(is.na(r$P_Value), "n/a",
                  ifelse(r$P_Value < 0.001, "Very strong",
                  ifelse(r$P_Value < 0.01, "Strong",
                  ifelse(r$P_Value < a, "Moderate", "Insufficient"))))
    r
  })

  output$hyp_n_tests <- renderText(nrow(hyp_results()))
  output$hyp_n_sig   <- renderText(sum(hyp_decided()$Decision == "Reject H0", na.rm = TRUE))
  output$hyp_n_holm  <- renderText({
    r <- hyp_results(); req(input$hyp_alpha)
    sum(r$Adj_P_Holm < as.numeric(input$hyp_alpha), na.rm = TRUE)
  })
  output$hyp_normality <- renderText({
    r <- hyp_results()
    p <- r$P_Value[r$Test == "Shapiro-Wilk · Sales"]
    if (length(p) == 0 || is.na(p)) "n/a" else if (p < 0.05) "Non-normal" else "Normal"
  })

  output$hyp_table <- renderDT({
    r <- hyp_decided()
    r <- r[, c("Test", "Null_Hypothesis", "Statistic", "P_Value", "Adj_P_Holm",
               "Effect_Size", "Effect_Measure", "Decision", "Evidence")]
    names(r) <- c("Test", "Null hypothesis (H0)", "Statistic", "p-value", "Holm p",
                  "Effect size", "Effect measure", "Decision", "Evidence")

    datatable(r, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE)) |>
      formatSignif(c("p-value", "Holm p"), 3) |>
      formatStyle(
        "Decision",
        color = styleEqual(c("Reject H0", "Fail to reject H0"), c(green, orange)),
        fontWeight = "bold"
      )
  })

  output$hyp_pvalue_chart <- renderPlotly({
    r <- hyp_decided(); a <- as.numeric(input$hyp_alpha)
    r <- r[!is.na(r$P_Value), ]
    validate(need(nrow(r) > 0, "No test results available."))
    r$Score <- -log10(pmax(r$P_Value, 1e-300))
    r <- r[order(r$Score), ]
    r$Test <- factor(r$Test, levels = r$Test)

    dark_plot(
      plot_ly(
        r, x = ~Score, y = ~Test, type = "bar", orientation = "h",
        marker = list(color = ifelse(r$P_Value < a, green, red)),
        hovertemplate = "%{y}<br>-log10(p) = %{x:.2f}<extra></extra>"
      ) |>
        layout(
          xaxis = list(title = "Evidence strength: −log10(p-value)", color = muted, gridcolor = border),
          yaxis = list(title = "", color = muted, tickfont = list(size = 9)),
          margin = list(l = 230, r = 20, t = 20, b = 50),
          shapes = list(vline(-log10(a))),
          showlegend = FALSE
        )
    )
  })

  boot_means <- reactive({
    req(input$hyp_var)
    x <- analysis_data()[[input$hyp_var]]
    x <- x[is.finite(x)]
    validate(need(length(x) >= 10, "Not enough data for bootstrapping."))
    set.seed(123)
    replicate(2000, mean(sample(x, length(x), replace = TRUE)))
  })

  output$hyp_boot_chart <- renderPlotly({
    b <- boot_means()
    ci <- quantile(b, c(0.025, 0.975))
    dark_plot(
      plot_ly(x = b, type = "histogram", nbinsx = 40, marker = list(color = purple)) |>
        layout(
          xaxis = list(title = paste("Bootstrap mean of", input$hyp_var,
                                     "| 95% CI:", round(ci[1], 2), "to", round(ci[2], 2)),
                       color = muted),
          yaxis = list(title = "Frequency", color = muted, gridcolor = border),
          shapes = list(vline(ci[[1]], red), vline(ci[[2]], red), vline(mean(b), green)),
          showlegend = FALSE
        )
    )
  })

  group_test_data <- reactive({
    req(input$hyp_var, input$hyp_group)
    d <- analysis_data()
    df <- data.frame(y = d[[input$hyp_var]], g = d[[input$hyp_group]], stringsAsFactors = FALSE)
    df <- df[is.finite(df$y) & !is.na(df$g), ]
    validate(need(nrow(df) >= 10, "Not enough complete records."))
    top <- names(sort(table(df$g), decreasing = TRUE))
    top <- top[seq_len(min(12, length(top)))]
    df <- df[df$g %in% top, ]
    df$g <- factor(df$g)
    validate(need(nlevels(df$g) >= 2, "At least two groups are required."))
    df
  })

  output$hyp_group_ci <- renderPlotly({
    df <- group_test_data()
    s <- df |>
      group_by(g) |>
      summarise(m = mean(y), se = sd(y) / sqrt(n()), .groups = "drop") |>
      mutate(ci = 1.96 * ifelse(is.na(se), 0, se))

    dark_plot(
      plot_ly(
        s, x = ~g, y = ~m, type = "scatter", mode = "markers",
        marker = list(color = cyan, size = 11),
        error_y = list(type = "data", array = s$ci, color = orange, thickness = 2)
      ) |>
        layout(
          xaxis = list(title = "", color = muted),
          yaxis = list(title = paste("Mean", input$hyp_var), color = muted, gridcolor = border),
          showlegend = FALSE
        )
    )
  })

  output$hyp_group_box <- renderPlotly({
    df <- group_test_data()
    dark_plot(
      plot_ly(df, x = ~g, y = ~y, type = "box", color = ~g, boxpoints = "outliers") |>
        layout(
          xaxis = list(title = "", color = muted),
          yaxis = list(title = input$hyp_var, color = muted, gridcolor = border),
          showlegend = FALSE
        )
    )
  })

  output$hyp_qq <- renderPlotly({
    req(input$hyp_var)
    x <- analysis_data()[[input$hyp_var]]
    x <- x[is.finite(x)]
    validate(need(length(x) >= 10, "Not enough data."))
    set.seed(1)
    if (length(x) > 3000) x <- sample(x, 3000)
    x <- sort(x)
    th <- qnorm(ppoints(length(x)))
    qs <- unname(quantile(x, c(0.25, 0.75))); tq <- qnorm(c(0.25, 0.75))
    slope <- (qs[2] - qs[1]) / (tq[2] - tq[1])
    intercept <- qs[1] - slope * tq[1]

    dark_plot(
      plot_ly(x = th, y = x, type = "scatter", mode = "markers",
              marker = list(color = cyan, size = 6, opacity = 0.55), name = "Observed") |>
        add_lines(x = range(th), y = intercept + slope * range(th),
                  name = "Normal reference", line = list(color = orange, width = 3)) |>
        layout(
          xaxis = list(title = "Theoretical quantiles", color = muted, gridcolor = border),
          yaxis = list(title = paste("Sample quantiles:", input$hyp_var), color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.2, y = 1.12)
        )
    )
  })

  output$hyp_group_text <- renderPrint({
    df <- group_test_data()
    fit <- aov(y ~ g, data = df)

    cat("ONE-WAY ANOVA (parametric)\n")
    print(summary(fit))

    cat("\nKRUSKAL-WALLIS (non-parametric)\n")
    print(kruskal.test(y ~ g, data = df))

    lv <- levene_test(df$y, df$g)
    cat("\nBROWN-FORSYTHE TEST (equal variances)\n")
    cat(sprintf("F = %.3f, p-value = %s\n", lv$stat, fmt_p(lv$p)))

    cat("\nTUKEY HSD: 8 most significant pairwise differences\n")
    tk <- TukeyHSD(fit)$g
    tk <- tk[order(tk[, "p adj"]), , drop = FALSE]
    print(round(head(tk, 8), 4))
  })

  output$hyp_insights <- renderUI({
    r <- hyp_decided(); a <- as.numeric(input$hyp_alpha)
    sig <- sum(r$Decision == "Reject H0", na.rm = TRUE)
    holm <- sum(r$Adj_P_Holm < a, na.rm = TRUE)
    eff <- r[!is.na(r$Effect_Size) & r$Effect_Measure != "Observed share", ]
    strongest <- if (nrow(eff) > 0) eff[which.max(abs(eff$Effect_Size)), ] else NULL

    div(
      class = "insight-card", style = "min-height:0;",
      h4("✦ Statistical Insights"),
      tags$ul(
        tags$li(paste0(sig, " of ", nrow(r), " hypotheses are rejected at α = ", a,
                       "; ", holm, " remain significant after Holm correction for multiple testing.")),
        if (!is.null(strongest)) tags$li(paste0(
          "The largest effect is ", strongest$Test, " (", strongest$Effect_Measure, " = ",
          strongest$Effect_Size, "). Judge practical importance from this size, not from the p-value.")),
        tags$li("Where Shapiro-Wilk rejects normality, the non-parametric partners (Wilcoxon, Mann-Whitney, Kruskal-Wallis) should be treated as the primary evidence."),
        tags$li("Bootstrap intervals show how precisely a mean is estimated. They do not test differences between groups.")
      )
    )
  })

  # ==========================================================
  # TAB 5 › REGRESSION LAB
  # ==========================================================
  output$reg_ui <- renderUI({
    if (!has_data()) return(no_data_msg())

    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("ADJUSTED R-SQUARED", "reg_adj", "linear-gradient(135deg,#4A267A,#7C3AED)", "Fit penalised for complexity")),
        column(3, kpi("RMSE (TRAINING)", "reg_rmse", "linear-gradient(135deg,#174F91,#2563EB)", "On the modelled scale")),
        column(3, kpi("5-FOLD CV RMSE", "reg_cv", "linear-gradient(135deg,#0B6A74,#0891B2)", "Out-of-sample error")),
        column(3, kpi("INFLUENTIAL POINTS", "reg_influential", "linear-gradient(135deg,#71404E,#BE3758)", "Cook's D above 4/n"))
      ),

      fluidRow(
        column(
          4,
          card(
            "Model Builder",
            selectInput("reg_target", "Dependent variable", choices = c("Profit", "Sales", "Margin", "Quantity")),
            selectInput("reg_type", "Model specification", choices = c(
              "Ordinary Least Squares" = "ols",
              "Log / asinh-transformed OLS" = "log",
              "Quadratic terms (non-linear)" = "quad",
              "Two-way interactions" = "interaction",
              "Stepwise AIC selection" = "step",
              "Robust regression (Huber)" = "robust",
              "Poisson GLM (count target)" = "poisson",
              "Negative binomial GLM (count target)" = "negbin"
            )),
            selectInput("reg_predictors", "Predictors",
                        choices = c("Quantity", "Discount", "Shipping_Days", "Category", "Region", "Outlet"),
                        selected = c("Quantity", "Discount", "Category"), multiple = TRUE),
            p(class = "hint", "Margin = Profit ÷ Sales × 100. Log/asinh handles skewed or negative targets. Robust regression down-weights outliers. Poisson / negative binomial suit counts such as Quantity (coefficients shown as incidence-rate ratios).")
          )
        ),
        column(8, card("Predictor Significance (t-values; |t| > 1.96 ≈ significant at 5%)",
                       plotlyOutput("reg_forest", height = "340px")))
      ),

      fluidRow(
        column(6, card("Residuals vs Fitted (linearity and variance)", plotlyOutput("reg_resid_fitted", height = "340px"))),
        column(6, card("Normal Q-Q of Residuals", plotlyOutput("reg_qq", height = "340px")))
      ),

      fluidRow(
        column(6, card("Scale-Location (heteroskedasticity)", plotlyOutput("reg_scale_loc", height = "340px"))),
        column(6, card("Cook's Distance (influential observations)", plotlyOutput("reg_cooks", height = "340px")))
      ),

      fluidRow(
        column(7, card("Actual vs Predicted", plotlyOutput("reg_actual_pred", height = "380px"))),
        column(5, card("Assumption Tests", DTOutput("reg_diag_table"), br(), h5("Multicollinearity (VIF)"), DTOutput("reg_vif_table")))
      ),

      fluidRow(
        column(7, card("Coefficient Table", DTOutput("reg_coef_table"))),
        column(5, uiOutput("reg_insights"))
      ),

      fluidRow(column(12, card("Specification Comparison (raw target · AIC / BIC · 5-fold CV · nested F-tests)", DTOutput("reg_compare_table")))),

      fluidRow(column(12, card("Full Model Summary", verbatimTextOutput("reg_summary_text"))))
    )
  })

  reg_model <- reactive({
    req(input$reg_target, input$reg_type, input$reg_predictors)
    d <- analysis_data()
    vars <- setdiff(input$reg_predictors, input$reg_target)
    validate(need(length(vars) >= 1, "Choose at least one predictor that differs from the dependent variable."))

    df <- d[, c(input$reg_target, vars), drop = FALSE]
    names(df)[1] <- "Target"
    df <- df[complete.cases(df) & is.finite(df$Target), ]
    for (v in vars) if (is.character(df[[v]])) df[[v]] <- factor(df[[v]])

    keep <- vars[vapply(vars, function(v) {
      x <- df[[v]]
      if (is.factor(x)) nlevels(droplevels(x)) > 1 else isTRUE(sd(x) > 0)
    }, logical(1))]

    validate(
      need(nrow(df) >= 40, "At least 40 complete records are needed."),
      need(length(keep) >= 1, "Choose at least one predictor with usable data.")
    )
    for (v in keep) if (is.factor(df[[v]])) df[[v]] <- droplevels(df[[v]])

    df$Y <- if (input$reg_type == "log") {
      if (min(df$Target) > 0) log(df$Target) else asinh(df$Target)
    } else df$Target

    nums <- keep[vapply(keep, function(v) is.numeric(df[[v]]), logical(1))]
    if (input$reg_type %in% c("poisson", "negbin")) {
      validate(need(all(df$Y >= 0) && all(abs(df$Y - round(df$Y)) < 1e-8),
                    "Poisson / negative binomial models need a non-negative whole-number target. Choose Quantity."))
    }

    term_text <- keep
    if (input$reg_type == "quad" && length(nums) > 0) {
      term_text <- c(term_text, paste0("I(", nums, "^2)"))
    }
    f <- if (input$reg_type == "interaction" && length(keep) >= 2) {
      as.formula(paste0("Y ~ (", paste(keep, collapse = " + "), ")^2"))
    } else {
      as.formula(paste("Y ~", paste(term_text, collapse = " + ")))
    }

    fit <- switch(
      input$reg_type,
      step = suppressWarnings(step(lm(f, data = df), direction = "both", trace = 0)),
      robust = MASS::rlm(f, data = df, maxit = 50),
      poisson = glm(f, data = df, family = poisson),
      negbin = MASS::glm.nb(f, data = df),
      lm(f, data = df)
    )

    list(fit = fit, df = df, vars = keep, type = input$reg_type)
  })

  reg_stats <- reactive({
    m <- reg_model()
    p <- length(coef(m$fit)) - 1
    met <- fit_metrics(m$df$Y, as.numeric(fitted(m$fit)), p)
    met$cv <- tryCatch(cv_rmse(formula(m$fit), m$df, m$type), error = function(e) NA_real_)
    met
  })

  output$reg_adj  <- renderText(paste0(round(reg_stats()$adj * 100, 1), "%"))
  output$reg_rmse <- renderText(comma(round(reg_stats()$rmse, 2)))
  output$reg_cv   <- renderText({
    v <- reg_stats()$cv
    if (is.na(v)) "n/a" else comma(round(v, 2))
  })
  output$reg_influential <- renderText({
    m <- reg_model()
    if (inherits(m$fit, "rlm")) return("n/a")
    cd <- cooks.distance(m$fit)
    comma(sum(cd > 4 / length(cd), na.rm = TRUE))
  })

  output$reg_forest <- renderPlotly({
    m <- reg_model()
    cf <- summary(m$fit)$coefficients
    d <- data.frame(Term = rownames(cf), T = cf[, 3], stringsAsFactors = FALSE)
    d <- d[d$Term != "(Intercept)", ]
    validate(need(nrow(d) > 0, "No predictors in the final model."))
    d <- d[order(abs(d$T), decreasing = TRUE), ]
    d <- head(d, 15)
    d <- d[order(abs(d$T)), ]
    d$Term <- factor(d$Term, levels = d$Term)

    dark_plot(
      plot_ly(d, x = ~T, y = ~Term, type = "bar", orientation = "h",
              marker = list(color = ifelse(abs(d$T) > 1.96, green, red))) |>
        layout(
          xaxis = list(title = "t-value (z-value for GLMs)", color = muted, gridcolor = border),
          yaxis = list(title = "", color = muted),
          margin = list(l = 170, r = 20, t = 20, b = 50),
          shapes = list(vline(1.96), vline(-1.96)),
          showlegend = FALSE
        )
    )
  })

  reg_plot_data <- reactive({
    m <- reg_model()
    d <- data.frame(Fitted = as.numeric(fitted(m$fit)), Resid = as.numeric(resid_of(m$fit)))
    d$Z <- d$Resid / sd(d$Resid)
    set.seed(5)
    if (nrow(d) > 3000) d <- d[sample(nrow(d), 3000), ]
    d
  })

  output$reg_resid_fitted <- renderPlotly({
    d <- reg_plot_data()
    lo <- lowess(d$Fitted, d$Resid)
    dark_plot(
      plot_ly(d, x = ~Fitted, y = ~Resid, type = "scatter", mode = "markers",
              marker = list(color = cyan, size = 6, opacity = 0.45), name = "Residuals") |>
        add_lines(x = lo$x, y = lo$y, name = "LOWESS trend", line = list(color = orange, width = 3)) |>
        layout(
          xaxis = list(title = "Fitted values", color = muted, gridcolor = border),
          yaxis = list(title = "Residuals", color = muted, gridcolor = border),
          shapes = list(hline(0, red)),
          legend = list(orientation = "h", x = 0.2, y = 1.12)
        )
    )
  })

  output$reg_qq <- renderPlotly({
    d <- reg_plot_data()
    z <- sort(d$Z)
    th <- qnorm(ppoints(length(z)))
    dark_plot(
      plot_ly(x = th, y = z, type = "scatter", mode = "markers",
              marker = list(color = purple, size = 6, opacity = 0.55), name = "Residuals") |>
        add_lines(x = range(th), y = range(th), name = "Normal reference",
                  line = list(color = green, dash = "dash", width = 2)) |>
        layout(
          xaxis = list(title = "Theoretical quantiles", color = muted, gridcolor = border),
          yaxis = list(title = "Standardised residuals", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.2, y = 1.12)
        )
    )
  })

  output$reg_scale_loc <- renderPlotly({
    d <- reg_plot_data()
    d$Root <- sqrt(abs(d$Z))
    lo <- lowess(d$Fitted, d$Root)
    dark_plot(
      plot_ly(d, x = ~Fitted, y = ~Root, type = "scatter", mode = "markers",
              marker = list(color = blue, size = 6, opacity = 0.45), name = "Observations") |>
        add_lines(x = lo$x, y = lo$y, name = "Trend", line = list(color = orange, width = 3)) |>
        layout(
          xaxis = list(title = "Fitted values", color = muted, gridcolor = border),
          yaxis = list(title = "√|Standardised residual|", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.3, y = 1.12)
        )
    )
  })

  output$reg_cooks <- renderPlotly({
    m <- reg_model()
    validate(need(!inherits(m$fit, "rlm"), "Cook's distance applies to least-squares models, not robust regression."))
    cd <- as.numeric(cooks.distance(m$fit))
    thr <- 4 / length(cd)
    d <- data.frame(Obs = seq_along(cd), Cook = cd)
    dark_plot(
      plot_ly(d, x = ~Obs, y = ~Cook, type = "scatter", mode = "markers",
              marker = list(color = ifelse(d$Cook > thr, red, blue), size = 5, opacity = 0.6)) |>
        layout(
          xaxis = list(title = "Observation", color = muted, gridcolor = border),
          yaxis = list(title = "Cook's distance", color = muted, gridcolor = border),
          shapes = list(hline(thr)),
          showlegend = FALSE
        )
    )
  })

  output$reg_actual_pred <- renderPlotly({
    m <- reg_model()
    d <- data.frame(Actual = m$df$Y, Predicted = as.numeric(fitted(m$fit)))
    set.seed(8)
    if (nrow(d) > 4000) d <- d[sample(nrow(d), 4000), ]
    lim <- range(c(d$Actual, d$Predicted))
    dark_plot(
      plot_ly(d, x = ~Actual, y = ~Predicted, type = "scatter", mode = "markers",
              marker = list(color = cyan, size = 7, opacity = 0.5), name = "Observations") |>
        add_lines(x = lim, y = lim, name = "Perfect fit", line = list(color = green, dash = "dash", width = 2)) |>
        layout(
          xaxis = list(title = "Actual", color = muted, gridcolor = border),
          yaxis = list(title = "Predicted", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.3, y = 1.12)
        )
    )
  })

  output$reg_diag_table <- renderDT({
    m <- reg_model()
    res <- as.numeric(resid_of(m$fit)); fv <- as.numeric(fitted(m$fit)); n <- length(res)
    rows <- list()

    bp <- n * summary(lm(res^2 ~ fv))$r.squared
    rows[[1]] <- data.frame(Test = "Breusch-Pagan", Checks = "Constant variance",
                            Statistic = bp, P_Value = pchisq(bp, 1, lower.tail = FALSE))

    m2 <- mean((res - mean(res))^2)
    sk <- mean((res - mean(res))^3) / m2^1.5
    ku <- mean((res - mean(res))^4) / m2^2
    jb <- n / 6 * (sk^2 + (ku - 3)^2 / 4)
    rows[[2]] <- data.frame(Test = "Jarque-Bera", Checks = "Normal residuals",
                            Statistic = jb, P_Value = pchisq(jb, 2, lower.tail = FALSE))

    set.seed(3)
    sw <- tryCatch(shapiro.test(if (n > 5000) sample(res, 5000) else res), error = function(e) NULL)
    if (!is.null(sw)) rows[[length(rows) + 1]] <- data.frame(
      Test = "Shapiro-Wilk", Checks = "Normal residuals",
      Statistic = as.numeric(sw$statistic), P_Value = sw$p.value)

    if (!inherits(m$fit, "rlm") && !inherits(m$fit, "glm")) {
      rs <- tryCatch({
        df <- m$df
        df$fit_sq <- fv^2; df$fit_cu <- fv^3
        f0 <- formula(m$fit)
        f1 <- update(f0, . ~ . + fit_sq + fit_cu)
        a <- anova(lm(f0, data = df), lm(f1, data = df))
        data.frame(Test = "Ramsey RESET", Checks = "Correct functional form",
                   Statistic = a$F[2], P_Value = a$`Pr(>F)`[2])
      }, error = function(e) NULL)
      if (!is.null(rs)) rows[[length(rows) + 1]] <- rs
    }

    if (inherits(m$fit, "glm")) {
      rows <- Filter(function(r) r$Test != "Breusch-Pagan", rows)
      pear <- sum(residuals(m$fit, type = "pearson")^2); dfr <- df.residual(m$fit)
      rows[[length(rows) + 1]] <- data.frame(Test = "Pearson dispersion", Checks = "No over-dispersion (ratio near 1)",
                                             Statistic = pear / dfr, P_Value = pchisq(pear, dfr, lower.tail = FALSE))
    }

    out <- do.call(rbind, rows)
    out$Verdict <- ifelse(out$P_Value < 0.05, "Violated", "Satisfied")
    datatable(out, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |>
      formatSignif(c("Statistic", "P_Value"), 3) |>
      formatStyle("Verdict", color = styleEqual(c("Satisfied", "Violated"), c(green, orange)), fontWeight = "bold")
  })

  output$reg_vif_table <- renderDT({
    m <- reg_model()
    v <- vif_table(m$df, m$vars)
    validate(need(!is.null(v), "VIF needs at least one numeric predictor and one other predictor."))
    v$Verdict <- ifelse(v$VIF > 5, "High collinearity", "Acceptable")
    datatable(v, rownames = FALSE, options = list(dom = "t")) |>
      formatRound("VIF", 2) |>
      formatStyle("Verdict", color = styleEqual(c("Acceptable", "High collinearity"), c(green, orange)), fontWeight = "bold")
  })

  output$reg_coef_table <- renderDT({
    m <- reg_model()
    cf <- as.data.frame(summary(m$fit)$coefficients)
    names(cf) <- if (ncol(cf) == 4) c("Estimate", "Std_Error", "t_value", "P_Value") else c("Estimate", "Std_Error", "t_value")
    cf <- cbind(Term = rownames(cf), cf)
    if (inherits(m$fit, "glm")) cf$IRR <- exp(cf$Estimate)
    if ("P_Value" %in% names(cf)) {
      cf$Signif <- as.character(cut(cf$P_Value, c(-Inf, 0.001, 0.01, 0.05, 0.1, Inf),
                                    labels = c("***", "**", "*", ".", "")))
    }
    num_cols <- intersect(c("Estimate", "Std_Error", "t_value", "P_Value", "IRR"), names(cf))
    datatable(cf, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE)) |>
      formatSignif(num_cols, 4)
  })

  output$reg_summary_text <- renderPrint({
    m <- reg_model()
    print(summary(m$fit))
  })

  output$reg_insights <- renderUI({
    m <- reg_model(); s <- reg_stats()
    cf <- summary(m$fit)$coefficients
    cf <- cf[rownames(cf) != "(Intercept)", , drop = FALSE]
    top <- if (nrow(cf) > 0) rownames(cf)[which.max(abs(cf[, 3]))] else "n/a"
    n_sig <- sum(abs(cf[, 3]) > 1.96)

    div(
      class = "insight-card", style = "min-height:0;",
      h4("✦ Regression Insights"),
      tags$ul(
        tags$li(paste0("The model explains ", round(s$r2 * 100, 1), "% of the variation (adjusted ",
                       round(s$adj * 100, 1), "%).")),
        tags$li(paste0(n_sig, " of ", nrow(cf), " model terms are statistically significant; ",
                       top, " has the strongest signal.")),
        tags$li("Cross-validated RMSE shows how the model would perform on unseen transactions, so it is a better guide than in-sample fit."),
        tags$li("Check the assumption tests: if variance is non-constant, prefer the robust or transformed specification.")
      )
    )
  })

  # ==========================================================
  # TAB 5 › MACHINE LEARNING
  # ==========================================================
  output$ml_ui <- renderUI({
    if (!has_data()) return(no_data_msg())

    tagList(
      stat_css,
      uiOutput("ml_status"),
      fluidRow(
        column(3, kpi("BEST MODEL (AUC)", "ml_best_model", g1, "Order outcome classifier")),
        column(3, kpi("BEST AUC", "ml_best_auc", g2, "Area under ROC curve (hold-out)")),
        column(3, kpi("BEST ACCURACY", "ml_best_acc", g3, "On the hold-out test set")),
        column(3, kpi("5-FOLD CV AUC (BEST)", "ml_best_cv", g4, "Mean ± SD across folds"))
      ),

      fluidRow(
        column(
          3,
          card(
            "Training Settings",
            sliderInput("ml_split", "Training share (%)", min = 60, max = 90, value = 70, step = 5),
            numericInput("ml_seed", "Random seed", value = 2026, min = 1, step = 1),
            sliderInput("ml_cutoff", "Classification threshold", min = 0.2, max = 0.8, value = 0.5, step = 0.05),
            selectInput("ml_reg_target", "Regression target", choices = c("Profit", "Sales")),
            actionButton("ml_run", "Train / Re-train Models", class = "btn-train"),
            actionButton("ml_cv_run", "Run 5-fold cross-validation", class = "btn-cv"),
            p(class = "hint", "Six classifiers: Logistic Regression, LDA, Decision Tree, Random Forest, Neural Network and k-Nearest Neighbours."),
            p(class = "hint", "Models train automatically on up to 4,000 orders (a few seconds). Cross-validation is a separate, slower check (about 20–40 seconds).")
          )
        ),
        column(9, card("Classification Model Comparison", DTOutput("ml_class_table")))
      ),

      fluidRow(
        column(6, card("ROC Curves (hold-out test set)", plotlyOutput("ml_roc", height = "400px"))),
        column(6, card("5-Fold Cross-Validated AUC (± 1 SD)", plotlyOutput("ml_cv_chart", height = "400px")))
      ),

      fluidRow(
        column(6, card("Confusion Matrix (best model)", plotlyOutput("ml_confusion", height = "380px"))),
        column(6, card("Cumulative Gains: Catching the Weaker Class of Orders", plotlyOutput("ml_gains", height = "380px")))
      ),

      fluidRow(
        column(6, card("Random Forest Feature Importance", plotlyOutput("ml_importance", height = "360px"))),
        column(6, card("Logistic Regression Odds Ratios", DTOutput("ml_logit_table")))
      ),

      fluidRow(
        column(6, card("Decision Tree Rules", verbatimTextOutput("ml_tree_text"))),
        column(6, card("McNemar Test: Is the Best Model Really Better?", verbatimTextOutput("ml_mcnemar")))
      ),

      fluidRow(
        column(6, card("Regression Models: Test-Set Accuracy", DTOutput("ml_reg_table"),
                       br(), selectInput("ml_reg_view", "Plot predictions for",
                                         choices = c("Linear Regression", "Decision Tree", "Random Forest", "Neural Network"),
                                         selected = "Random Forest"))),
        column(6, card("Regression Feature Importance (Random Forest)", plotlyOutput("ml_reg_importance", height = "380px")))
      ),

      fluidRow(column(12, card("Actual vs Predicted (test set)", plotlyOutput("ml_reg_pred", height = "380px")))),

      fluidRow(column(12, uiOutput("ml_insights")))
    )
  })

  # Settings are read with defaults so the models train the moment the tab opens,
  # even before the sliders have loaded. Clicking the button retrains with new settings.
  ml_settings <- reactive({
    input$ml_run
    isolate(list(
      split  = input$ml_split %||% 70,
      seed   = as.integer(input$ml_seed %||% 2026),
      target = input$ml_reg_target %||% "Profit"
    ))
  })
  
  ml_class <- reactive({
    st <- ml_settings()
    d <- analysis_data()
    
    # If (almost) every order is profitable there is nothing to learn for "profit vs loss".
    # Then the models predict HIGH-margin vs LOW-margin orders, split at the median margin.
    n_loss <- sum(d$Profitable == "Loss", na.rm = TRUE)
    n_prof <- sum(d$Profitable == "Profit", na.rm = TRUE)
    mode <- "loss"; cut_val <- NA_real_; basis_name <- ""
    if (min(n_loss, n_prof) < max(30, 0.02 * (n_loss + n_prof))) {
      use_margin <- sum(is.finite(d$Margin)) > 30
      basis <- if (use_margin) d$Margin else d$Profit
      basis_name <- if (use_margin) "profit margin" else "profit"
      cut_val <- median(basis, na.rm = TRUE)
      d$Profitable <- factor(ifelse(basis >= cut_val, "Profit", "Loss"), levels = c("Loss", "Profit"))
      mode <- "margin"
    }
    vars <- usable_vars(d, c("Sales", "Quantity", "Discount", "Shipping_Days", "Category", "Region", "Outlet"))
    validate(need(length(vars) >= 2, "At least two usable predictors are required."))

    df <- d[, c("Profitable", vars), drop = FALSE]
    df <- df[complete.cases(df), ]
    for (v in vars) if (is.character(df[[v]])) df[[v]] <- factor(df[[v]])
    validate(
      need(nrow(df) >= 100, "At least 100 complete records are needed."),
      need(length(unique(df$Profitable)) == 2, "The selected data has only one type of order (all high or all low margin). Widen the Category / Region / Year filters.")
    )

    t0 <- Sys.time()
    set.seed(st$seed)
    if (nrow(df) > 4000) df <- df[sample(nrow(df), 4000), ]   # keeps training to a few seconds
    idx <- sample(seq_len(nrow(df)), floor(st$split / 100 * nrow(df)))
    train <- df[idx, ]; test <- df[-idx, ]
    validate(need(length(unique(train$Profitable)) == 2 && length(unique(test$Profitable)) == 2,
                  "The train/test split must contain both profit and loss records. Try another seed or widen the filters."))
    
    res <- withProgress(message = "Training six machine-learning models…", value = 0.3, {
      tryCatch({
        X <- scaled_mm(df[, vars, drop = FALSE], idx)
        classifier_probs(train, test, X$train, X$test, ntree = 100)
      }, error = function(e) e)
    })
    if (inherits(res, "error")) validate(need(FALSE, paste("Model training failed:", conditionMessage(res))))
    validate(need(length(res$probs) > 0, "None of the models could be fitted on this selection."))
    
    list(models = res$models, test = test, probs = res$probs, k = res$k, df = df, vars = vars,
         n_train = nrow(train), n_test = nrow(test), seed = st$seed,
         mode = mode, cut_val = cut_val, basis_name = basis_name, n_loss = n_loss,
         lab = if (mode == "loss") c(Loss = "Loss", Profit = "Profit") else c(Loss = "Low margin", Profit = "High margin"),
         secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1))
  })
  
  # Cross-validation runs only when its button is clicked (it is the slow part)
  ml_cv <- reactiveVal(NULL)
  observeEvent(ml_settings(), ml_cv(NULL))
  observeEvent(input$ml_cv_run, {
    m <- tryCatch(ml_class(), error = function(e) NULL)
    if (is.null(m)) return()
    withProgress(message = "Running 5-fold cross-validation…", value = 0.3, {
      cv <- tryCatch(cv_auc(m$df, m$vars, m$seed), error = function(e) NULL)
    })
    if (is.null(cv)) showNotification("Cross-validation could not be completed on this selection.", type = "warning")
    ml_cv(cv)
  })
  
  output$ml_status <- renderUI({
    m <- tryCatch(ml_class(), error = function(e) e)
    if (inherits(m, "error")) {
      return(div(class = "ml-status err", tags$b("⚠ Models could not be trained. "), conditionMessage(m)))
    }
    target_note <- if (m$mode == "margin") {
      paste0("Note: your data has only ", comma(m$n_loss), " loss-making orders, which is too few to learn from, ",
             "so the models predict HIGH-margin vs LOW-margin orders (split at the median ", m$basis_name, " of ",
             if (m$basis_name == "profit margin") paste0(round(m$cut_val, 1), "%") else money(m$cut_val), "). ")
    } else ""
    div(class = "ml-status ok",
        tags$b("✔ Models trained. "), target_note,
        paste0(length(m$probs), " classifiers fitted on ", comma(m$n_train), " training orders and tested on ",
               comma(m$n_test), " unseen orders in ", m$secs, " seconds. ",
               "Click 'Run 5-fold cross-validation' for the stability check."))
  })

  ml_class_eval <- reactive({
    m <- ml_class(); cutoff <- input$ml_cutoff %||% 0.5
    ev <- do.call(rbind, lapply(names(m$probs), function(nm) {
      p <- m$probs[[nm]]
      mt <- class_metrics(m$test$Profitable, p, cutoff)
      data.frame(Model = nm, Accuracy = mt$acc, Precision = mt$prec, Recall = mt$rec,
                 F1 = mt$f1, AUC = auc_calc(m$test$Profitable, p),
                 Brier = mean((p - (m$test$Profitable == "Profit"))^2),
                 stringsAsFactors = FALSE)
    }))
    cv <- ml_cv()
    if (!is.null(cv)) ev <- merge(ev, cv, by = "Model", all.x = TRUE, sort = FALSE)
    ev[order(-ev$AUC), ]
  })

  ml_best_name <- reactive({
    ev <- ml_class_eval()
    ev$Model[which.max(replace(ev$AUC, is.na(ev$AUC), -1))]
  })

  output$ml_best_model <- renderText(ml_best_name())
  output$ml_best_auc <- renderText({
    ev <- ml_class_eval(); round(max(ev$AUC, na.rm = TRUE), 3)
  })
  output$ml_best_acc <- renderText({
    ev <- ml_class_eval()
    percent(ev$Accuracy[ev$Model == ml_best_name()], accuracy = 0.1)
  })

  output$ml_class_table <- renderDT({
    ev <- ml_class_eval()
    num <- intersect(c("Accuracy", "Precision", "Recall", "F1", "AUC", "Brier", "CV_AUC", "CV_SD"), names(ev))
    datatable(ev, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |>
      formatRound(num, 3) |>
      formatStyle("AUC", fontWeight = "bold", color = green) |>
      formatStyle("Model", target = "row", backgroundColor = styleEqual(ev$Model[1], "#1F4A3C"))
  })

  output$ml_roc <- renderPlotly({
    m <- ml_class()
    cols <- c("Logistic Regression" = cyan, "LDA" = blue, "Decision Tree" = orange,
              "Random Forest" = green, "Neural Network" = pink, "k-Nearest Neighbours" = purple)
    fig <- plot_ly()
    for (nm in names(m$probs)) {
      r <- roc_points(m$test$Profitable, m$probs[[nm]])
      auc <- auc_calc(m$test$Profitable, m$probs[[nm]])
      fig <- add_lines(fig, x = r$FPR, y = r$TPR,
                       name = paste0(nm, " (AUC ", round(auc, 3), ")"),
                       line = list(color = unname(cols[nm]), width = 3))
    }
    fig <- add_lines(fig, x = c(0, 1), y = c(0, 1), name = "Random guess",
                     line = list(color = muted, dash = "dash", width = 2))
    dark_plot(
      fig |> layout(
        xaxis = list(title = "False positive rate", color = muted, gridcolor = border),
        yaxis = list(title = "True positive rate", color = muted, gridcolor = border),
        legend = list(orientation = "h", x = 0, y = 1.15)
      )
    )
  })

  output$ml_confusion <- renderPlotly({
    m <- ml_class(); cut <- input$ml_cutoff %||% 0.5
    best <- ml_best_name()
    pred <- factor(ifelse(m$probs[[best]] >= cut, "Profit", "Loss"), levels = c("Loss", "Profit"))
    tab <- table(Actual = m$test$Profitable, Predicted = pred)
    z <- matrix(as.numeric(tab), 2, 2)
    xs <- paste("Predicted", m$lab); ys <- paste("Actual", m$lab)
    ann <- list()
    for (i in 1:2) for (j in 1:2) {
      ann[[length(ann) + 1]] <- list(x = xs[j], y = ys[i], text = comma(z[i, j]),
                                     showarrow = FALSE, font = list(color = "white", size = 20))
    }
    dark_plot(
      plot_ly(z = z, x = xs, y = ys, type = "heatmap",
              colorscale = list(c(0, "#12163A"), c(1, purple)), showscale = FALSE) |>
        layout(
          title = list(text = paste0(best, " at threshold ", cut), font = list(size = 13, color = text)),
          annotations = ann,
          xaxis = list(color = muted), yaxis = list(color = muted)
        )
    )
  })

  output$ml_importance <- renderPlotly({
    rf <- ml_class()$models$rf
    validate(need(!is.null(rf), "Random Forest could not be fitted on this selection."))
    imp <- randomForest::importance(rf, type = 2)
    d <- data.frame(Feature = rownames(imp), Importance = as.numeric(imp[, 1]))
    d <- d[order(d$Importance), ]
    d$Feature <- factor(d$Feature, levels = d$Feature)
    dark_plot(
      plot_ly(d, x = ~Importance, y = ~Feature, type = "bar", orientation = "h",
              marker = list(color = purple)) |>
        layout(
          xaxis = list(title = "Mean decrease in Gini impurity", color = muted, gridcolor = border),
          yaxis = list(title = "", color = muted),
          margin = list(l = 110, r = 20, t = 20, b = 50), showlegend = FALSE
        )
    )
  })

  output$ml_logit_table <- renderDT({
    fit <- ml_class()$models$glm
    validate(need(!is.null(fit), "Logistic regression could not be fitted on this selection."))
    cf <- summary(fit)$coefficients
    ci <- suppressMessages(confint.default(fit))[rownames(cf), , drop = FALSE]
    out <- data.frame(Term = rownames(cf), Odds_Ratio = exp(cf[, 1]),
                      CI_Low = exp(ci[, 1]), CI_High = exp(ci[, 2]), P_Value = cf[, 4],
                      stringsAsFactors = FALSE)
    out <- out[out$Term != "(Intercept)", ]
    datatable(out, rownames = FALSE, options = list(pageLength = 6, scrollX = TRUE)) |>
      formatSignif(c("Odds_Ratio", "CI_Low", "CI_High", "P_Value"), 3)
  })

  output$ml_tree_text <- renderPrint({
    tr <- ml_class()$models$tree
    validate(need(!is.null(tr), "Decision tree could not be fitted on this selection."))
    print(tr)
  })

  ml_reg <- reactive({
    st <- ml_settings()
    d <- analysis_data(); target <- st$target
    cands <- c(if (target == "Profit") "Sales", "Quantity", "Discount", "Shipping_Days", "Category", "Region", "Outlet")
    vars <- usable_vars(d, cands)
    validate(need(length(vars) >= 2, "At least two usable predictors are required."))

    df <- d[, c(target, vars), drop = FALSE]
    names(df)[1] <- "Target"
    df <- df[complete.cases(df) & is.finite(df$Target), ]
    for (v in vars) if (is.character(df[[v]])) df[[v]] <- factor(df[[v]])
    validate(need(nrow(df) >= 100, "At least 100 complete records are needed."))

    set.seed(st$seed)
    if (nrow(df) > 4000) df <- df[sample(nrow(df), 4000), ]
    idx <- sample(seq_len(nrow(df)), floor(st$split / 100 * nrow(df)))
    train <- df[idx, ]; test <- df[-idx, ]

    X <- scaled_mm(df[, vars, drop = FALSE], idx)
    ymu <- mean(train$Target); ysd <- sd(train$Target); if (!is.finite(ysd) || ysd == 0) ysd <- 1
    nn_fit <- tryCatch({
      set.seed(1)
      nnet::nnet(X$train, (train$Target - ymu) / ysd, size = 6, decay = 0.05,
                 linout = TRUE, maxit = 400, trace = FALSE)
    }, error = function(e) NULL)

    fit_or_null <- function(expr) tryCatch(expr, error = function(e) NULL)
    lm_fit   <- fit_or_null(lm(Target ~ ., data = train))
    tree_fit <- fit_or_null(rpart(Target ~ ., data = train, method = "anova",
                                  control = rpart.control(cp = 0.005, maxdepth = 6)))
    rf_fit   <- fit_or_null(randomForest(Target ~ ., data = train, ntree = 100, importance = TRUE))
    pr <- function(f, newdata) if (is.null(f)) NULL else fit_or_null(as.numeric(predict(f, newdata)))

    preds <- list(
      "Linear Regression" = pr(lm_fit, test),
      "Decision Tree" = pr(tree_fit, test),
      "Random Forest" = pr(rf_fit, test),
      "Neural Network" = if (is.null(nn_fit)) NULL else as.numeric(predict(nn_fit, X$test)) * ysd + ymu
    )
    preds <- preds[!vapply(preds, is.null, logical(1))]
    validate(need(length(preds) > 0, "No regression model could be fitted on this selection."))
    list(rf = rf_fit, test = test, preds = preds, target = target)
  })

  output$ml_reg_table <- renderDT({
    m <- ml_reg()
    out <- do.call(rbind, lapply(names(m$preds), function(nm) {
      s <- reg_scores(m$test$Target, m$preds[[nm]])
      data.frame(Model = nm, RMSE = s[["RMSE"]], MAE = s[["MAE"]], R_squared = s[["R2"]])
    }))
    datatable(out, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |>
      formatRound(c("RMSE", "MAE"), 2) |>
      formatRound("R_squared", 3)
  })

  output$ml_reg_pred <- renderPlotly({
    m <- ml_reg(); view <- input$ml_reg_view %||% "Random Forest"
    if (is.null(m$preds[[view]])) view <- names(m$preds)[1]
    d <- data.frame(Actual = m$test$Target, Predicted = m$preds[[view]])
    d <- d[is.finite(d$Predicted), ]
    lim <- range(c(d$Actual, d$Predicted))
    dark_plot(
      plot_ly(d, x = ~Actual, y = ~Predicted, type = "scatter", mode = "markers",
              marker = list(color = cyan, size = 7, opacity = 0.5), name = view) |>
        add_lines(x = lim, y = lim, name = "Perfect prediction",
                  line = list(color = green, dash = "dash", width = 2)) |>
        layout(
          xaxis = list(title = paste("Actual", m$target, "(₹)"), color = muted, gridcolor = border),
          yaxis = list(title = paste("Predicted", m$target, "(₹)"), color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.2, y = 1.12)
        )
    )
  })

  output$ml_reg_importance <- renderPlotly({
    rf <- ml_reg()$rf
    validate(need(!is.null(rf), "Random Forest could not be fitted on this selection."))
    imp <- randomForest::importance(rf, type = 1)
    d <- data.frame(Feature = rownames(imp), Importance = as.numeric(imp[, 1]))
    d <- d[order(d$Importance), ]
    d$Feature <- factor(d$Feature, levels = d$Feature)
    dark_plot(
      plot_ly(d, x = ~Importance, y = ~Feature, type = "bar", orientation = "h",
              marker = list(color = green)) |>
        layout(
          xaxis = list(title = "% increase in MSE when permuted", color = muted, gridcolor = border),
          yaxis = list(title = "", color = muted),
          margin = list(l = 110, r = 20, t = 20, b = 50), showlegend = FALSE
        )
    )
  })

  output$ml_insights <- renderUI({
    ev <- ml_class_eval(); best <- ml_best_name()
    row <- ev[ev$Model == best, ]
    rg <- ml_reg()
    sc <- do.call(rbind, lapply(names(rg$preds), function(nm) {
      s <- reg_scores(rg$test$Target, rg$preds[[nm]]); data.frame(Model = nm, R2 = s[["R2"]])
    }))

    div(
      class = "insight-card", style = "min-height:0;",
      h4("✦ Machine Learning Insights"),
      tags$ul(
        tags$li(paste0(best, " is the strongest classifier (AUC ", round(row$AUC, 3),
                       ", accuracy ", percent(row$Accuracy, accuracy = 0.1),
                       ") on data it never saw during training.")),
        tags$li(paste0("For ", rg$target, " prediction, ", sc$Model[which.max(sc$R2)],
                       " performs best with a test R-squared of ", round(max(sc$R2), 3), ".")),
        tags$li(paste0("Random Forest importance and logistic odds ratios show which factors (for example discounting) separate ", tolower(ml_class()$lab[["Profit"]]), " from ", tolower(ml_class()$lab[["Loss"]]), " orders.")),
        tags$li("Cross-validated AUC and the McNemar test check that the winning model is genuinely better, not just lucky on one split."),
        tags$li(paste0("Raising the classification threshold flags more ", tolower(ml_class()$lab[["Loss"]]), " orders (higher recall for them) at the cost of more false alarms."))
      )
    )
  })

  # ==========================================================
  # ADVANCED MODULES — now nested inside tabs 2 to 5
  # ==========================================================

  # ---------------- Tab 3 › K-Means Clustering ----------------
  output$cluster_ui <- renderUI({
    if (!has_data()) return(no_data_msg())
    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("CLUSTER FIT (BSS/TSS)", "adv_kpi_cluster", g1, "Variance explained by clusters")),
        column(3, kpi("SILHOUETTE SCORE", "adv_kpi_sil", g2, ">0.50 strong · 0.25–0.50 reasonable")),
        column(3, kpi("CALINSKI-HARABASZ", "adv_kpi_ch", g3, "Higher = better-separated clusters")),
        column(3, kpi("AGREEMENT WITH WARD", "adv_kpi_ari", g4, "Adjusted Rand index vs hierarchical"))
      ),
      fluidRow(
        column(
          3,
          card(
            "Cluster Settings",
            sliderInput("adv_k", "Number of clusters (k)", min = 2, max = 8, value = 4, step = 1),
            p(class = "hint", "K-means on standardised, log-scaled Recency, Frequency and Monetary value. Cluster 1 is always the highest-value group."),
            p(class = "hint", "k is validated three ways: elbow, silhouette, and agreement with an independent Ward hierarchical clustering.")
          )
        ),
        column(5, card("Elbow Method: Total Within-Cluster Variance", plotlyOutput("adv_elbow", height = "300px"))),
        column(4, card("Average Silhouette Width by k", plotlyOutput("adv_sil_k", height = "300px")))
      ),
      fluidRow(
        column(7, card("Customer Clusters (PCA projection)", plotlyOutput("adv_cluster_plot", height = "400px"))),
        column(5, card("Cluster Profiles", DTOutput("adv_cluster_table")), uiOutput("adv_cluster_insight"))
      ),
      fluidRow(
        column(6, card("Cluster Validation & Significance Tests", DTOutput("adv_cluster_valid"))),
        column(6, card("Ward Hierarchical Clustering (150-customer sample)", plotlyOutput("adv_dendro", height = "360px")))
      )
    )
  })

  # ---------------- Tab 3 › Principal Components ----------------
  output$pca_ui <- renderUI({
    if (!has_data()) return(no_data_msg())
    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("PC1 + PC2 VARIANCE", "adv_kpi_pca", g1, "Information in two components")),
        column(3, kpi("COMPONENTS RETAINED", "adv_kpi_kaiser", g2, "Kaiser rule: eigenvalue > 1")),
        column(3, kpi("KMO ADEQUACY", "adv_kpi_kmo", g3, "> 0.5 means PCA is appropriate")),
        column(3, kpi("BARTLETT SPHERICITY", "adv_kpi_bart", g4, "p < 0.05 → variables are correlated"))
      ),
      fluidRow(
        column(5, card("Scree Plot", plotlyOutput("adv_scree", height = "360px"))),
        column(7, card("Variable Loadings (PC1 to PC3)", plotlyOutput("adv_loadings", height = "360px")))
      ),
      fluidRow(column(12, card("Transactions on PC1 vs PC2 (coloured by Category)", plotlyOutput("adv_pca_scatter", height = "420px"))))
    )
  })

  # ---------------- Tab 5 › Time-Series Forecasting ----------------
  output$forecast_ui <- renderUI({
    if (!has_data()) return(no_data_msg())
    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("NEXT-MONTH FORECAST", "adv_kpi_forecast", g1, "From the best back-tested model")),
        column(3, kpi("BEST MODEL", "adv_kpi_best_ts", g2, "Lowest 6-month back-test RMSE")),
        column(3, kpi("BACK-TEST MAPE", "adv_kpi_mape", g3, "Average % error, last 6 months")),
        column(3, kpi("TREND (MANN-KENDALL)", "adv_kpi_trend", g4, "Kendall tau and significance"))
      ),
      fluidRow(
        column(
          3,
          card(
            "Forecast Settings",
            selectInput("adv_ts_target", "Series", choices = c("Sales", "Profit")),
            sliderInput("adv_horizon", "Months ahead", min = 3, max = 12, value = 6, step = 1),
            p(class = "hint", "Holt-Winters exponential smoothing and an AIC-selected ARIMA are both fitted, then judged on a 6-month hold-out against naive and seasonal-naive benchmarks."),
            p(class = "hint", "ARIMA differencing (d) is set by the Mann-Kendall trend test so that AIC values stay comparable.")
          )
        ),
        column(9, card("Forecast: Holt-Winters vs ARIMA (95% interval of the best model)", plotlyOutput("adv_forecast", height = "360px")))
      ),
      fluidRow(
        column(7, card("Trend and Seasonal Decomposition (STL)", plotlyOutput("adv_decomp", height = "480px"))),
        column(5, card("Back-test Model Comparison (last 6 months)", DTOutput("adv_ts_compare")),
               card("Forecast Diagnostics", DTOutput("adv_ts_table")), uiOutput("adv_ts_insight"))
      ),
      fluidRow(
        column(6, card("Autocorrelation (ACF)", plotlyOutput("adv_acf", height = "300px"))),
        column(6, card("Partial Autocorrelation (PACF)", plotlyOutput("adv_pacf", height = "300px")))
      )
    )
  })

  # ---------------- Tab 2 › Pareto & ABC ----------------
  output$pareto_ui <- renderUI({
    if (!has_data()) return(no_data_msg())
    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("PRODUCT SALES GINI", "adv_kpi_gini", g1, "0 = equal, 1 = concentrated")),
        column(3, kpi("A-CLASS PRODUCTS", "adv_kpi_a", g2, "Products driving 80% of sales")),
        column(3, kpi("TOP 20% SHARE", "adv_kpi_top20", g3, "Sales from the top fifth of products")),
        column(3, kpi("HERFINDAHL INDEX", "adv_kpi_hhi", g4, "Category concentration (0–10,000)"))
      ),
      fluidRow(
        column(7, card("Pareto Curve: Cumulative Sales Share of Products", plotlyOutput("adv_pareto", height = "380px"))),
        column(5, card("ABC Classification of Products", plotlyOutput("adv_abc", height = "380px")))
      ),
      fluidRow(column(12, card("Top A-Class Products", DTOutput("adv_abc_table"))))
    )
  })

  # ---------------- Tab 4 › Anomalies & Correlation ----------------
  output$anomaly_ui <- renderUI({
    if (!has_data()) return(no_data_msg())
    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("ANOMALIES FOUND", "adv_kpi_anom", g1, "Mahalanobis χ² test at 99.9%")),
        column(3, kpi("ANOMALY RATE", "adv_kpi_anom_rate", g2, "Share of transactions flagged")),
        column(3, kpi("PROFIT IN ANOMALIES", "adv_kpi_anom_profit", g3, "Net profit of flagged orders")),
        column(3, kpi("STRONGEST LINK", "adv_kpi_corr", g4, "Largest |Spearman ρ| pair"))
      ),
      fluidRow(
        column(6, card("Spearman Correlation Matrix", plotlyOutput("adv_corr", height = "420px"))),
        column(6, card("Multivariate Anomalies (Mahalanobis distance)", plotlyOutput("adv_anomaly_plot", height = "420px")))
      ),
      fluidRow(column(12, card("Most Unusual Transactions", DTOutput("adv_anomaly_table"))))
    )
  })

  # ---------------- K-means ----------------
  km_fit <- reactive({
    req(input$adv_k)
    r <- rfm_data()
    validate(need(nrow(r) >= 20, "At least 20 customers are needed for clustering."))

    x <- data.frame(
      Recency = r$Recency,
      Frequency = log1p(r$Frequency),
      Monetary = log1p(r$Monetary)
    )
    keepc <- vapply(x, function(z) isTRUE(sd(z) > 0), logical(1))
    validate(need(sum(keepc) >= 2, "Not enough variation in Recency, Frequency and Monetary value."))
    z <- scale(x[, keepc, drop = FALSE])

    k <- min(input$adv_k, nrow(r) - 1)
    set.seed(42)
    fit <- kmeans(z, centers = k, nstart = 25)

    ord <- order(tapply(r$Monetary, fit$cluster, mean), decreasing = TRUE)
    cluster <- match(fit$cluster, ord)

    kmax <- min(8, nrow(r) - 1)
    wss <- vapply(seq_len(kmax), function(i) {
      set.seed(42); kmeans(z, centers = i, nstart = 10)$tot.withinss
    }, numeric(1))

    # Validation runs on a sample because distance matrices grow with n^2
    set.seed(7)
    s_idx <- if (nrow(z) > 1500) sample(nrow(z), 1500) else seq_len(nrow(z))
    zs <- z[s_idx, , drop = FALSE]
    dz <- dist(zs)
    sil <- tryCatch(mean(cluster::silhouette(cluster[s_idx], dz)[, "sil_width"]),
                    error = function(e) NA_real_)
    sil_k <- vapply(2:kmax, function(i) tryCatch({
      set.seed(42)
      cl <- kmeans(zs, centers = i, nstart = 10)$cluster
      mean(cluster::silhouette(cl, dz)[, "sil_width"])
    }, error = function(e) NA_real_), numeric(1))
    ward <- cutree(hclust(dz, method = "ward.D2"), k)

    set.seed(9)
    d_idx <- if (nrow(z) > 150) sample(nrow(z), 150) else seq_len(nrow(z))
    hc_small <- hclust(dist(z[d_idx, , drop = FALSE]), method = "ward.D2")

    list(r = r, z = z, fit = fit, cluster = cluster, wss = wss, pca = prcomp(z),
         sil = sil, sil_k = data.frame(K = 2:kmax, Sil = sil_k),
         ari = adj_rand(cluster[s_idx], ward), ch = calinski(fit, nrow(z)),
         hc_small = hc_small, k = k)
  })

  output$adv_kpi_cluster <- renderText({
    m <- km_fit(); percent(m$fit$betweenss / m$fit$totss, accuracy = 0.1)
  })
  output$adv_kpi_sil <- renderText({
    s <- km_fit()$sil; if (is.na(s)) "n/a" else sprintf("%.3f", s)
  })
  output$adv_kpi_ch <- renderText({
    v <- km_fit()$ch; if (is.na(v)) "n/a" else comma(round(v))
  })
  output$adv_kpi_ari <- renderText({
    v <- km_fit()$ari; if (is.na(v)) "n/a" else sprintf("%.3f", v)
  })

  output$adv_elbow <- renderPlotly({
    m <- km_fit()
    d <- data.frame(K = seq_along(m$wss), WSS = m$wss)
    dark_plot(
      plot_ly(d, x = ~K, y = ~WSS, type = "scatter", mode = "lines+markers",
              line = list(color = cyan, width = 3),
              marker = list(color = ifelse(d$K == input$adv_k, orange, cyan),
                            size = ifelse(d$K == input$adv_k, 14, 8))) |>
        layout(
          xaxis = list(title = "Number of clusters (k)", color = muted, dtick = 1),
          yaxis = list(title = "Within-cluster sum of squares", color = muted, gridcolor = border),
          showlegend = FALSE
        )
    )
  })

  output$adv_sil_k <- renderPlotly({
    d <- km_fit()$sil_k
    best <- d$K[which.max(replace(d$Sil, is.na(d$Sil), -Inf))]
    dark_plot(
      plot_ly(d, x = ~K, y = ~Sil, type = "bar",
              marker = list(color = ifelse(d$K == best, green, ifelse(d$K == input$adv_k, orange, purple)))) |>
        layout(
          xaxis = list(title = paste0("k (best silhouette at k = ", best, ")"), color = muted, dtick = 1),
          yaxis = list(title = "Average silhouette width", color = muted, gridcolor = border),
          showlegend = FALSE
        )
    )
  })

  output$adv_cluster_plot <- renderPlotly({
    m <- km_fit()
    sc <- as.data.frame(m$pca$x[, 1:2])
    names(sc) <- c("PC1", "PC2")
    sc$Cluster <- factor(paste("Cluster", m$cluster))
    sc$Customer <- m$r$Customer
    dark_plot(
      plot_ly(sc, x = ~PC1, y = ~PC2, color = ~Cluster, type = "scatter", mode = "markers",
              marker = list(size = 8, opacity = 0.65), text = ~Customer,
              hovertemplate = "%{text}<br>PC1 %{x:.2f}<br>PC2 %{y:.2f}<extra></extra>") |>
        layout(
          xaxis = list(title = "Principal component 1", color = muted, gridcolor = border),
          yaxis = list(title = "Principal component 2", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0, y = 1.12)
        )
    )
  })

  cluster_profile <- reactive({
    m <- km_fit()
    d <- cbind(m$r, Cluster = m$cluster)
    d |>
      group_by(Cluster) |>
      summarise(
        Customers = n(),
        Avg_Recency = mean(Recency),
        Avg_Frequency = mean(Frequency),
        Avg_Spend = mean(Monetary),
        Revenue_Share = sum(Monetary),
        .groups = "drop"
      ) |>
      mutate(Revenue_Share = Revenue_Share / sum(Revenue_Share)) |>
      arrange(Cluster)
  })

  output$adv_cluster_table <- renderDT({
    d <- cluster_profile()
    datatable(d, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |>
      formatRound(c("Avg_Recency", "Avg_Frequency", "Avg_Spend"), 1) |>
      formatPercentage("Revenue_Share", 1)
  })

  output$adv_cluster_valid <- renderDT({
    m <- km_fit()
    g <- factor(m$cluster)
    kw <- function(v) tryCatch(kruskal.test(m$r[[v]] ~ g), error = function(e) NULL)
    rows <- list(
      data.frame(Check = "Between / total variance", Value = sprintf("%.3f", m$fit$betweenss / m$fit$totss),
                 Reading = "Share of RFM variance explained by the clusters"),
      data.frame(Check = "Average silhouette width", Value = ifelse(is.na(m$sil), "n/a", sprintf("%.3f", m$sil)),
                 Reading = ifelse(is.na(m$sil), "n/a", ifelse(m$sil > 0.5, "Strong structure",
                                  ifelse(m$sil > 0.25, "Reasonable structure", "Weak structure")))),
      data.frame(Check = "Calinski-Harabasz index", Value = ifelse(is.na(m$ch), "n/a", comma(round(m$ch))),
                 Reading = "Between-cluster vs within-cluster dispersion"),
      data.frame(Check = "Adjusted Rand vs Ward", Value = ifelse(is.na(m$ari), "n/a", sprintf("%.3f", m$ari)),
                 Reading = "1 = both methods find identical segments")
    )
    for (v in c("Recency", "Frequency", "Monetary")) {
      t <- kw(v)
      if (!is.null(t)) rows[[length(rows) + 1]] <- data.frame(
        Check = paste("Kruskal-Wallis:", v, "across clusters"),
        Value = paste0("H = ", round(unname(t$statistic), 1), ", p = ", fmt_p(t$p.value)),
        Reading = ifelse(t$p.value < 0.05, "Clusters differ significantly", "No significant difference"))
    }
    datatable(do.call(rbind, rows), rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })

  output$adv_dendro <- renderPlotly({
    m <- km_fit()
    hc <- m$hc_small
    seg <- dendro_segments(hc)
    hs <- sort(hc$height, decreasing = TRUE)
    cut_h <- if (m$k >= 2 && length(hs) >= m$k) mean(hs[c(m$k - 1, m$k)]) else NA
    dark_plot(
      plot_ly(seg, x = ~x, y = ~y, type = "scatter", mode = "lines",
              line = list(color = cyan, width = 1.2), hoverinfo = "none") |>
        layout(
          xaxis = list(title = "Customers (sample)", showticklabels = FALSE, color = muted, zeroline = FALSE),
          yaxis = list(title = "Ward linkage height", color = muted, gridcolor = border),
          shapes = if (is.na(cut_h)) list() else list(hline(cut_h, orange)),
          showlegend = FALSE
        )
    )
  })

  output$adv_cluster_insight <- renderUI({
    d <- cluster_profile()
    m <- km_fit()
    top <- d[1, ]
    best_k <- m$sil_k$K[which.max(replace(m$sil_k$Sil, is.na(m$sil_k$Sil), -Inf))]
    div(
      class = "insight-card", style = "min-height:0; margin-top:6px;",
      h4("✦ Segmentation Insight"),
      tags$ul(
        tags$li(paste0("Cluster 1 holds ", comma(top$Customers), " customers (", percent(top$Customers / sum(d$Customers), accuracy = 0.1),
                       ") but generates ", percent(top$Revenue_Share, accuracy = 0.1), " of revenue.")),
        tags$li(paste0("The silhouette criterion favours k = ", best_k,
                       if (best_k == m$k) ", matching the current choice." else "; compare it with the elbow before settling on k.")),
        tags$li(if (max(d$Avg_Frequency, na.rm = TRUE) <= 1) "Each customer has one order, so clusters describe order value and recency, not loyalty." else "Target high-value clusters with loyalty programmes and the high-recency clusters with win-back offers.")
      )
    )
  })

  # ---------------- PCA ----------------
  pca_fit <- reactive({
    d <- analysis_data()
    vars <- usable_vars(d, c("Sales", "Profit", "Quantity", "Discount", "Shipping_Days"))
    validate(need(length(vars) >= 3, "PCA needs at least three usable numeric variables."))
    df <- d[, c(vars, "Category"), drop = FALSE]
    df <- df[complete.cases(df), ]
    validate(need(nrow(df) >= 30, "Not enough complete records for PCA."))
    set.seed(11)
    if (nrow(df) > 5000) df <- df[sample(nrow(df), 5000), ]
    p <- prcomp(df[, vars, drop = FALSE], scale. = TRUE)
    list(p = p, df = df, vars = vars, adequacy = kmo_bartlett(df[, vars, drop = FALSE]))
  })

  output$adv_kpi_kaiser <- renderText({
    ev <- pca_fit()$p$sdev^2
    paste0(sum(ev > 1), " of ", length(ev))
  })
  output$adv_kpi_kmo <- renderText({
    v <- pca_fit()$adequacy$kmo
    if (is.na(v)) "n/a" else sprintf("%.2f", v)
  })
  output$adv_kpi_bart <- renderText({
    a <- pca_fit()$adequacy
    paste0("p ", ifelse(a$p < 0.0001, "< 0.0001", paste0("= ", fmt_p(a$p))))
  })

  output$adv_kpi_pca <- renderText({
    ve <- pca_fit()$p$sdev^2 / sum(pca_fit()$p$sdev^2)
    percent(sum(ve[1:2]), accuracy = 0.1)
  })

  output$adv_scree <- renderPlotly({
    p <- pca_fit()$p
    ve <- p$sdev^2 / sum(p$sdev^2)
    d <- data.frame(PC = paste0("PC", seq_along(ve)), Var = ve * 100, Cum = cumsum(ve) * 100)
    d$PC <- factor(d$PC, levels = d$PC)
    dark_plot(
      plot_ly(d, x = ~PC, y = ~Var, type = "bar", name = "Variance explained", marker = list(color = purple)) |>
        add_lines(y = ~Cum, name = "Cumulative", line = list(color = green, width = 3)) |>
        layout(
          xaxis = list(title = "", color = muted),
          yaxis = list(title = "% of variance", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.2, y = 1.12)
        )
    )
  })

  output$adv_loadings <- renderPlotly({
    pf <- pca_fit()
    ld <- as.data.frame(pf$p$rotation[, seq_len(min(3, ncol(pf$p$rotation))), drop = FALSE])
    cols <- c(purple, cyan, orange)
    fig <- plot_ly()
    for (i in seq_along(names(ld))) {
      fig <- add_trace(fig, x = rownames(ld), y = ld[[i]], type = "bar", name = names(ld)[i],
                       marker = list(color = cols[i]))
    }
    dark_plot(
      fig |> layout(
        barmode = "group",
        xaxis = list(title = "", color = muted),
        yaxis = list(title = "Loading", color = muted, gridcolor = border),
        legend = list(orientation = "h", x = 0.3, y = 1.12)
      )
    )
  })

  output$adv_pca_scatter <- renderPlotly({
    pf <- pca_fit()
    sc <- as.data.frame(pf$p$x[, 1:2]); names(sc) <- c("PC1", "PC2")
    sc$Category <- pf$df$Category
    dark_plot(
      plot_ly(sc, x = ~PC1, y = ~PC2, color = ~Category, type = "scatter", mode = "markers",
              marker = list(size = 7, opacity = 0.5)) |>
        layout(
          xaxis = list(title = "PC1", color = muted, gridcolor = border),
          yaxis = list(title = "PC2", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0, y = 1.1)
        )
    )
  })

  # ---------------- Forecasting ----------------
  ts_prep <- reactive({
    req(input$adv_ts_target)
    d <- analysis_data()
    d <- d[!is.na(d$Order_Date), ]
    validate(need(nrow(d) > 0, "Order Date is required for forecasting."))

    df <- data.frame(Month = floor_date(d$Order_Date, "month"),
                     Value = if (input$adv_ts_target == "Profit") d$Profit else d$Sales)
    df <- df[is.finite(df$Value), ]
    agg <- aggregate(Value ~ Month, data = df, FUN = sum)
    all_m <- seq(min(agg$Month), max(agg$Month), by = "month")
    val <- agg$Value[match(all_m, agg$Month)]
    val[is.na(val)] <- 0
    validate(need(length(val) >= 12, "At least 12 months of data are needed for forecasting (try 'All Years')."))

    list(months = all_m, values = val,
         ts = ts(val, start = c(year(all_m[1]), month(all_m[1])), frequency = 12))
  })

  ts_model <- reactive({
    tp <- ts_prep(); req(input$adv_horizon)
    n <- length(tp$values); h <- input$adv_horizon
    fut <- seq(max(tp$months), by = "month", length.out = h + 1)[-1]

    # Mann-Kendall trend test decides ARIMA differencing
    mk <- tryCatch(suppressWarnings(cor.test(seq_len(n), tp$values, method = "kendall", exact = FALSE)),
                   error = function(e) NULL)
    d_ord <- if (!is.null(mk) && mk$p.value < 0.05) 1 else 0

    # ---- Holt-Winters ----
    hw <- fit_hw(tp$ts)
    hw_fc <- NULL
    if (!is.null(hw)) {
      pr <- predict(hw, n.ahead = h, prediction.interval = TRUE, level = 0.95)
      hw_fc <- data.frame(Month = fut, Forecast = as.numeric(pr[, "fit"]),
                          Lower = as.numeric(pr[, "lwr"]), Upper = as.numeric(pr[, "upr"]))
    }

    # ---- ARIMA ----
    ar <- fit_arima(tp$ts, d_ord)
    ar_fc <- NULL
    if (!is.null(ar)) {
      pr <- predict(ar$fit, n.ahead = h)
      ar_fc <- data.frame(Month = fut, Forecast = as.numeric(pr$pred),
                          Lower = as.numeric(pr$pred - 1.96 * pr$se),
                          Upper = as.numeric(pr$pred + 1.96 * pr$se))
    }
    validate(need(!is.null(hw_fc) || !is.null(ar_fc), "No forecast model could be fitted for this selection."))

    # ---- 6-month back-test against benchmarks ----
    bt <- NULL
    if (n >= 18) {
      tr <- ts(tp$values[1:(n - 6)], start = start(tp$ts), frequency = 12)
      act <- tp$values[(n - 5):n]
      preds <- list("Naive (last value)" = rep(tail(tp$values[1:(n - 6)], 1), 6))
      if (n - 6 >= 12) preds[["Seasonal naive"]] <- tp$values[(n - 5):n - 12]
      hb <- fit_hw(tr)
      if (!is.null(hb)) preds[["Holt-Winters"]] <- as.numeric(predict(hb, n.ahead = 6))
      ab <- fit_arima(tr, d_ord)
      if (!is.null(ab)) preds[["ARIMA"]] <- as.numeric(predict(ab$fit, n.ahead = 6)$pred)
      bt <- do.call(rbind, lapply(names(preds), function(nm) {
        s <- err_scores(act, preds[[nm]])
        data.frame(Model = nm, RMSE = s[["RMSE"]], MAE = s[["MAE"]], MAPE = s[["MAPE"]],
                   stringsAsFactors = FALSE)
      }))
      bt <- bt[order(bt$RMSE), ]
    }

    # Best forecasting model = better of HW / ARIMA in the back-test (fallback: whichever exists)
    cand <- c(if (!is.null(hw_fc)) "Holt-Winters", if (!is.null(ar_fc)) "ARIMA")
    best <- cand[1]
    if (!is.null(bt)) {
      sub <- bt[bt$Model %in% cand, ]
      if (nrow(sub) > 0) best <- sub$Model[which.min(sub$RMSE)]
    }
    best_fc <- if (best == "ARIMA") ar_fc else hw_fc

    fitted_df <- if (best == "ARIMA") {
      data.frame(Month = tp$months, Fitted = tp$values - as.numeric(residuals(ar$fit)))
    } else {
      fv <- as.numeric(hw$fitted[, "xhat"])
      data.frame(Month = tp$months[(n - length(fv) + 1):n], Fitted = fv)
    }

    lb <- if (!is.null(ar)) tryCatch(
      Box.test(residuals(ar$fit), lag = max(ar$npar + 1, min(12, floor(n / 4))),
               type = "Ljung-Box", fitdf = ar$npar),
      error = function(e) NULL) else NULL

    list(hw = hw, hw_fc = hw_fc, ar = ar, ar_fc = ar_fc, best = best, best_fc = best_fc,
         fitted = fitted_df, bt = bt, lb = lb, mk = mk, d = d_ord, seasonal = n >= 24)
  })

  output$adv_kpi_forecast <- renderText(money(ts_model()$best_fc$Forecast[1]))
  output$adv_kpi_best_ts <- renderText({
    m <- ts_model()
    if (m$best == "ARIMA") m$ar$label else "Holt-Winters"
  })
  output$adv_kpi_mape <- renderText({
    m <- ts_model()
    if (is.null(m$bt)) return("n/a")
    v <- m$bt$MAPE[m$bt$Model == m$best]
    if (length(v) == 0 || is.na(v)) "n/a" else percent(v, accuracy = 0.1)
  })
  output$adv_kpi_trend <- renderText({
    mk <- ts_model()$mk
    if (is.null(mk)) return("n/a")
    paste0("τ = ", sprintf("%.2f", unname(mk$estimate)), ifelse(mk$p.value < 0.05, " (sig.)", " (n.s.)"))
  })

  output$adv_forecast <- renderPlotly({
    tp <- ts_prep(); m <- ts_model()
    act <- data.frame(Month = tp$months, Value = tp$values)
    fc <- m$best_fc
    fig <- plot_ly() |>
      add_lines(data = act, x = ~Month, y = ~Value, name = "Actual", line = list(color = cyan, width = 3)) |>
      add_lines(data = m$fitted, x = ~Month, y = ~Fitted, name = paste(m$best, "fit"),
                line = list(color = muted, width = 2, dash = "dot")) |>
      add_ribbons(data = fc, x = ~Month, ymin = ~Lower, ymax = ~Upper, name = paste("95% interval:", m$best),
                  fillcolor = "rgba(168,85,247,0.25)", line = list(color = "rgba(0,0,0,0)"))
    if (!is.null(m$hw_fc)) fig <- add_lines(fig, data = m$hw_fc, x = ~Month, y = ~Forecast,
                                            name = "Holt-Winters", line = list(color = orange, width = 3))
    if (!is.null(m$ar_fc)) fig <- add_lines(fig, data = m$ar_fc, x = ~Month, y = ~Forecast,
                                            name = m$ar$label, line = list(color = green, width = 3, dash = "dash"))
    dark_plot(
      fig |> layout(
        xaxis = list(title = "", color = muted),
        yaxis = list(title = paste(input$adv_ts_target, "(₹)"), color = muted, gridcolor = border),
        legend = list(orientation = "h", x = 0, y = 1.15)
      )
    )
  })

  output$adv_decomp <- renderPlotly({
    tp <- ts_prep()
    validate(need(length(tp$values) >= 24, "STL decomposition needs at least 24 months of data."))
    st <- stl(tp$ts, s.window = "periodic")
    comp <- as.data.frame(st$time.series)
    comp$Month <- tp$months; comp$Observed <- tp$values

    mk <- function(y, name, colour) {
      plot_ly(comp, x = ~Month, y = comp[[y]], type = "scatter", mode = "lines",
              name = name, line = list(color = colour, width = 2))
    }
    dark_plot(
      subplot(mk("Observed", "Observed", cyan), mk("trend", "Trend", green),
              mk("seasonal", "Seasonal", orange), mk("remainder", "Remainder", red),
              nrows = 4, shareX = TRUE, titleY = FALSE) |>
        layout(showlegend = TRUE, legend = list(orientation = "h", x = 0.2, y = 1.08),
               xaxis = list(color = muted), yaxis = list(color = muted, gridcolor = border))
    )
  })

  output$adv_ts_compare <- renderDT({
    m <- ts_model()
    validate(need(!is.null(m$bt), "The back-test needs at least 18 months of data."))
    datatable(m$bt, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |>
      formatRound(c("RMSE", "MAE"), 0) |>
      formatPercentage("MAPE", 1) |>
      formatStyle("Model", target = "row",
                  backgroundColor = styleEqual(m$bt$Model[1], "#1F4A3C"))
  })

  output$adv_ts_table <- renderDT({
    m <- ts_model()
    rows <- list(
      data.frame(Metric = "Holt-Winters form", Value = if (m$seasonal) "Seasonal (trend + 12-month cycle)" else "Holt (trend only, < 24 months)"),
      data.frame(Metric = "ARIMA selected by AIC", Value = if (is.null(m$ar)) "not fitted" else m$ar$label),
      data.frame(Metric = "ARIMA AIC", Value = if (is.null(m$ar)) "n/a" else sprintf("%.1f", m$ar$fit$aic)),
      data.frame(Metric = "Differencing (d)", Value = paste0(m$d, if (m$d == 1) " — trend detected" else " — no significant trend"))
    )
    if (!is.null(m$lb)) rows[[length(rows) + 1]] <- data.frame(
      Metric = "Ljung-Box p (ARIMA residuals)",
      Value = paste0(fmt_p(m$lb$p.value), ifelse(m$lb$p.value > 0.05, " — white noise ✔", " — autocorrelation left")))
    if (!is.null(m$mk)) rows[[length(rows) + 1]] <- data.frame(
      Metric = "Mann-Kendall trend: tau, p",
      Value = paste0(round(unname(m$mk$estimate), 3), ", ", fmt_p(m$mk$p.value)))
    datatable(do.call(rbind, rows), rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })

  acf_plot <- function(vals, title_y, partial = FALSE) {
    n <- length(vals)
    lag_max <- min(24, n - 2)
    a <- if (partial) pacf(vals, lag.max = lag_max, plot = FALSE) else acf(vals, lag.max = lag_max, plot = FALSE)
    v <- as.numeric(a$acf); if (!partial) v <- v[-1]
    d <- data.frame(Lag = seq_along(v), Value = v)
    ci <- 1.96 / sqrt(n)
    dark_plot(
      plot_ly(d, x = ~Lag, y = ~Value, type = "bar",
              marker = list(color = ifelse(abs(d$Value) > ci, orange, purple))) |>
        layout(
          xaxis = list(title = "Lag (months)", color = muted, dtick = 3),
          yaxis = list(title = title_y, color = muted, gridcolor = border),
          shapes = list(hline(ci, red), hline(-ci, red)),
          showlegend = FALSE
        )
    )
  }
  output$adv_acf  <- renderPlotly(acf_plot(ts_prep()$values, "Autocorrelation"))
  output$adv_pacf <- renderPlotly(acf_plot(ts_prep()$values, "Partial autocorrelation", partial = TRUE))

  output$adv_ts_insight <- renderUI({
    m <- ts_model()
    trend_txt <- if (is.null(m$mk)) "Trend test unavailable." else if (m$mk$p.value < 0.05) {
      if (unname(m$mk$estimate) > 0) "A statistically significant upward trend exists (Mann-Kendall)." else "A statistically significant downward trend exists (Mann-Kendall)."
    } else "No statistically significant monotonic trend is detected."
    bt_txt <- if (is.null(m$bt)) "At least 18 months are needed for a back-test." else {
      top <- m$bt$Model[1]
      if (top %in% c("Holt-Winters", "ARIMA")) paste0(top, " beats the naive benchmarks on unseen months, so the forecast adds real value.")
      else paste0("A simple benchmark (", top, ") wins the back-test: the series is noisy, so treat forecasts as directional.")
    }
    div(
      class = "insight-card", style = "min-height:0; margin-top:6px;",
      h4("✦ Forecast Insight"),
      tags$ul(tags$li(trend_txt), tags$li(bt_txt),
              tags$li("ACF/PACF bars outside the 95% band, if any, mark lags with predictable structure."))
    )
  })

  # ---------------- Pareto / concentration ----------------
  pareto_data <- reactive({
    d <- product_summary() |>
      filter(is.finite(Sales), Sales > 0) |>
      arrange(desc(Sales))
    validate(need(nrow(d) >= 5, "Not enough products for Pareto analysis."))
    d |>
      mutate(
        Rank = row_number(),
        Share = Sales / sum(Sales),
        Cum_Share = cumsum(Share),
        Class = case_when(Cum_Share - Share < 0.80 ~ "A", Cum_Share - Share < 0.95 ~ "B", TRUE ~ "C")
      )
  })

  output$adv_kpi_gini <- renderText({
    round(gini_coef(pareto_data()$Sales), 3)
  })

  output$adv_pareto <- renderPlotly({
    d <- pareto_data()
    d$Pct_Products <- d$Rank / nrow(d) * 100
    dark_plot(
      plot_ly(d, x = ~Pct_Products, y = ~Cum_Share * 100, type = "scatter", mode = "lines",
              line = list(color = purple, width = 3), fill = "tozeroy", fillcolor = "rgba(168,85,247,0.2)",
              hovertemplate = "Top %{x:.1f}% of products<br>%{y:.1f}% of sales<extra></extra>") |>
        layout(
          xaxis = list(title = "% of products (ranked by sales)", color = muted, gridcolor = border),
          yaxis = list(title = "Cumulative % of sales", color = muted, gridcolor = border, range = c(0, 100)),
          shapes = list(hline(80, orange)), showlegend = FALSE
        )
    )
  })

  output$adv_abc <- renderPlotly({
    d <- pareto_data() |>
      group_by(Class) |>
      summarise(Products = n(), Sales_Share = sum(Share) * 100, .groups = "drop")
    dark_plot(
      plot_ly(d, x = ~Class, y = ~Products, type = "bar", name = "Products", marker = list(color = blue)) |>
        add_trace(y = ~Sales_Share, name = "% of sales", marker = list(color = green)) |>
        layout(
          barmode = "group",
          xaxis = list(title = "ABC class", color = muted),
          yaxis = list(title = "Count / percent", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.25, y = 1.12)
        )
    )
  })

  output$adv_abc_table <- renderDT({
    d <- pareto_data() |>
      filter(Class == "A") |>
      transmute(Rank, Product, Category, Sales, Profit, Sales_Share = Share, Cumulative_Share = Cum_Share)
    datatable(d, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE)) |>
      formatRound(c("Sales", "Profit"), 0) |>
      formatPercentage(c("Sales_Share", "Cumulative_Share"), 2)
  })

  # ---------------- Correlation + anomalies ----------------
  output$adv_corr <- renderPlotly({
    d <- analysis_data()
    vars <- usable_vars(d, c("Sales", "Profit", "Quantity", "Discount", "Shipping_Days", "Margin"))
    validate(need(length(vars) >= 2, "At least two numeric variables are needed."))
    cm <- suppressWarnings(cor(d[, vars, drop = FALSE], use = "pairwise.complete.obs", method = "spearman"))

    ann <- list()
    for (i in seq_along(vars)) for (j in seq_along(vars)) {
      ann[[length(ann) + 1]] <- list(x = vars[j], y = vars[i], text = sprintf("%.2f", cm[i, j]),
                                     showarrow = FALSE, font = list(color = "white", size = 12))
    }
    dark_plot(
      plot_ly(z = cm, x = vars, y = vars, type = "heatmap", zmin = -1, zmax = 1,
              colorscale = list(c(0, red), c(0.5, "#12163A"), c(1, green))) |>
        layout(annotations = ann, xaxis = list(color = muted), yaxis = list(color = muted, autorange = "reversed"))
    )
  })

  anomaly_data <- reactive({
    d <- analysis_data()
    vars <- usable_vars(d, c("Sales", "Profit", "Quantity", "Discount"))
    validate(need(length(vars) >= 2, "At least two numeric variables are needed."))
    keep <- complete.cases(d[, vars, drop = FALSE])
    x <- d[keep, , drop = FALSE]
    validate(need(nrow(x) >= 30, "Not enough complete records."))

    m <- as.matrix(x[, vars, drop = FALSE])
    d2 <- tryCatch(mahalanobis(m, colMeans(m), cov(m)), error = function(e) NULL)
    validate(need(!is.null(d2), "Covariance matrix is singular; anomaly detection unavailable."))

    x$D2 <- d2
    x$Anomaly <- ifelse(d2 > qchisq(0.999, df = length(vars)), "Anomaly", "Normal")
    x
  })

  output$adv_anomaly_plot <- renderPlotly({
    x <- anomaly_data()
    set.seed(9)
    norm <- x[x$Anomaly == "Normal", ]
    if (nrow(norm) > 3000) norm <- norm[sample(nrow(norm), 3000), ]
    anom <- x[x$Anomaly == "Anomaly", ]

    fig <- plot_ly() |>
      add_markers(data = norm, x = ~Sales, y = ~Profit, name = "Normal",
                  marker = list(color = blue, size = 6, opacity = 0.4))
    if (nrow(anom) > 0) {
      fig <- add_markers(fig, data = anom, x = ~Sales, y = ~Profit, name = "Anomaly",
                         marker = list(color = red, size = 10, opacity = 0.9))
    }
    dark_plot(
      fig |> layout(
        xaxis = list(title = "Sales (₹)", color = muted, gridcolor = border),
        yaxis = list(title = "Profit (₹)", color = muted, gridcolor = border),
        legend = list(orientation = "h", x = 0.3, y = 1.12)
      )
    )
  })

  output$adv_anomaly_table <- renderDT({
    x <- anomaly_data()
    x <- x[order(x$D2, decreasing = TRUE), ]
    x <- head(x[, c("Product", "Category", "Region", "Sales", "Profit", "Quantity", "Discount", "D2", "Anomaly")], 25)
    datatable(x, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE)) |>
      formatRound(c("Sales", "Profit", "D2"), 1) |>
      formatStyle("Anomaly", color = styleEqual(c("Anomaly", "Normal"), c(red, green)), fontWeight = "bold")
  })


  # ==========================================================
  # EXTRA KPIs — Pareto (Tab 2) and Anomalies (Tab 4)
  # ==========================================================
  output$adv_kpi_a <- renderText(comma(sum(pareto_data()$Class == "A")))
  output$adv_kpi_top20 <- renderText({
    d <- pareto_data()
    percent(sum(d$Share[d$Rank <= ceiling(0.2 * nrow(d))]), accuracy = 0.1)
  })
  output$adv_kpi_hhi <- renderText({
    d <- analysis_data()
    s <- tapply(d$Sales, d$Category, sum, na.rm = TRUE)
    s <- s[is.finite(s) & s > 0]
    if (length(s) == 0) return("n/a")
    comma(round(sum((s / sum(s) * 100)^2)))
  })

  output$adv_kpi_anom <- renderText(comma(sum(anomaly_data()$Anomaly == "Anomaly")))
  output$adv_kpi_anom_rate <- renderText(percent(mean(anomaly_data()$Anomaly == "Anomaly"), accuracy = 0.01))
  output$adv_kpi_anom_profit <- renderText({
    x <- anomaly_data(); money(sum(x$Profit[x$Anomaly == "Anomaly"], na.rm = TRUE))
  })
  output$adv_kpi_corr <- renderText({
    d <- analysis_data()
    vars <- usable_vars(d, c("Sales", "Profit", "Quantity", "Discount", "Shipping_Days", "Margin"))
    if (length(vars) < 2) return("n/a")
    cm <- suppressWarnings(cor(d[, vars, drop = FALSE], use = "pairwise.complete.obs", method = "spearman"))
    cm[lower.tri(cm, diag = TRUE)] <- NA
    i <- which(abs(cm) == max(abs(cm), na.rm = TRUE), arr.ind = TRUE)[1, ]
    paste0(vars[i[1]], "–", vars[i[2]], " ", sprintf("%.2f", cm[i[1], i[2]]))
  })

  # ==========================================================
  # TAB 2 › PRICE ELASTICITY (log-log demand regression)
  # ==========================================================
  output$elastic_ui <- renderUI({
    if (!has_data()) return(no_data_msg())
    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("POOLED PRICE ELASTICITY", "el_pooled", g1, "% change in units per 1% price change")),
        column(3, kpi("PRICE-SENSITIVE GROUPS", "el_elastic", g2, "Elasticity significantly below 0")),
        column(3, kpi("DISCOUNT EFFECT ON UNITS", "el_disc", g3, "Change in units per +10pp discount")),
        column(3, kpi("DEMAND MODEL R²", "el_r2", g4, "Pooled log-log model fit"))
      ),
      fluidRow(
        column(
          3,
          card(
            "Elasticity Settings",
            uiOutput("el_pick_ui"),
            p(class = "hint", "Model: log(Units) = a + b·log(List price) + c·Discount + Category effects. b is the price elasticity."),
            p(class = "hint", "List price = Sales ÷ (Quantity × (1 − Discount)). |b| > 1 is elastic, |b| < 1 inelastic."),
            p(class = "hint", "Warning: price is derived from Quantity, so these estimates are unreliable for pricing decisions.")
          )
        ),
        column(9, card("Price Elasticity by Sub-Category (95% CI)", plotlyOutput("el_bars", height = "420px")))
      ),
      fluidRow(
        column(7, card("Log Price vs Log Units (all or selected sub-category)", plotlyOutput("el_scatter", height = "380px"))),
        column(5, uiOutput("el_insights"))
      ),
      fluidRow(column(12, card("Elasticity Estimates", DTOutput("el_table"))))
    )
  })

  el_data <- reactive({
    d <- analysis_data()
    disc <- ifelse(is.finite(d$Discount) & d$Discount >= 0 & d$Discount < 1, d$Discount, 0)
    ok <- is.finite(d$Sales) & d$Sales > 0 & is.finite(d$Quantity) & d$Quantity > 0
    d <- d[ok, ]; disc <- disc[ok]
    validate(need(nrow(d) >= 50, "Sales and Quantity are needed for elasticity analysis."))
    d$Disc <- disc
    d$Price <- d$Sales / (d$Quantity * (1 - d$Disc))
    d$logP <- log(d$Price); d$logQ <- log(d$Quantity)
    d[is.finite(d$logP) & is.finite(d$logQ), ]
  })

  el_models <- reactive({
    d <- el_data()
    validate(need(sd(d$logQ) > 0 && sd(d$logP) > 0, "Quantity or price has no variation."))
    f <- if (length(unique(d$Category[!is.na(d$Category)])) > 1) logQ ~ logP + Disc + Category else logQ ~ logP + Disc
    pooled <- lm(f, data = d)
    groups <- split(d, d$Sub_Category)
    est <- do.call(rbind, lapply(names(groups), function(g) {
      x <- groups[[g]]
      if (nrow(x) < 30 || sd(x$logP) == 0 || sd(x$logQ) == 0) return(NULL)
      fit <- if (sd(x$Disc) > 0) lm(logQ ~ logP + Disc, data = x) else lm(logQ ~ logP, data = x)
      cf <- summary(fit)$coefficients
      if (!"logP" %in% rownames(cf)) return(NULL)
      data.frame(Sub_Category = g, N = nrow(x), Elasticity = cf["logP", 1], Std_Error = cf["logP", 2],
                 CI_Low = cf["logP", 1] - 1.96 * cf["logP", 2], CI_High = cf["logP", 1] + 1.96 * cf["logP", 2],
                 P_Value = cf["logP", 4], R2 = summary(fit)$r.squared, stringsAsFactors = FALSE)
    }))
    if (!is.null(est)) {
      est$Reading <- ifelse(est$P_Value >= 0.05, "Not significant",
                            ifelse(est$Elasticity < -1, "Elastic (price-sensitive)",
                                   ifelse(est$Elasticity < 0, "Inelastic", "Positive (premium / mix effect)")))
      est <- est[order(est$Elasticity), ]
    }
    list(pooled = pooled, est = est, data = d)
  })

  output$el_pick_ui <- renderUI({
    est <- el_models()$est
    ch <- c("All Sub-Categories", if (!is.null(est)) est$Sub_Category)
    selectInput("el_pick", "Sub-category for scatter", choices = ch, selected = "All Sub-Categories")
  })

  output$el_pooled <- renderText({
    cf <- summary(el_models()$pooled)$coefficients
    sprintf("%.2f", cf["logP", 1])
  })
  output$el_elastic <- renderText({
    est <- el_models()$est
    if (is.null(est)) "n/a" else paste0(sum(est$P_Value < 0.05 & est$Elasticity < 0), " of ", nrow(est))
  })
  output$el_disc <- renderText({
    cf <- coef(el_models()$pooled)
    if (!"Disc" %in% names(cf) || is.na(cf[["Disc"]])) return("n/a")
    percent(exp(cf[["Disc"]] * 0.10) - 1, accuracy = 0.1)
  })
  output$el_r2 <- renderText(percent(summary(el_models()$pooled)$r.squared, accuracy = 0.1))

  output$el_bars <- renderPlotly({
    est <- el_models()$est
    validate(need(!is.null(est) && nrow(est) > 0, "No sub-category has 30+ priced transactions."))
    est$Sub_Category <- factor(est$Sub_Category, levels = est$Sub_Category)
    dark_plot(
      plot_ly(est, x = ~Elasticity, y = ~Sub_Category, type = "scatter", mode = "markers",
              marker = list(size = 11, color = ifelse(est$P_Value < 0.05, ifelse(est$Elasticity < -1, red, orange), muted)),
              error_x = list(type = "data", symmetric = FALSE,
                             array = est$CI_High - est$Elasticity, arrayminus = est$Elasticity - est$CI_Low,
                             color = purple, thickness = 2)) |>
        layout(
          xaxis = list(title = "Price elasticity (red = elastic, orange = inelastic, grey = n.s.)", color = muted, gridcolor = border),
          yaxis = list(title = "", color = muted),
          margin = list(l = 150),
          shapes = list(vline(0, muted), vline(-1, red)),
          showlegend = FALSE
        )
    )
  })

  output$el_scatter <- renderPlotly({
    req(input$el_pick)
    d <- el_models()$data
    x <- if (input$el_pick == "All Sub-Categories") d else d[d$Sub_Category == input$el_pick, ]
    validate(need(nrow(x) >= 10, "Not enough rows for this sub-category."))
    fit <- lm(logQ ~ logP, data = x)
    xs <- seq(min(x$logP), max(x$logP), length.out = 50)
    set.seed(4)
    if (nrow(x) > 3000) x <- x[sample(nrow(x), 3000), ]
    dark_plot(
      plot_ly(x, x = ~logP, y = ~jitter(logQ, amount = 0.05), type = "scatter", mode = "markers",
              marker = list(color = cyan, size = 6, opacity = 0.45), name = "Transactions") |>
        add_lines(x = xs, y = predict(fit, data.frame(logP = xs)), name = paste0("Slope = ", sprintf("%.2f", coef(fit)[2])),
                  line = list(color = orange, width = 3)) |>
        layout(
          xaxis = list(title = "log(List price)", color = muted, gridcolor = border),
          yaxis = list(title = "log(Units)", color = muted, gridcolor = border),
          legend = list(orientation = "h", x = 0.2, y = 1.12)
        )
    )
  })

  output$el_table <- renderDT({
    est <- el_models()$est
    validate(need(!is.null(est), "No estimates available."))
    datatable(est, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) |>
      formatRound(c("Elasticity", "Std_Error", "CI_Low", "CI_High", "R2"), 3) |>
      formatSignif("P_Value", 3)
  })

  output$el_insights <- renderUI({
    b <- coef(el_models()$pooled)[["logP"]]
    div(
      class = "insight-card", style = "min-height:380px;",
      h4("✦ Read before using"),
      tags$ul(
        tags$li("Do not use these estimates to set prices."),
        tags$li("List price is derived as Sales / (Quantity x (1 - Discount)), so Quantity sits on both sides of the model."),
        tags$li(paste0("The pooled value of ", sprintf("%.2f", b),
                       " can be produced by that formula alone. On this project's dataset, shuffled quantities give the same value.")),
        tags$li("A real elasticity estimate needs the actual list price and price changes over time.")
      )
    )
  })

  # ==========================================================
  # TAB 4 › TWO-WAY ANOVA & STATISTICAL POWER
  # ==========================================================
  output$anova2_ui <- renderUI({
    if (!has_data()) return(no_data_msg())
    tagList(
      stat_css,
      fluidRow(
        column(3, kpi("INTERACTION p-VALUE", "a2_int_p", g1, "Does factor A's effect depend on B?")),
        column(3, kpi("PARTIAL η² (FACTOR A)", "a2_eta_a", g2, "Share of variance due to A")),
        column(3, kpi("PARTIAL η² (FACTOR B)", "a2_eta_b", g3, "Share of variance due to B")),
        column(3, kpi("POWER: DISCOUNT TEST", "a2_power", g4, "Chance of detecting the observed effect"))
      ),
      fluidRow(
        column(
          3,
          card(
            "Design Settings",
            selectInput("a2_y", "Response", choices = c("Profit", "Sales", "Margin", "Quantity"), selected = "Profit"),
            selectInput("a2_a", "Factor A", choices = c("Category", "Region", "Outlet", "Sub_Category"), selected = "Category"),
            selectInput("a2_b", "Factor B", choices = c("Region", "Category", "Outlet", "Sub_Category"), selected = "Region"),
            p(class = "hint", "Two-way ANOVA with interaction (A × B). Non-parallel lines in the interaction plot signal that the best region, for example, depends on the category.")
          )
        ),
        column(9, card("Interaction Plot: Mean Response for A × B", plotlyOutput("a2_inter", height = "400px")))
      ),
      fluidRow(
        column(7, card("Two-Way ANOVA Table", DTOutput("a2_table"))),
        column(5, card("Mean Response Heatmap (A × B)", plotlyOutput("a2_heat", height = "330px")))
      ),
      fluidRow(
        column(7, card("Power Curves: Two-Sample t-Test (α = 0.05)", plotlyOutput("a2_power_curve", height = "380px"))),
        column(5, card("Sample Size Needed for 80% Power", DTOutput("a2_n_table")), uiOutput("a2_insights"))
      )
    )
  })

  a2_data <- reactive({
    req(input$a2_y, input$a2_a, input$a2_b)
    validate(need(input$a2_a != input$a2_b, "Choose two different factors."))
    d <- analysis_data()
    df <- data.frame(y = d[[input$a2_y]], A = as.character(d[[input$a2_a]]), B = as.character(d[[input$a2_b]]),
                     stringsAsFactors = FALSE)
    df <- df[is.finite(df$y) & !is.na(df$A) & !is.na(df$B), ]
    topA <- names(sort(table(df$A), decreasing = TRUE))[seq_len(min(8, length(unique(df$A))))]
    topB <- names(sort(table(df$B), decreasing = TRUE))[seq_len(min(6, length(unique(df$B))))]
    df <- df[df$A %in% topA & df$B %in% topB, ]
    df$A <- factor(df$A); df$B <- factor(df$B)
    validate(need(nlevels(df$A) >= 2 && nlevels(df$B) >= 2 && nrow(df) >= 30,
                  "Each factor needs at least two levels with data."))
    df
  })

  a2_fit <- reactive({
    df <- a2_data()
    fit <- aov(y ~ A * B, data = df)
    tab <- summary(fit)[[1]]
    terms <- trimws(rownames(tab))
    ss_res <- tab[["Sum Sq"]][terms == "Residuals"]
    out <- data.frame(
      Source = c(input$a2_a, input$a2_b, paste(input$a2_a, "×", input$a2_b), "Residuals")[seq_along(terms)],
      Df = tab[["Df"]], Sum_Sq = tab[["Sum Sq"]], Mean_Sq = tab[["Mean Sq"]],
      F_value = tab[["F value"]], P_Value = tab[["Pr(>F)"]],
      Partial_Eta2 = ifelse(terms == "Residuals", NA, tab[["Sum Sq"]] / (tab[["Sum Sq"]] + ss_res)),
      stringsAsFactors = FALSE
    )
    out$Decision <- ifelse(is.na(out$P_Value), "", ifelse(out$P_Value < 0.05, "Significant", "Not significant"))
    list(fit = fit, table = out, terms = terms)
  })

  a2_get <- function(term_index, col) {
    t <- a2_fit()$table
    if (nrow(t) < term_index) return(NA_real_)
    t[[col]][term_index]
  }
  output$a2_int_p <- renderText({
    p <- a2_get(3, "P_Value"); if (is.na(p)) "n/a" else fmt_p(p)
  })
  output$a2_eta_a <- renderText({
    v <- a2_get(1, "Partial_Eta2"); if (is.na(v)) "n/a" else percent(v, accuracy = 0.1)
  })
  output$a2_eta_b <- renderText({
    v <- a2_get(2, "Partial_Eta2"); if (is.na(v)) "n/a" else percent(v, accuracy = 0.1)
  })

  output$a2_table <- renderDT({
    t <- a2_fit()$table
    datatable(t, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |>
      formatRound(c("Sum_Sq", "Mean_Sq", "F_value"), 2) |>
      formatSignif("P_Value", 3) |>
      formatPercentage("Partial_Eta2", 2) |>
      formatStyle("Decision", color = styleEqual(c("Significant", "Not significant"), c(green, orange)), fontWeight = "bold")
  })

  a2_means <- reactive({
    a2_data() |>
      group_by(A, B) |>
      summarise(Mean = mean(y), SE = sd(y) / sqrt(n()), N = n(), .groups = "drop")
  })

  output$a2_inter <- renderPlotly({
    s <- a2_means()
    pal <- c(cyan, orange, green, purple, pink, blue)
    fig <- plot_ly()
    lv <- levels(s$B)
    for (i in seq_along(lv)) {
      x <- s[s$B == lv[i], ]
      fig <- add_trace(fig, data = x, x = ~A, y = ~Mean, type = "scatter", mode = "lines+markers",
                       name = lv[i], line = list(color = pal[(i - 1) %% length(pal) + 1], width = 3),
                       marker = list(size = 9, color = pal[(i - 1) %% length(pal) + 1]),
                       error_y = list(type = "data", array = 1.96 * ifelse(is.na(x$SE), 0, x$SE),
                                      color = pal[(i - 1) %% length(pal) + 1], thickness = 1))
    }
    dark_plot(
      fig |> layout(
        xaxis = list(title = input$a2_a, color = muted),
        yaxis = list(title = paste("Mean", input$a2_y), color = muted, gridcolor = border),
        legend = list(orientation = "h", x = 0, y = 1.15, title = list(text = paste0(input$a2_b, ": ")))
      )
    )
  })

  output$a2_heat <- renderPlotly({
    s <- a2_means()
    M <- tapply(s$Mean, list(s$B, s$A), function(v) v[1])
    dark_plot(
      plot_ly(z = M, x = colnames(M), y = rownames(M), type = "heatmap",
              colorscale = list(c(0, "#12163A"), c(1, purple)),
              hovertemplate = "%{y} · %{x}<br>Mean %{z:,.1f}<extra></extra>") |>
        layout(xaxis = list(color = muted, tickangle = -30), yaxis = list(color = muted))
    )
  })

  power_info <- reactive({
    d <- analysis_data()
    ok <- is.finite(d$Discount) & is.finite(d$Profit)
    a <- d$Profit[ok & d$Discount > 0]; b <- d$Profit[ok & d$Discount == 0]
    if (length(a) < 3 || length(b) < 3) return(NULL)
    dd <- abs(cohens_d(a, b))
    nh <- 2 / (1 / length(a) + 1 / length(b))
    list(d = dd, n1 = length(a), n2 = length(b), nh = nh,
         power = tryCatch(power.t.test(n = nh, delta = dd, sd = 1, sig.level = 0.05)$power, error = function(e) NA_real_))
  })

  output$a2_power <- renderText({
    p <- power_info()
    if (is.null(p) || is.na(p$power)) "n/a" else percent(p$power, accuracy = 0.1)
  })

  output$a2_power_curve <- renderPlotly({
    p <- power_info()
    ns <- unique(round(exp(seq(log(5), log(5000), length.out = 80))))
    eff <- c("Small (d = 0.2)" = 0.2, "Medium (d = 0.5)" = 0.5, "Large (d = 0.8)" = 0.8)
    if (!is.null(p) && is.finite(p$d) && p$d > 0) eff <- c(eff, setNames(p$d, paste0("Observed discount effect (d = ", sprintf("%.2f", p$d), ")")))
    cols <- c(blue, orange, green, pink)
    fig <- plot_ly()
    for (i in seq_along(eff)) {
      pw <- vapply(ns, function(n) power.t.test(n = n, delta = eff[[i]], sd = 1, sig.level = 0.05)$power, numeric(1))
      fig <- add_lines(fig, x = ns, y = pw, name = names(eff)[i], line = list(color = cols[i], width = 3))
    }
    dark_plot(
      fig |> layout(
        xaxis = list(title = "Sample size per group (log scale)", type = "log", color = muted, gridcolor = border),
        yaxis = list(title = "Statistical power", color = muted, gridcolor = border, range = c(0, 1), tickformat = ".0%"),
        shapes = list(hline(0.8, red)),
        legend = list(orientation = "h", x = 0, y = 1.18)
      )
    )
  })

  output$a2_n_table <- renderDT({
    p <- power_info()
    eff <- c(Small = 0.2, Medium = 0.5, Large = 0.8)
    out <- data.frame(Effect = paste0(names(eff), " (d = ", eff, ")"),
                      N_per_group = vapply(eff, function(e) ceiling(power.t.test(power = 0.8, delta = e, sd = 1)$n), numeric(1)),
                      stringsAsFactors = FALSE)
    if (!is.null(p) && is.finite(p$d) && p$d > 0.005) out <- rbind(out, data.frame(
      Effect = paste0("Observed discount effect (d = ", sprintf("%.3f", p$d), ")"),
      N_per_group = ceiling(power.t.test(power = 0.8, delta = p$d, sd = 1)$n)))
    datatable(out, rownames = FALSE, options = list(dom = "t")) |> formatRound("N_per_group", 0)
  })

  output$a2_insights <- renderUI({
    t <- a2_fit()$table; p <- power_info()
    int_p <- if (nrow(t) >= 3) t$P_Value[3] else NA
    div(
      class = "insight-card", style = "min-height:0; margin-top:6px;",
      h4("✦ Design Insights"),
      tags$ul(
        tags$li(if (!is.na(int_p) && int_p < 0.05)
          paste0("The ", input$a2_a, " × ", input$a2_b, " interaction is significant: strategy should be set per combination, not per factor alone.")
          else paste0("No significant ", input$a2_a, " × ", input$a2_b, " interaction: each factor's effect is broadly consistent across the other.")),
        if (!is.null(p) && !is.na(p$power)) tags$li(paste0("With ", comma(p$n1), " discounted and ", comma(p$n2),
                                                           " full-price orders, the discount test has ", percent(p$power, accuracy = 0.1),
                                                           " power, so a non-significant result would be ",
                                                           ifelse(p$power >= 0.8, "credible evidence of no effect.", "inconclusive rather than proof of no effect."))),
        tags$li("Partial η² reports practical size: with large retail datasets even tiny effects become 'significant'.")
      )
    )
  })


  # ==========================================================
  # ML EXTRAS — cross-validation, gains, McNemar
  # ==========================================================
  output$ml_best_cv <- renderText({
    ev <- ml_class_eval(); best <- ml_best_name()
    if (!"CV_AUC" %in% names(ev)) return("Click CV ▸")
    r <- ev[ev$Model == best, ]
    if (is.na(r$CV_AUC)) "n/a" else paste0(sprintf("%.3f", r$CV_AUC), " ± ", sprintf("%.3f", r$CV_SD))
  })

  output$ml_cv_chart <- renderPlotly({
    cv <- ml_cv()
    validate(need(!is.null(cv), "Click 'Run 5-fold cross-validation' in Training Settings to fill this chart."))
    cv <- cv[order(cv$CV_AUC), ]
    cv$Model <- factor(cv$Model, levels = cv$Model)
    dark_plot(
      plot_ly(cv, x = ~CV_AUC, y = ~Model, type = "bar", orientation = "h",
              marker = list(color = ifelse(cv$CV_AUC == max(cv$CV_AUC, na.rm = TRUE), green, purple)),
              error_x = list(type = "data", array = ifelse(is.na(cv$CV_SD), 0, cv$CV_SD), color = orange, thickness = 2)) |>
        layout(
          xaxis = list(title = "Mean AUC across 5 folds", color = muted, gridcolor = border,
                       range = c(max(0, min(cv$CV_AUC - cv$CV_SD, na.rm = TRUE) - 0.05), 1)),
          yaxis = list(title = "", color = muted),
          margin = list(l = 150), shapes = list(vline(0.5, red)), showlegend = FALSE
        )
    )
  })

  output$ml_gains <- renderPlotly({
    m <- ml_class(); best <- ml_best_name()
    loss_score <- 1 - m$probs[[best]]
    is_loss <- m$test$Profitable == "Loss"
    validate(need(sum(is_loss) > 0, "No orders of the minority class in the test set."))
    ord <- order(loss_score, decreasing = TRUE)
    d <- data.frame(Pop = seq_along(ord) / length(ord), Gain = cumsum(is_loss[ord]) / sum(is_loss))
    d <- d[unique(round(seq(1, nrow(d), length.out = min(300, nrow(d))))), ]
    top20 <- d$Gain[which.min(abs(d$Pop - 0.2))]
    dark_plot(
      plot_ly(d, x = ~Pop, y = ~Gain, type = "scatter", mode = "lines", name = best,
              line = list(color = green, width = 3), fill = "tozeroy", fillcolor = "rgba(68,230,168,0.15)") |>
        add_lines(x = c(0, 1), y = c(0, 1), name = "Random targeting", line = list(color = muted, dash = "dash")) |>
        layout(
          xaxis = list(title = paste0("Share of orders reviewed (highest ", tolower(m$lab[["Loss"]]), " risk first)"), color = muted, gridcolor = border, tickformat = ".0%"),
          yaxis = list(title = paste0("Share of ", tolower(m$lab[["Loss"]]), " orders caught"), color = muted, gridcolor = border, tickformat = ".0%"),
          title = list(text = paste0("Top 20% riskiest orders contain ", percent(top20, accuracy = 0.1), " of all ",
                                     if (m$mode == "loss") "losses" else "low-margin orders"),
                       font = list(size = 13, color = text)),
          legend = list(orientation = "h", x = 0.2, y = -0.2)
        )
    )
  })

  output$ml_mcnemar <- renderPrint({
    m <- ml_class(); ev <- ml_class_eval(); cutoff <- input$ml_cutoff %||% 0.5
    validate(need(nrow(ev) >= 2, "Need two models."))
    a <- ev$Model[1]; b <- ev$Model[2]
    truth <- m$test$Profitable == "Profit"
    ca <- (m$probs[[a]] >= cutoff) == truth
    cb <- (m$probs[[b]] >= cutoff) == truth
    tab <- table(factor(ca, levels = c(TRUE, FALSE), labels = c("Correct", "Wrong")),
                 factor(cb, levels = c(TRUE, FALSE), labels = c("Correct", "Wrong")))
    names(dimnames(tab)) <- c(a, b)
    cat("H0: both models have the same error rate on the test set\n\n")
    print(tab)
    cat("\n")
    res <- tryCatch(mcnemar.test(tab), error = function(e) NULL)
    if (is.null(res) || is.na(res$p.value)) {
      cat("The two models make identical predictions on every test order.\n")
    } else {
      print(res)
      cat(if (res$p.value < 0.05) paste0("Conclusion: ", a, " is significantly different from ", b, " (p < 0.05).\n")
          else paste0("Conclusion: no significant difference between ", a, " and ", b,
                      ".\nThe simpler / more interpretable model can be preferred.\n"))
    }
  })

  # ==========================================================
  # REGRESSION EXTRAS — specification comparison with nested F-tests
  # ==========================================================
  reg_compare <- reactive({
    m <- reg_model()
    df <- m$df; df$Y <- df$Target
    keep <- m$vars
    nums <- keep[vapply(keep, function(v) is.numeric(df[[v]]), logical(1))]
    base <- paste(keep, collapse = " + ")
    specs <- list("Linear (OLS)" = paste("Y ~", base))
    if (length(nums) > 0) specs[["Quadratic terms"]] <- paste("Y ~", base, "+", paste0("I(", nums, "^2)", collapse = " + "))
    if (length(keep) >= 2) specs[["Two-way interactions"]] <- paste0("Y ~ (", base, ")^2")
    base_fit <- lm(as.formula(specs[[1]]), data = df)
    do.call(rbind, lapply(names(specs), function(nm) {
      f <- as.formula(specs[[nm]])
      fit <- lm(f, data = df)
      s <- summary(fit)
      data.frame(
        Specification = nm,
        Parameters = sum(!is.na(coef(fit))),
        Adj_R2 = s$adj.r.squared,
        AIC = AIC(fit), BIC = BIC(fit),
        CV_RMSE = tryCatch(cv_rmse(f, df, "ols"), error = function(e) NA_real_),
        F_test_vs_OLS_p = if (nm == "Linear (OLS)") NA_real_ else
          tryCatch(anova(base_fit, fit)$`Pr(>F)`[2], error = function(e) NA_real_),
        stringsAsFactors = FALSE
      )
    }))
  })

  output$reg_compare_table <- renderDT({
    r <- reg_compare()
    r$Verdict <- ifelse(r$BIC == min(r$BIC), "Best by BIC", "")
    datatable(r, rownames = FALSE, options = list(dom = "t", scrollX = TRUE)) |>
      formatRound(c("Adj_R2"), 4) |>
      formatRound(c("AIC", "BIC", "CV_RMSE"), 1) |>
      formatSignif("F_test_vs_OLS_p", 3) |>
      formatStyle("Verdict", color = green, fontWeight = "bold")
  })

} # End server

shinyApp(ui = ui, server = server)
