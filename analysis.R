# Estimating the share of workers who work from home in North Carolina
# Original R analysis by Darya Klincheva for an MSc group assignment
# Usage in the project directory with a local copy of the course file
# source("analysis.R")
# results <- run_analysis("a2_data_group_9.csv")

rmse <- function(error) sqrt(mean(error^2))
identifiers <- c("geoid", "state", "county")
target <- "pct_wfh"

prepare_tracts <- function(path) {
  raw <- read.csv(path, colClasses = c(geoid = "character"), stringsAsFactors = FALSE)
  stopifnot(nrow(raw) == 2672L, ncol(raw) == 39L, !anyDuplicated(raw$geoid),
            all(raw$state == "North Carolina"), !anyNA(raw$pop))
  # Count pre-existing blanks separately from unavailable Census estimates.
  missing <- sum(is.na(raw))
  numeric_cols <- vapply(raw, is.numeric, logical(1))
  raw[numeric_cols] <- lapply(raw[numeric_cols], function(x) {
    replace(x, !is.na(x) & x == -666666666, NA_real_)
  })
  codes <- sum(is.na(raw)) - missing
  eligible <- raw[raw$pop >= 500, ]
  dat <- eligible[complete.cases(eligible), ]
  stopifnot(nrow(dat) == 2498L, all(dat$pct_wfh >= 0 & dat$pct_wfh <= 100))
  counts <- list(raw = nrow(raw), existing_na = missing, missing_codes = codes,
                 population_excluded = nrow(raw) - nrow(eligible),
                 incomplete_excluded = nrow(eligible) - nrow(dat),
                 final = nrow(dat), counties = length(unique(dat$county)),
                 mean_share = mean(dat$pct_wfh), median_share = median(dat$pct_wfh),
                 income_at_max = sum(dat$med_hh_income == max(dat$med_hh_income)),
                 value_at_max = sum(dat$med_value == max(dat$med_value)))
  list(data = dat, counts = counts)
}

split_tracts <- function(dat) {
  set.seed(123, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  rows <- sample.int(nrow(dat), floor(nrow(dat) * 0.8))
  fields <- setdiff(names(dat), identifiers)
  train <- dat[rows, fields]
  test <- dat[-rows, fields]
  stopifnot(!any(dat$geoid[rows] %in% dat$geoid[-rows]), nrow(test) == 500L)
  list(train = train, test = test, train_county = dat$county[rows],
       test_county = dat$county[-rows], predictors = setdiff(fields, target))
}

# The original descriptive analysis uses all retained tracts. Predictor selection
# and the principal components below use the training split only.
describe_tracts <- function(dat, predictors) {
  x <- dat[predictors]
  r <- cor(x)
  ij <- which(upper.tri(r), arr.ind = TRUE)
  pairs <- data.frame(a = colnames(r)[ij[, 1]], b = colnames(r)[ij[, 2]], r = r[ij])
  association <- data.frame(term = predictors, r = drop(cor(x, dat$pct_wfh)),
                            row.names = NULL)
  # Aggregate histogram intervals, without individual records.
  bins <- function(z) {
    h <- hist(z, breaks = 35, plot = FALSE)
    data.frame(middle = h$mids, count = h$counts)
  }
  list(associations = association, pairs = pairs[order(-abs(pairs$r))[1:10], ],
       income = bins(x$med_hh_income), property = bins(x$med_value))
}

fit_components <- function(x) {
  pc <- princomp(x, cor = TRUE)
  eigenvalues <- unname(pc$sdev^2)
  k <- sum(eigenvalues > 1)
  # The ten skewed variables and transformation are from the original analysis.
  skewed <- c("pct_transit", "pct_large_bldg", "pct_vacant", "pct_no_vehicle",
              "med_value", "unemp_rate", "pct_foreign", "med_hh_income",
              "pct_poverty", "pop")
  transformed <- cbind(x[setdiff(names(x), skewed)], log(x[skewed] + 1))
  pc_log <- princomp(transformed, cor = TRUE)
  logged <- unname(pc_log$sdev^2)
  spectrum <- data.frame(component = seq_along(eigenvalues), eigenvalue = eigenvalues,
                         cumulative = cumsum(eigenvalues) / sum(eigenvalues),
                         logged = logged, log_cumulative = cumsum(logged) / sum(logged))
  loadings <- cor(x, pc$scores)[, seq_len(k), drop = FALSE]
  colnames(loadings) <- paste0("PC", seq_len(k))
  # The first component's share of total standardised predictor variance.
  share <- function(data, i) {
    resampled <- princomp(data[i, ], cor = TRUE)
    unname(resampled$sdev[1]^2 / ncol(data))
  }
  set.seed(123)
  replicates <- boot::boot(x, statistic = share, R = 1000)$t[, 1]
  list(k = k, k_log = sum(logged > 1), k80 = which(spectrum$cumulative >= .80)[1],
       spectrum = spectrum, loadings = data.frame(term = names(x), loadings, row.names = NULL),
       ci = unname(quantile(replicates, c(.025, .975))), bootstrap_n = length(replicates))
}

fit_original <- function(d, k) {
  # PCR chooses the count by the eigenvalue criterion. Cross-validation
  # describes training error at each size, without tuning on the test data.
  set.seed(123)
  pcr <- pls::pcr(pct_wfh ~ ., ncomp = k, data = d$train, scale = TRUE, validation = "CV")
  ols <- lm(pct_wfh ~ ., data = d$train)
  cv <- pcr$validation$pred[, 1, , drop = TRUE]
  list(ols = as.numeric(predict(ols, newdata = d$test)),
       pcr = as.numeric(predict(pcr, newdata = d$test, ncomp = k)),
       cv_rmse = unname(apply(cv, 2, function(v) rmse(v - d$train$pct_wfh))))
}

test_performance <- function(d, pred) {
  y <- d$test$pct_wfh
  score <- function(label, estimates) {
    e <- estimates - y
    data.frame(model = label, rmse = rmse(e), mae = mean(abs(e)),
               outside_range = sum(estimates < 0 | estimates > 100))
  }
  overall <- rbind(score("Training mean", rep(mean(d$train$pct_wfh), length(y))),
                   score("OLS", pred$ols), score("PCR", pred$pcr))
  # Rank observed shares only after predicting. These are descriptive groups.
  group <- dplyr::ntile(y, 10)
  by_group <- function(g) {
    i <- group == g
    data.frame(decile = g, n = sum(i), observed = mean(y[i]),
               ols_mean = mean(pred$ols[i]), pcr_mean = mean(pred$pcr[i]),
               ols_rmse = rmse(pred$ols[i] - y[i]), pcr_rmse = rmse(pred$pcr[i] - y[i]))
  }
  deciles <- do.call(rbind, lapply(1:10, by_group))
  stopifnot(all(deciles$n == 50), abs(sqrt(mean(deciles$ols_rmse^2)) - overall$rmse[2]) < 1e-9,
            abs(sqrt(mean(deciles$pcr_rmse^2)) - overall$rmse[3]) < 1e-9)
  list(overall = overall, deciles = deciles, cv_rmse = pred$cv_rmse)
}

# Portfolio extension. A utility chooses areas from predictions alone.
# The observed top decile is used only to evaluate the completed lists.
review_lists <- function(y, pred) {
  high <- dplyr::ntile(y, 10) == 10
  sizes <- seq(10, 150, by = 10)
  hits <- function(estimates) {
    ordering <- order(estimates, decreasing = TRUE)
    cumsum(high[ordering])[sizes]
  }
  data.frame(review = sizes, ols = hits(pred$ols), pcr = hits(pred$pcr),
             random_expected = sizes * mean(high))
}

# Portfolio extension. Hold out whole counties within the original training
# set to check whether the results depend on sharing counties across folds.
county_check <- function(d, k) {
  set.seed(123)
  counties <- sample(sort(unique(d$train_county), method = "radix"))
  fold <- rep(1:10, length.out = length(counties))[match(d$train_county, counties)]
  y <- d$train$pct_wfh
  pred <- matrix(NA_real_, nrow(d$train), 3, dimnames = list(NULL, c("Mean", "OLS", "PCR")))
  for (j in 1:10) {
    hold <- fold == j
    stopifnot(!any(d$train_county[hold] %in% d$train_county[!hold]))
    tr <- d$train[!hold, ]
    validation <- d$train[hold, ]
    ols <- lm(pct_wfh ~ ., data = tr)
    pcr <- pls::pcr(pct_wfh ~ ., ncomp = k, data = tr, scale = TRUE)
    pred[hold, ] <- cbind(rep(mean(tr$pct_wfh), sum(hold)),
                          predict(ols, validation),
                          as.numeric(predict(pcr, validation, ncomp = k)))
  }
  stopifnot(all(is.finite(pred)))
  list(folds = length(unique(fold)), counties = length(counties),
       test_counties = length(unique(d$test_county)),
       shared = length(intersect(d$train_county, d$test_county)),
       rmse = unname(apply(pred, 2, function(p) rmse(p - y))))
}

run_analysis <- function(path = "a2_data_group_9.csv") {
  if (!file.exists(path)) stop("Full estimation needs the original course CSV. Use the default report mode to review the existing results.")
  suppressPackageStartupMessages(library(pls))
  clean <- prepare_tracts(path)
  d <- split_tracts(clean$data)
  pca <- fit_components(d$train[d$predictors])
  stopifnot(pca$k == 7L, length(d$predictors) == 35L)
  pred <- fit_original(d, pca$k)
  packages <- c("pls","boot","dplyr","ggplot2","jsonlite","knitr","rmarkdown")
  versions <- vapply(packages, function(p) as.character(packageVersion(p)), character(1))
  list(sample = clean$counts, train_n = nrow(d$train), test_n = nrow(d$test),
       exploratory = describe_tracts(clean$data, d$predictors), pca = pca,
       performance = test_performance(d, pred), review = review_lists(d$test$pct_wfh, pred),
       county = county_check(d, pca$k),
       software = paste(c(paste("R", getRversion()), paste(packages, versions)), collapse = ", "))
}
