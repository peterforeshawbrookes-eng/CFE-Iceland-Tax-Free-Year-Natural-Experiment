# CFE-Iceland-Tax-Free-Year-Natural-Experiment
A repository for The Centre for Family and Education's Research into the Tax Free Year in Iceland
#upload the file
install.packages("readxl")
install.packages("forecast")
install.packages("dplyr")
library(readxl)
data_period <- read_excel("Monthly_TFR_Estimates.xlsx", sheet = "TFR_Estimates")
library(forecast)
library(dplyr)
tfr_vars <- c(
  "JanTFR","FebTFR","MarTFR","AprTFR","MayTFR","JunTFR",
  "JulTFR","AugTFR","SepTFR","OctTFR","NovTFR","DecTFR",
  "Q1TFR","Q2TFR","Q3TFR","Q4TFR","TFRac"
)
build_trend_matrix <- function(t) {
  data.frame(
    linear = t,
    quadratic = t^2,
    exponential = exp(scale(t)),
    inverse = 1 / t,
    logarithmic = log(t)
  )
}
trend_terms <- colnames(build_trend_matrix(1:10))
trend_combinations <- unlist(
  lapply(1:length(trend_terms), function(k)
    combn(trend_terms, k, simplify = FALSE)),
  recursive = FALSE
)
fit_trend_models <- function(y, t) {
  X <- build_trend_matrix(t)
  results <- list()
  
  for (terms in trend_combinations) {
    df <- cbind(y = log(y), X[, terms, drop = FALSE])
    formula <- as.formula(
      paste("y ~", paste(terms, collapse = " + "))
    )
    
    fit <- tryCatch(lm(formula, data = df), error = function(e) NULL)
    if (!is.null(fit)) {
      results[[paste(terms, collapse = "+")]] <- fit
    }
  }
  results
}
fit_time_series_models <- function(y) {
  models <- list()
  
  # AR
  for (p in 1:5) {
    fit <- tryCatch(arima(y, order = c(p,0,0)), error = function(e) NULL)
    if (!is.null(fit)) models[[paste0("AR(",p,")")]] <- fit
  }
  
  # ARMA
  for (p in 1:5) for (q in 1:5) {
    fit <- tryCatch(arima(y, order = c(p,0,q)), error = function(e) NULL)
    if (!is.null(fit)) models[[paste0("ARMA(",p,",",q,")")]] <- fit
  }
  
  # ARIMA (no differencing assumed; add if you want)
  for (p in 1:5) for (q in 1:5) {
    fit <- tryCatch(arima(y, order = c(p,1,q)), error = function(e) NULL)
    if (!is.null(fit)) models[[paste0("ARIMA(",p,",1,",q,")")]] <- fit
  }
  
  models
}
model_results <- data.frame(
  variable = character(),
  model = character(),
  AIC = numeric(),
  BIC = numeric(),
  stringsAsFactors = FALSE
)

t <- data_period$Year

for (var in tfr_vars) {
  y <- as.numeric(data_period[[var]])
  
  ## --- Trend models ---
  trend_models <- fit_trend_models(y, t)
  
  for (name in names(trend_models)) {
    fit <- trend_models[[name]]
    model_results <- rbind(
      model_results,
      data.frame(
        variable = var,
        model = paste0("Trend: ", name),
        AIC = AIC(fit),
        BIC = BIC(fit)
      )
    )
  }
  
  ## --- Time-series models ---
  ts_models <- fit_time_series_models(log(y))
  
  for (name in names(ts_models)) {
    fit <- ts_models[[name]]
    model_results <- rbind(
      model_results,
      data.frame(
        variable = var,
        model = name,
        AIC = AIC(fit),
        BIC = BIC(fit)
      )
    )
  }
}
best_by_AIC <- model_results %>%
  group_by(variable) %>%
  slice_min(AIC, n = 1)

best_by_BIC <- model_results %>%
  group_by(variable) %>%
  slice_min(BIC, n = 1)

print(best_by_AIC)
print(best_by_BIC)

#check for heteroscedasticity

install.packages("FinTS")
library(FinTS)
