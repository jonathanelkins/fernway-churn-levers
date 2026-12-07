# =============================================================================
# helpers.R
# -----------------------------------------------------------------------------
# Small, single-purpose functions used throughout report.qmd.
# Rule of thumb: if a block of code appears twice, or hides an idea behind
# syntax, it becomes a named function here.
#
#   1. Formatting      fmt_pct(), fmt_usd(), theme_fernway()
#   2. Documentation   build_data_dictionary()
#   3. BI / KPIs       kpi_summary()
#   4. Modelling       prep_model_data(), auc_roc(), fit_models(),
#                      cv_compare(), decile_table(), truth_table()
#   5. Business value  value_of_save(), churn_under()
# =============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# ---- 1. Formatting ----------------------------------------------------------

#' Format a proportion as a percentage string, e.g. 0.0312 -> "3.1%"
fmt_pct <- function(x, accuracy = 0.1) scales::percent(x, accuracy = accuracy)

#' Format dollars, abbreviating large values, e.g. 1234567 -> "$1.2M"
#' (written by hand rather than with scales::cut_short_scale() so it behaves
#' the same on every version of {scales})
fmt_usd <- function(x, digits = 1) {
  a <- abs(x)
  body <- dplyr::case_when(
    a >= 1e6 ~ paste0(formatC(a / 1e6, format = "f", digits = digits), "M"),
    a >= 1e3 ~ paste0(formatC(a / 1e3, format = "f", digits = digits), "K"),
    TRUE     ~ formatC(a, format = "f", digits = 0, big.mark = ",")
  )
  paste0(ifelse(x < 0, "-$", "$"), body)
}

#' One consistent, minimal ggplot theme for every chart in the report
theme_fernway <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          plot.title.position = "plot",
          plot.title = element_text(face = "bold"),
          legend.position = "top")
}

# Highlight colour for the "problem" series; everything else is grey
fern_highlight <- "#1F6F8B"
fern_grey      <- "#9AA0A6"

# ---- 2. Documentation -------------------------------------------------------

#' Build a data dictionary by profiling a data frame and attaching
#' human-written descriptions.
#'
#' @param df           data frame to document
#' @param descriptions named character vector: names = column names
#' @return tibble: variable, type, description, example, % missing, n distinct
build_data_dictionary <- function(df, descriptions) {
  tibble(
    variable    = names(df),
    type        = vapply(df, \(x) class(x)[1], character(1)),
    description = unname(descriptions[names(df)]),
    example     = vapply(df, \(x) {
      v <- x[!is.na(x)]
      if (is.numeric(v)) paste0(format(min(v)), " to ", format(max(v)))
      else paste(head(unique(as.character(v)), 3), collapse = ", ")
    }, character(1)),
    pct_missing = vapply(df, \(x) mean(is.na(x)), numeric(1)),
    n_distinct  = vapply(df, \(x) length(unique(x)), integer(1))
  ) |>
    mutate(description = coalesce(description, "(undocumented: add a description)"),
           pct_missing = fmt_pct(pct_missing))
}

# ---- 3. BI / KPIs -----------------------------------------------------------

#' Standard KPI block. Works on the joined customer-month table and on any
#' grouping you pass in, e.g. kpi_summary(df, region) or kpi_summary(df, month).
kpi_summary <- function(df, ...) {
  df |>
    group_by(...) |>
    summarise(
      customer_months = n(),
      churn_rate      = mean(churned),                       # monthly
      late_rate       = sum(late_boxes) / sum(boxes_shipped),
      tickets_per_100 = 100 * mean(support_tickets),
      arpu            = mean(net_revenue),                   # $ per active month
      net_revenue     = sum(net_revenue),
      discount_spend  = sum(discount_cost),
      .groups = "drop"
    )
}

# ---- 4. Modelling -----------------------------------------------------------

#' Turn the joined table into a modelling table.
#' Missing NPS is imputed with a supplied value (the TRAINING median, to avoid
#' leaking test information) and flagged so the model can learn that
#' "did not answer" may itself be informative.
prep_model_data <- function(df, nps_fill) {
  df |>
    mutate(
      nps_missing  = as.integer(is.na(nps_score)),
      nps_c        = coalesce(nps_score, nps_fill) - 7,     # centred at 7
      log_tenure   = log1p(tenure_months),
      # Reference levels chosen so coefficients compare directly to the truth
      plan_tier    = factor(plan_tier, c("Standard", "Basic", "Premium")),
      acquisition_channel = factor(acquisition_channel,
                                   c("Organic", "Search", "Paid Social", "Referral", "Partner")),
      region       = factor(region,
                            c("Northeast", "Southeast", "Midwest", "Southwest", "West")),
      churned_f    = factor(churned, levels = c(0, 1))
    )
}

# One formula shared by both models, so the comparison is fair
churn_formula <- churned ~ late_boxes + support_tickets + got_discount +
  log_tenure + nps_c + nps_missing + plan_tier + acquisition_channel +
  region + household_size + boxes_shipped

#' Area under the ROC curve via the rank (Mann-Whitney) identity:
#' the probability that a random churner is scored above a random stayer.
auc_roc <- function(truth, prob) {
  r  <- rank(prob)
  n1 <- sum(truth == 1); n0 <- sum(truth == 0)
  (sum(r[truth == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' Fit the two candidate models on one training set.
#'   glm    : interpretable, gives effect sizes we can turn into levers
#'   ranger : random forest, flexible, often better at ranking risk
fit_models <- function(train, trees = 300) {
  list(
    glm = glm(churn_formula, data = train, family = binomial()),
    rf  = ranger::ranger(
      update(churn_formula, churned_f ~ .), data = train,
      probability = TRUE, num.trees = trees, min.node.size = 200,
      importance = "impurity")
  )
}

#' Predicted churn probability from either model type
predict_churn <- function(model, newdata) {
  if (inherits(model, "ranger")) {
    predict(model, newdata)$predictions[, "1"]
  } else {
    predict(model, newdata, type = "response")
  }
}

#' Grouped K-fold cross-validation. Folds are split by CUSTOMER so the same
#' person never appears in both the fitting and the scoring data.
cv_compare <- function(train, v = 5, trees = 200) {
  folds <- rsample::group_vfold_cv(train, group = customer_id, v = v)
  purrr::map_dfr(seq_along(folds$splits), \(i) {
    fit_df  <- rsample::analysis(folds$splits[[i]])
    hold_df <- rsample::assessment(folds$splits[[i]])
    m <- fit_models(fit_df, trees = trees)
    tibble(fold = i,
           glm  = auc_roc(hold_df$churned, predict_churn(m$glm, hold_df)),
           rf   = auc_roc(hold_df$churned, predict_churn(m$rf,  hold_df)))
  })
}

#' Lift table: sort by predicted risk, cut into deciles, compare actual churn.
decile_table <- function(truth, prob) {
  tibble(truth, prob) |>
    mutate(decile = ntile(-prob, 10)) |>          # decile 1 = highest risk
    group_by(decile) |>
    summarise(predicted = mean(prob), actual = mean(truth), n = n(),
              .groups = "drop") |>
    mutate(lift = actual / mean(truth),
           share_of_churners = cumsum(actual * n) / sum(actual * n))
}

#' Compare fitted glm coefficients with the simulator's true parameters.
#' This is only possible because the data are synthetic, and it is the best
#' evidence that the method works: it recovers effects we planted.
truth_table <- function(fit, params) {
  b <- params$churn
  true_b <- c(
    late_boxes = b$late_box, support_tickets = b$ticket,
    got_discount = b$discount, log_tenure = b$log_tenure, nps_c = b$nps_centered,
    plan_tierBasic   = b$tier[["Basic"]]   - b$tier[["Standard"]],
    plan_tierPremium = b$tier[["Premium"]] - b$tier[["Standard"]],
    setNames(b$channel[-1], paste0("acquisition_channel", names(b$channel)[-1])),
    setNames(rep(0, 4), paste0("region", params$regions[-1]))
  )
  est <- coef(fit); se <- sqrt(diag(vcov(fit)))
  terms <- names(true_b)
  tibble(term     = terms,
         truth    = unname(true_b),
         estimate = unname(est[terms]),
         lower    = estimate - 1.96 * unname(se[terms]),
         upper    = estimate + 1.96 * unname(se[terms])) |>
    mutate(covered = truth >= lower & truth <= upper)
}

# ---- 5. Business value ------------------------------------------------------

#' Dollar value of preventing one churn ("a save"): the gross margin a
#' customer is expected to produce over the next `horizon` months, given a
#' constant monthly churn rate. Uses the geometric-series sum
#'   sum_{k=0}^{h-1} (1 - c)^k = (1 - (1 - c)^h) / c
value_of_save <- function(arpu, churn, margin, horizon) {
  expected_months <- (1 - (1 - churn)^horizon) / churn
  arpu * margin * expected_months
}

#' Value a discount policy over a scored table (needs columns cost, save_prob).
#' `send` is either a logical vector (send to these rows) or a single number
#' between 0 and 1 (send to that share at random, valued at its expectation).
policy_value <- function(scored, send, value_save) {
  if (is.numeric(send) && length(send) == 1) {
    reach <- send
    spend <- send * sum(scored$cost)
    saves <- send * sum(scored$save_prob)
  } else {
    reach <- mean(send)
    spend <- sum(scored$cost[send])
    saves <- sum(scored$save_prob[send])
  }
  tibble(reach = reach, spend = spend, saves = saves,
         net_value = saves * value_save - spend)
}

#' Average predicted churn after applying a what-if change to the data.
#' `...` are dplyr::mutate() expressions describing the scenario, e.g.
#'   churn_under(fit, df, late_boxes = late_boxes * 0.5)
churn_under <- function(model, data, ...) {
  mean(predict_churn(model, mutate(data, ...)))
}