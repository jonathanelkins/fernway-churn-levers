# =============================================================================
# simulate_data.R
# -----------------------------------------------------------------------------
# Generates a synthetic, *fictional* subscription meal-kit business
# ("Fernway Kitchen") from probability distributions. Nothing is hard-coded:
# every customer and every month is a random draw. The only fixed values are
# the PARAMETERS of the data-generating process (DGP) in sim_params(), which
# act as the hidden "ground truth" the analysis later tries to recover.
#
# Two tables are produced:
#   customers        one row per customer (static attributes)
#   customer_months  one row per customer per active month (behaviour + churn)
# =============================================================================

library(dplyr)
library(tibble)
library(purrr)

# -----------------------------------------------------------------------------
# sim_params(): the ground truth.
# Charge a number here, re-render the report, and every result updates.
# -----------------------------------------------------------------------------
sim_params <- function() {
  list(
    start_date        = as.Date("2026-01-01"),
    n_months          = 12,
    n_initial         = 6000,   # customers already active on day one
    new_per_month     = 400,    # Poisson mean of new sign-ups each month
    
    regions        = c("Northeast", "Southeast", "Midwest", "Southwest", "West"),
    region_probs   = c(0.24, 0.20, 0.18, 0.18, 0.20),
    channels       = c("Organic", "Search", "Paid Social", "Referral", "Partner"),
    channel_probs  = c(0.25, 0.25, 0.25, 0.15, 0.10),
    tiers          = c("Basic", "Standard", "Premium"),
    tier_probs     = c(0.40, 0.40, 0.20),
    box_price      = c(Basic = 15, Standard = 21, Premium = 30),  # $ per box
    
    boxes_per_month = 4,        # weekly delivery
    skip_prob       = 0.12,     # chance a given week is skipped
    
    # Late-delivery probability per box. The Southwest fulfilment centre is
    # the planted operational problem; Q4 adds a holiday-volume bump.
    late_prob_base  = 0.05,
    late_prob_sw    = 0.18,
    late_q4_bump    = 0.06,
    
    # Support tickets ~ Poisson(base + per_late * late boxes)
    ticket_base     = 0.10,
    ticket_per_late = 0.60,
    
    # Current marketing policy: a 20% "loyalty" discount mailed to a random
    # 30% of active customers each month (i.e. untargeted).
    discount_rate   = 0.20,
    discount_reach  = 0.30,
    
    nps_missing     = 0.08,     # share of customers who never answered NPS
    
    # Monthly churn model (log-odds scale). These are what the glm should find.
    churn = list(
      intercept    = -3.30,
      late_box     =  0.45,     # per late box this month
      ticket       =  0.25,     # per support ticket this month
      discount     = -0.55,     # received the loyalty discount this month
      log_tenure   = -0.30,     # per unit of log(1 + tenure months)
      nps_centered = -0.12,     # per NPS point above 7
      tier         = c(Basic = 0.25, Standard = 0, Premium = -0.30),
      channel      = c(Organic = 0, Search = 0.10, `Paid Social` = 0.40,
                       Referral = -0.35, Partner = 0.15)
    )
  )
}

# -----------------------------------------------------------------------------
# simulate_customers(): static attributes for every customer who will ever
# appear in the year (the day-one base plus monthly sign-ups).
# -----------------------------------------------------------------------------
simulate_customers <- function(p) {
  # How many new customers arrive in each month (random, Poisson)
  new_counts <- rpois(p$n_months, p$new_per_month)
  
  # start_month = 0 means "already a customer on 1 Jan"
  start_month <- c(rep(0L, p$n_initial),
                   rep(seq_len(p$n_months), times = new_counts))
  n <- length(start_month)
  
  # Existing customers have 0-36 months of history; new ones start at 0
  prior_tenure <- ifelse(start_month == 0L,
                         sample(0:36, n, replace = TRUE), 0L)
  
  # True NPS (0-10) leans higher for Premium; some answers are then hidden
  tier   <- sample(p$tiers, n, replace = TRUE, prob = p$tier_probs)
  nps_mu <- c(Basic = 6.3, Standard = 7.0, Premium = 7.8)[tier]
  nps    <- pmin(10, pmax(0, round(rnorm(n, nps_mu, 1.8))))
  
  tibble(
    customer_id          = sprintf("C%06d", seq_len(n)),
    region               = sample(p$regions, n, replace = TRUE, prob = p$region_probs),
    acquisition_channel  = sample(p$channels, n, replace = TRUE, prob = p$channel_probs),
    plan_tier            = tier,
    household_size       = pmin(6L, 1L + rpois(n, 1.6)),
    nps_true             = nps,
    nps_score            = ifelse(runif(n) < p$nps_missing, NA_real_, nps),
    start_month          = start_month,
    prior_tenure         = prior_tenure,
    signup_date          = p$start_date + months_to_days(start_month - prior_tenure)
  )
}

# Convert a vector of month offsets into day offsets (approx. 30.44 days/month)
months_to_days <- function(m) round(m * 30.44)

# -----------------------------------------------------------------------------
# simulate_activity(): walk forward month by month. Each active customer
# receives boxes, some arrive late, tickets get filed, a random subset gets
# the discount, and then each customer churns with a probability given by the
# logistic model in sim_params()$churn. Churned customers drop out.
# -----------------------------------------------------------------------------

simulate_activity <- function(customers, p) {
  b <- p$churn
  active <- rep(FALSE, nrow(customers))
  churned_already <- rep(FALSE, nrow(customers))
  out <- vector("list", p$n_months)
  
  for (m in seq_len(p$n_months)) {
    # Customers whose start month has arrived and who have not churned
    active <- customers$start_month <= m & !churned_already
    cm <- customers[active, ]
    n <- nrow(cm)
    
    late_p <- ifelse(cm$region == "Southwest", p$late_prob_sw, p$late_prob_base) +
      ifelse(m >= 10, p$late_q4_bump, 0)
    
    boxes   <- rbinom(n, p$boxes_per_month, 1 - p$skip_prob)
    late    <- rbinom(n, boxes, late_p)
    tickets <- rpois(n, p$ticket_base + p$ticket_per_late * late)
    disc    <- rbinom(n, 1, p$discount_reach)
    tenure  <- cm$prior_tenure + (m - pmax(cm$start_month, 1L))
    
    gross   <- boxes * p$box_price[cm$plan_tier]
    revenue <- gross * (1 - p$discount_rate * disc)
    
    # The churn equation: linear predictor -> probability -> coin flip
    eta <- b$intercept +
      b$late_box     * late +
      b$ticket       * tickets +
      b$discount     * disc +
      b$log_tenure   * log1p(tenure) +
      b$nps_centered * (cm$nps_true - 7) +
      b$tier[cm$plan_tier] +
      b$channel[cm$acquisition_channel]
    churn <- rbinom(n, 1, plogis(eta))
    
    out[[m]] <- tibble(
      customer_id     = cm$customer_id,
      month           = seq(p$start_date, by = "month", length.out = p$n_months)[m],
      tenure_months   = as.integer(tenure),
      boxes_shipped   = boxes,
      late_boxes      = late,
      support_tickets = tickets,
      got_discount    = disc,
      gross_revenue   = unname(gross),
      discount_cost   = unname(gross-revenue),
      net_revenue     = unname(revenue),
      churned         = churn
    )
    
    churned_already[active] <- churn == 1
  }
  bind_rows(out)
}

# -----------------------------------------------------------------------------
# simulate_fernway(): the one function the report calls.
# -----------------------------------------------------------------------------
simulate_fernway <- function(seed = 2026, params = sim_params()) {
  set.seed(seed)                                  # reproducible randomness
  customers <- simulate_customers(params)
  months    <- simulate_activity(customers, params)
  
  # nps_true is the hidden truth used only by the simulator; analysts never
  # see it, so drop it (and simulation bookkeeping columns) before returning.
  customers <- customers |> 
    select(-nps_true, -start_month, -prior_tenure)
  
  list(customers = customers, customer_months = months, params = params)
}
