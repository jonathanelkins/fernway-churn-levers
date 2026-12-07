# =============================================================================
# data_dictionary.R
# -----------------------------------------------------------------------------
# Human-written descriptions for every column. build_data_dictionary() in
# helpers.R profiles the data and joins these on, so types, ranges and
# missingness are always computed from the data, never typed by hand.
# If a column is added and not described here, the dictionary flags it.
# =============================================================================

dict_customers <- c(
  customer_id         = "Unique customer key (primary key).",
  region              = "US region of the customer's delivery address; also determines the fulfilment centre.",
  acquisition_channel = "Marketing channel that brought the customer in.",
  plan_tier           = "Subscription tier; sets the price per box.",
  household_size      = "Number of people the customer orders for.",
  nps_score           = "Most recent Net Promoter survey answer (0-10). NA = never responded.",
  signup_date         = "Date the subscription began (approximate)."
)

dict_customer_months <- c(
  customer_id     = "Foreign key to customers.",
  month           = "Calendar month (first day). Grain: one row per customer per active month.",
  tenure_months   = "Months since sign-up at the start of this month.",
  boxes_shipped   = "Boxes delivered this month (0-4; customers can skip weeks).",
  late_boxes      = "Boxes that arrived after the promised delivery window.",
  support_tickets = "Customer-service tickets opened this month.",
  got_discount    = "1 if the 20% loyalty discount was applied this month.",
  gross_revenue   = "List-price revenue before discounts ($).",
  discount_cost   = "Revenue given up to the loyalty discount ($).",
  net_revenue     = "Revenue actually collected: gross minus discount ($).",
  churned         = "1 if the customer cancelled at the end of this month (target variable)."
)