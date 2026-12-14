# scripts/01_data_prep.R
# Loads the hotel booking data, checks its quality, cleans it, builds new
# variables and saves the datasets used by the other scripts.

library(tidyverse)

dir.create("data", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

# ---- 1. Load the data -------------------------------------------------------
raw_path <- "data/hotels.csv"
data_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2020/2020-02-11/hotels.csv"

if (!file.exists(raw_path)) {
  message("Downloading hotels.csv ...")
  download.file(data_url, destfile = raw_path, mode = "wb")
}

# the file writes missing values as the text "NULL", so we tell read_csv about it
hotels_raw <- read_csv(raw_path, na = c("", "NA", "NULL"), show_col_types = FALSE)

# ---- 2. Data quality audit (before changing anything) -----------------------
dup_flag        <- duplicated(hotels_raw)
n_dupes         <- sum(dup_flag)
n_miss_children <- sum(is.na(hotels_raw$children))
n_miss_country  <- sum(is.na(hotels_raw$country))
n_miss_agent    <- sum(is.na(hotels_raw$agent))
n_miss_company  <- sum(is.na(hotels_raw$company))
n_neg_adr       <- sum(hotels_raw$adr < 0)
guests_raw      <- hotels_raw$adults + replace_na(hotels_raw$children, 0) + hotels_raw$babies
n_zero_guests   <- sum(guests_raw == 0)

# ---- 3. Cleaning ------------------------------------------------------------
hotels_clean <- hotels_raw %>%
  mutate(
    is_exact_duplicate = dup_flag,
    children = replace_na(children, 0),            # only 4 missing -> assume no children
    country  = replace_na(country, "UNK"),         # keep the booking, label country unknown
    has_agent   = if_else(is.na(agent), 0L, 1L),   # agent/company IDs are mostly missing,
    has_company = if_else(is.na(company), 0L, 1L), # so keep only "was one involved?"
    total_guests = adults + children + babies
  ) %>%
  filter(total_guests > 0, adr >= 0)               # impossible rows

# ADR has a few huge values (max 5400), so cap it at the 99th percentile
adr_cap <- quantile(hotels_clean$adr, 0.99)

# ---- 4. Feature engineering -------------------------------------------------
hotels_clean <- hotels_clean %>%
  mutate(
    adr_capped = pmin(adr, adr_cap),
    arrival_date_month = factor(arrival_date_month, levels = month.name),
    total_stay = stays_in_weekend_nights + stays_in_week_nights,
    weekend_ratio = if_else(total_stay > 0, stays_in_weekend_nights / total_stay, 0),
    adr_per_guest = adr_capped / total_guests,
    booking_revenue = adr_capped * total_stay,
    room_type_changed = if_else(reserved_room_type != assigned_room_type, 1L, 0L),
    prior_bookings = previous_cancellations + previous_bookings_not_canceled,
    prior_cancel_rate = if_else(prior_bookings > 0, previous_cancellations / prior_bookings, 0),
    lead_time_tier = cut(lead_time,
                         breaks = c(-Inf, 7, 30, 90, 180, Inf),
                         labels = c("0-7 days", "8-30 days", "31-90 days",
                                    "91-180 days", "181+ days")),
    cancel_status = factor(if_else(is_canceled == 1, "Canceled", "Not_Canceled"),
                           levels = c("Not_Canceled", "Canceled"))
  )

# ---- 5. Dataset for modelling -----------------------------------------------
# Only variables known when the booking is made are kept.
# Left out on purpose:
#   reservation_status, reservation_status_date -> they reveal the outcome (leakage)
#   assigned_room_type / room_type_changed, booking_changes -> decided AFTER booking
#   exact duplicate rows -> identical rows could land in both train and test sets
hotels_model <- hotels_clean %>%
  filter(!is_exact_duplicate) %>%
  mutate(
    country_grp   = fct_lump_n(factor(country), 20, other_level = "Other"),
    market_segment = fct_lump_min(factor(market_segment), 100, other_level = "Other"),
    distribution_channel = fct_lump_min(factor(distribution_channel), 100, other_level = "Other"),
    customer_type = factor(customer_type),
    deposit_type  = factor(deposit_type),
    meal = fct_lump_min(factor(meal), 100, other_level = "Other"),
    hotel = factor(hotel)
  ) %>%
  select(cancel_status, is_canceled, hotel, lead_time, arrival_date_month,
         arrival_date_week_number, total_stay, weekend_ratio, adults, children,
         babies, meal, country_grp, market_segment, distribution_channel,
         is_repeated_guest, previous_cancellations, previous_bookings_not_canceled,
         deposit_type, has_agent, has_company, days_in_waiting_list, customer_type,
         adr_capped, adr_per_guest, required_car_parking_spaces,
         total_of_special_requests)

# small file used by the Shiny app
app_data <- hotels_clean %>%
  select(hotel, arrival_date_month, market_segment, deposit_type, lead_time,
         lead_time_tier, is_canceled, adr_capped, total_stay, booking_revenue)

saveRDS(hotels_clean, "data/hotels_clean.rds")
saveRDS(hotels_model, "data/hotels_model.rds")
saveRDS(app_data,     "outputs/app_data.rds")

# ---- 6. Save an audit table for the report ----------------------------------
rate <- function(x) round(mean(x) * 100, 2)
audit <- tibble(
  item = c("Raw rows", "Raw columns", "Exact duplicate rows", "Missing children",
           "Missing country", "Missing agent", "Missing company",
           "Negative ADR rows", "Zero-guest rows", "Rows after cleaning",
           "ADR 99th percentile cap (EUR)", "Rows capped",
           "Rows used for modelling (duplicates removed)",
           "Overall cancellation rate (%)", "City Hotel cancellation rate (%)",
           "Resort Hotel cancellation rate (%)"),
  value = c(nrow(hotels_raw), ncol(hotels_raw), n_dupes, n_miss_children,
            n_miss_country, n_miss_agent, n_miss_company, n_neg_adr, n_zero_guests,
            nrow(hotels_clean), round(adr_cap, 2), sum(hotels_clean$adr > adr_cap),
            nrow(hotels_model), rate(hotels_clean$is_canceled),
            rate(hotels_clean$is_canceled[hotels_clean$hotel == "City Hotel"]),
            rate(hotels_clean$is_canceled[hotels_clean$hotel == "Resort Hotel"]))
)
write_csv(audit, "outputs/data_audit_summary.csv")
print(audit, n = Inf)
