# scripts/02_eda_visuals.R
# Exploratory plots. Each figure is saved to outputs/plots/

library(tidyverse)
library(scales)

hotels <- readRDS("data/hotels_clean.rds")
dir.create("outputs/plots", showWarnings = FALSE, recursive = TRUE)

hotel_cols <- c("City Hotel" = "#1E4E79", "Resort Hotel" = "#D96B27")
my_theme <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), legend.position = "top")

# ---- Figure 1: bookings and cancellation rate by month ----------------------
monthly <- hotels %>%
  group_by(hotel, arrival_date_month) %>%
  summarise(bookings = n(), cancel_rate = mean(is_canceled), .groups = "drop")

fig1a <- ggplot(monthly, aes(arrival_date_month, bookings, fill = hotel)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = hotel_cols) +
  scale_y_continuous(labels = comma) +
  labs(title = "Bookings by arrival month", x = NULL, y = "Bookings", fill = NULL) +
  my_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1))

fig1b <- ggplot(monthly, aes(arrival_date_month, cancel_rate, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = hotel_cols) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 0.55)) +
  labs(title = "Cancellation rate by arrival month", x = NULL,
       y = "Cancellation rate", colour = NULL) +
  my_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1))

ggsave("outputs/plots/fig1a_bookings_by_month.png", fig1a, width = 8, height = 5, dpi = 300)
ggsave("outputs/plots/fig1b_cancel_rate_by_month.png", fig1b, width = 8, height = 5, dpi = 300)

# ---- Figure 2: lead time ----------------------------------------------------
lead_tbl <- hotels %>%
  group_by(hotel, lead_time_tier) %>%
  summarise(cancel_rate = mean(is_canceled), n = n(), .groups = "drop")

fig2 <- ggplot(lead_tbl, aes(lead_time_tier, cancel_rate, fill = hotel)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = percent(cancel_rate, accuracy = 1)),
            position = position_dodge(width = 0.9), vjust = -0.4, size = 3.2) +
  scale_fill_manual(values = hotel_cols) +
  scale_y_continuous(labels = percent, limits = c(0, 0.8)) +
  labs(title = "Longer lead time, higher cancellation risk",
       x = "Lead time (days between booking and arrival)",
       y = "Cancellation rate", fill = NULL) +
  my_theme
ggsave("outputs/plots/fig2_lead_time.png", fig2, width = 8, height = 5, dpi = 300)

# ---- Figure 3: market segment x deposit type --------------------------------
seg_dep <- hotels %>%
  filter(market_segment != "Undefined") %>%
  group_by(market_segment, deposit_type) %>%
  summarise(cancel_rate = mean(is_canceled), n = n(), .groups = "drop") %>%
  filter(n >= 50)

fig3 <- ggplot(seg_dep, aes(deposit_type, market_segment, fill = cancel_rate)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = paste0(percent(cancel_rate, accuracy = 1), "\n(n=", comma(n), ")")),
            colour = "white", size = 3.2, fontface = "bold") +
  scale_fill_gradient(low = "#2B7A78", high = "#A61C1C", labels = percent) +
  labs(title = "Cancellation rate by market segment and deposit type",
       subtitle = "Only combinations with at least 50 bookings are shown",
       x = "Deposit type", y = "Market segment", fill = "Cancel rate") +
  my_theme
ggsave("outputs/plots/fig3_segment_deposit.png", fig3, width = 9, height = 6, dpi = 300)

# ---- Figure 4: ADR by month and outcome -------------------------------------
adr_tbl <- hotels %>%
  group_by(hotel, arrival_date_month, cancel_status) %>%
  summarise(mean_adr = mean(adr_capped), .groups = "drop")

fig4 <- ggplot(adr_tbl, aes(arrival_date_month, mean_adr, colour = cancel_status,
                            group = cancel_status)) +
  geom_line(linewidth = 1) + geom_point() +
  facet_wrap(~hotel, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = c("Not_Canceled" = "#2B7A78", "Canceled" = "#C0392B")) +
  labs(title = "Average daily rate (capped) by month and outcome",
       x = NULL, y = "Mean ADR (EUR)", colour = NULL) +
  my_theme + theme(axis.text.x = element_text(angle = 40, hjust = 1))
ggsave("outputs/plots/fig4_adr_by_month.png", fig4, width = 8, height = 7, dpi = 300)

# ---- Figure 5: behaviour signals --------------------------------------------
drivers <- bind_rows(
  hotels %>% mutate(group = if_else(total_of_special_requests >= 3, "3+",
                                    as.character(total_of_special_requests)),
                    driver = "Special requests"),
  hotels %>% mutate(group = if_else(previous_cancellations > 0, "Has prior cancellation",
                                    "No prior cancellation"),
                    driver = "Cancellation history"),
  hotels %>% mutate(group = if_else(is_repeated_guest == 1, "Repeat guest", "New guest"),
                    driver = "Guest type")
) %>%
  group_by(driver, group) %>%
  summarise(cancel_rate = mean(is_canceled), n = n(), .groups = "drop")

fig5 <- ggplot(drivers, aes(group, cancel_rate, fill = cancel_rate)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = percent(cancel_rate, accuracy = 1)), vjust = -0.4, size = 3.2) +
  facet_wrap(~driver, scales = "free_x") +
  scale_fill_gradient(low = "#2B7A78", high = "#C0392B") +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  labs(title = "Cancellation rate by guest behaviour", x = NULL, y = "Cancellation rate") +
  my_theme + theme(axis.text.x = element_text(angle = 20, hjust = 1))
ggsave("outputs/plots/fig5_behaviour_signals.png", fig5, width = 10, height = 5, dpi = 300)

# ---- Summary table ----------------------------------------------------------
summary_tbl <- hotels %>%
  group_by(hotel, market_segment) %>%
  summarise(bookings = n(),
            cancel_rate_pct = round(mean(is_canceled) * 100, 1),
            mean_lead_time = round(mean(lead_time), 1),
            mean_adr = round(mean(adr_capped), 2),
            canceled_revenue_eur = round(sum(booking_revenue[is_canceled == 1])),
            .groups = "drop") %>%
  arrange(desc(bookings))
write_csv(summary_tbl, "outputs/eda_summary_table.csv")
write_csv(lead_tbl, "outputs/lead_time_table.csv")
write_csv(drivers, "outputs/behaviour_table.csv")
write_csv(seg_dep, "outputs/segment_deposit_table.csv")
message("EDA figures saved.")
