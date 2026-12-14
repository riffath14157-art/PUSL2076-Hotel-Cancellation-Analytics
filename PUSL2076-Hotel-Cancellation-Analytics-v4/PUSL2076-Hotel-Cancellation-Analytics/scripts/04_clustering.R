# scripts/04_clustering.R
# Groups bookings into behavioural segments with K-Means (no cancellation info used).

library(tidyverse)
library(cluster)
library(scales)

set.seed(2076)
hotels <- readRDS("data/hotels_clean.rds")

cluster_vars <- c("lead_time", "total_stay", "adr_capped", "total_guests",
                  "total_of_special_requests", "previous_cancellations", "booking_changes")

# K-Means uses distances, so put all variables on the same scale first
scaled <- scale(hotels[, cluster_vars])

# Silhouette needs a distance matrix (too big for 119k rows), so use a 5,000 row sample
idx <- sample(nrow(scaled), 5000)
sample_mat  <- scaled[idx, ]
sample_dist <- dist(sample_mat)

k_values <- 2:8
k_metrics <- map_dfr(k_values, function(k) {
  km <- kmeans(sample_mat, centers = k, nstart = 20, iter.max = 50)
  sil <- silhouette(km$cluster, sample_dist)
  tibble(k = k, wcss = km$tot.withinss, avg_silhouette = mean(sil[, "sil_width"]))
})
write_csv(k_metrics, "outputs/cluster_metrics.csv")
print(k_metrics)

best_k <- k_metrics$k[which.max(k_metrics$avg_silhouette)]
message("k chosen by highest silhouette: ", best_k)

km_final <- kmeans(scaled, centers = best_k, nstart = 25, iter.max = 100)
hotels$segment <- factor(paste("Segment", km_final$cluster))

profiles <- hotels %>%
  group_by(segment) %>%
  summarise(bookings = n(),
            share_pct = round(100 * n() / nrow(hotels), 1),
            cancel_rate_pct = round(mean(is_canceled) * 100, 1),
            mean_lead_time = round(mean(lead_time), 1),
            mean_stay = round(mean(total_stay), 2),
            mean_adr = round(mean(adr_capped), 2),
            mean_guests = round(mean(total_guests), 2),
            mean_requests = round(mean(total_of_special_requests), 2),
            mean_prior_cancels = round(mean(previous_cancellations), 2),
            mean_booking_changes = round(mean(booking_changes), 2),
            city_hotel_pct = round(mean(hotel == "City Hotel") * 100, 1),
            .groups = "drop") %>%
  arrange(desc(cancel_rate_pct))
write_csv(profiles, "outputs/cluster_profiles.csv")
print(profiles, width = Inf)

# ---- plots ----
p_elbow <- ggplot(k_metrics, aes(k, wcss)) +
  geom_line(colour = "#1E4E79") + geom_point(size = 3, colour = "#1E4E79") +
  geom_vline(xintercept = best_k, linetype = "dashed", colour = "#C0392B") +
  scale_y_continuous(labels = comma) +
  labs(title = "Elbow plot", x = "Number of clusters (k)", y = "Within-cluster sum of squares") +
  theme_minimal(base_size = 12)
p_sil <- ggplot(k_metrics, aes(k, avg_silhouette)) +
  geom_line(colour = "#2B7A78") + geom_point(size = 3, colour = "#2B7A78") +
  geom_vline(xintercept = best_k, linetype = "dashed", colour = "#C0392B") +
  labs(title = "Average silhouette width", x = "Number of clusters (k)", y = "Silhouette") +
  theme_minimal(base_size = 12)
ggsave("outputs/plots/fig9a_elbow.png", p_elbow, width = 6, height = 4.5, dpi = 300)
ggsave("outputs/plots/fig9b_silhouette.png", p_sil, width = 6, height = 4.5, dpi = 300)

fig10 <- ggplot(profiles, aes(reorder(segment, cancel_rate_pct), cancel_rate_pct, fill = mean_adr)) +
  geom_col() +
  geom_text(aes(label = paste0(cancel_rate_pct, "%  (n=", comma(bookings), ")")), hjust = -0.05) +
  coord_flip() +
  scale_y_continuous(limits = c(0, max(profiles$cancel_rate_pct) * 1.35)) +
  scale_fill_gradient(low = "#2B7A78", high = "#D96B27") +
  labs(title = "Cancellation rate by behavioural segment", x = NULL,
       y = "Cancellation rate (%)", fill = "Mean ADR (EUR)") +
  theme_minimal(base_size = 12)
ggsave("outputs/plots/fig10_segments.png", fig10, width = 8, height = 5, dpi = 300)

saveRDS(list(k_metrics = k_metrics, profiles = profiles, best_k = best_k),
        "outputs/cluster_results.rds")
message("Clustering finished.")
