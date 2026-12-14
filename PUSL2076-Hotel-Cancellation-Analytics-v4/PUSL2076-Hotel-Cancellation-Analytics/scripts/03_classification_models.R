# scripts/03_classification_models.R
# Predicts whether a booking will be cancelled.
# Model A: logistic regression (simple baseline)
# Model B: random forest (ranger), tuned with 5-fold cross-validation

library(tidyverse)
library(ranger)
library(pROC)
library(scales)

set.seed(2076)
d <- readRDS("data/hotels_model.rds")

# ---- 1. Train / test split (80/20, keeping the cancel share equal) ----------
d <- d %>%
  group_by(cancel_status) %>%
  mutate(set = if_else(row_number() %in% sample(n(), round(0.8 * n())), "train", "test")) %>%
  ungroup()

train <- d %>% filter(set == "train")
test  <- d %>% filter(set == "test")
cat("Train rows:", nrow(train), " Test rows:", nrow(test), "\n")

predictors <- c("hotel", "lead_time", "arrival_date_month", "arrival_date_week_number",
                "total_stay", "weekend_ratio", "adults", "children", "babies", "meal",
                "country_grp", "market_segment", "distribution_channel",
                "is_repeated_guest", "previous_cancellations",
                "previous_bookings_not_canceled", "deposit_type", "has_agent",
                "has_company", "days_in_waiting_list", "customer_type", "adr_capped",
                "adr_per_guest", "required_car_parking_spaces", "total_of_special_requests")

# ---- 2. Logistic regression -------------------------------------------------
glm_formula <- as.formula(paste("is_canceled ~", paste(predictors, collapse = " + ")))
glm_fit <- glm(glm_formula, data = train, family = binomial)
glm_prob <- predict(glm_fit, newdata = test, type = "response")

# ---- 3. Random forest: tune mtry and min.node.size --------------------------
rf_cols <- c("cancel_status", predictors)
tune_data <- train %>% slice_sample(n = 15000) %>% select(all_of(rf_cols))
fold_id <- sample(rep(1:5, length.out = nrow(tune_data)))

grid <- expand.grid(mtry = c(4, 8, 12), min_node = c(20, 50))
grid$cv_auc <- NA

for (i in seq_len(nrow(grid))) {
  aucs <- numeric(5)
  for (f in 1:5) {
    fit <- ranger(cancel_status ~ ., data = tune_data[fold_id != f, ],
                  num.trees = 150, mtry = grid$mtry[i],
                  min.node.size = grid$min_node[i], probability = TRUE, seed = 2076)
    p <- predict(fit, data = tune_data[fold_id == f, ])$predictions[, "Canceled"]
    aucs[f] <- as.numeric(auc(tune_data$cancel_status[fold_id == f], p,
                              levels = c("Not_Canceled", "Canceled"), direction = "<",
                              quiet = TRUE))
  }
  grid$cv_auc[i] <- mean(aucs)
  cat("mtry =", grid$mtry[i], " min.node.size =", grid$min_node[i],
      " CV AUC =", round(grid$cv_auc[i], 4), "\n")
}
write_csv(grid, "outputs/rf_tuning_results.csv")

best <- grid[which.max(grid$cv_auc), ]
cat("Best settings: mtry =", best$mtry, " min.node.size =", best$min_node, "\n")

# ---- 4. Final random forest on the whole training set -----------------------
train_rf <- train %>% select(all_of(rf_cols))
rf_fit <- ranger(cancel_status ~ ., data = train_rf, num.trees = 200,
                 mtry = best$mtry, min.node.size = best$min_node,
                 probability = TRUE, importance = "impurity", seed = 2076)
rf_prob <- predict(rf_fit, data = test)$predictions[, "Canceled"]

# ---- 5. Evaluation on the test set ------------------------------------------
evaluate <- function(prob, name, threshold = 0.5) {
  truth <- test$cancel_status == "Canceled"
  pred  <- prob >= threshold
  tp <- sum(pred & truth); fp <- sum(pred & !truth)
  fn <- sum(!pred & truth); tn <- sum(!pred & !truth)
  precision <- tp / (tp + fp)
  recall    <- tp / (tp + fn)
  # business view: how much of the cancelled room-nights / revenue did we flag?
  nights  <- test$total_stay
  revenue <- test$total_stay * test$adr_capped
  tibble(model = name,
         accuracy  = (tp + tn) / length(truth),
         precision = precision,
         recall    = recall,
         f1        = 2 * precision * recall / (precision + recall),
         roc_auc   = as.numeric(auc(truth, prob, direction = "<", quiet = TRUE)),
         nights_recall_pct  = 100 * sum(nights[pred & truth]) / sum(nights[truth]),
         revenue_captured_pct = 100 * sum(revenue[pred & truth]) / sum(revenue[truth]),
         TP = tp, FP = fp, FN = fn, TN = tn)
}

results <- bind_rows(evaluate(glm_prob, "Logistic Regression"),
                     evaluate(rf_prob,  "Random Forest")) %>%
  mutate(across(where(is.numeric) & !c(TP, FP, FN, TN), ~ round(.x, 4)))
write_csv(results, "outputs/model_comparison.csv")
print(results)

# ---- 6. Plots ---------------------------------------------------------------
truth_bin <- test$cancel_status == "Canceled"
roc_glm <- roc(truth_bin, glm_prob, direction = "<", quiet = TRUE)
roc_rf  <- roc(truth_bin, rf_prob,  direction = "<", quiet = TRUE)
roc_df <- bind_rows(
  tibble(fpr = 1 - roc_glm$specificities, tpr = roc_glm$sensitivities,
         model = paste0("Logistic Regression (AUC = ", round(auc(roc_glm), 3), ")")),
  tibble(fpr = 1 - roc_rf$specificities, tpr = roc_rf$sensitivities,
         model = paste0("Random Forest (AUC = ", round(auc(roc_rf), 3), ")")))

fig6 <- ggplot(roc_df, aes(fpr, tpr, colour = model)) +
  geom_line(linewidth = 1) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  scale_colour_manual(values = c("#D96B27", "#1E4E79")) +
  labs(title = "ROC curves on the test set", x = "False positive rate",
       y = "True positive rate", colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave("outputs/plots/fig6_roc_curves.png", fig6, width = 7, height = 5.5, dpi = 300)

imp <- tibble(feature = names(rf_fit$variable.importance),
              importance = rf_fit$variable.importance) %>%
  arrange(desc(importance)) %>% slice_head(n = 15)
write_csv(imp, "outputs/rf_variable_importance.csv")

fig7 <- ggplot(imp, aes(reorder(feature, importance), importance)) +
  geom_col(fill = "#1E4E79") + coord_flip() +
  labs(title = "Top 15 variables in the random forest", x = NULL,
       y = "Importance (mean decrease in impurity)") +
  theme_minimal(base_size = 12)
ggsave("outputs/plots/fig7_variable_importance.png", fig7, width = 8, height = 5.5, dpi = 300)

cm <- results %>% filter(model == "Random Forest") %>%
  summarise(`Predicted Canceled / Actual Canceled` = TP,
            `Predicted Canceled / Actual Not` = FP,
            `Predicted Not / Actual Canceled` = FN,
            `Predicted Not / Actual Not` = TN)
cm_df <- tibble(predicted = c("Canceled", "Canceled", "Not_Canceled", "Not_Canceled"),
                actual    = c("Canceled", "Not_Canceled", "Canceled", "Not_Canceled"),
                count     = c(results$TP[2], results$FP[2], results$FN[2], results$TN[2]))
fig8 <- ggplot(cm_df, aes(actual, predicted, fill = count)) +
  geom_tile() +
  geom_text(aes(label = comma(count)), size = 6, colour = "white") +
  scale_fill_gradient(low = "#7FA6C9", high = "#1E4E79") +
  labs(title = "Random forest confusion matrix (test set)", x = "Actual", y = "Predicted") +
  theme_minimal(base_size = 12) + theme(legend.position = "none")
ggsave("outputs/plots/fig8_confusion_matrix.png", fig8, width = 6, height = 5, dpi = 300)

# ---- 7. Save the model and a template row for the Shiny app -----------------
saveRDS(list(model = rf_fit, template = train_rf[1, ], predictors = predictors,
             best = best),
        "outputs/rf_model.rds")

# logistic regression coefficients (odds ratios) for the report
glm_tbl <- tibble(term = names(coef(glm_fit)), odds_ratio = exp(coef(glm_fit))) %>%
  filter(!is.na(odds_ratio)) %>% arrange(desc(odds_ratio))
write_csv(glm_tbl, "outputs/glm_odds_ratios.csv")
message("Classification finished.")
