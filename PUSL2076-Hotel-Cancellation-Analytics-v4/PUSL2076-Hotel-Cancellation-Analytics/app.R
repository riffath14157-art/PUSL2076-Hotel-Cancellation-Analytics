# app.R
# Shiny dashboard for the hotel cancellation project.
# Run R/01 to R/04 first (run_all.R), then start with: shiny::runApp("app.R")

library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(DT)
library(scales)
library(ranger)

# ---- load results made by the pipeline --------------------------------------
needed <- c("outputs/app_data.rds", "outputs/model_comparison.csv",
            "outputs/rf_model.rds", "outputs/cluster_results.rds")
if (any(!file.exists(needed))) {
  stop("Some result files are missing. Run source('run_all.R') first.")
}

hotels   <- readRDS("outputs/app_data.rds")
models   <- read_csv("outputs/model_comparison.csv", show_col_types = FALSE)
rf_obj   <- readRDS("outputs/rf_model.rds")
clusters <- readRDS("outputs/cluster_results.rds")

rf_model <- rf_obj$model
template <- rf_obj$template   # one real row, used as the starting point for new bookings

overall_rate <- mean(hotels$is_canceled)
city_rate    <- mean(hotels$is_canceled[hotels$hotel == "City Hotel"])
resort_rate  <- mean(hotels$is_canceled[hotels$hotel == "Resort Hotel"])
lost_revenue <- sum(hotels$booking_revenue[hotels$is_canceled == 1])
rf_auc       <- models$roc_auc[models$model == "Random Forest"]

hotel_cols <- c("City Hotel" = "#1E4E79", "Resort Hotel" = "#D96B27")

# ---- user interface ---------------------------------------------------------
ui <- page_navbar(
  title = "Hotel Cancellation Dashboard",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1E4E79"),
  fillable = FALSE,

  # Tab 1
  nav_panel("Overview",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Bookings analysed", comma(nrow(hotels)), theme = "primary"),
      value_box("Overall cancellation rate", percent(overall_rate, 0.1),
                p(paste0("City ", percent(city_rate, 0.1), " | Resort ",
                         percent(resort_rate, 0.1))), theme = "danger"),
      value_box("Revenue lost to cancellations",
                paste0("EUR ", round(lost_revenue / 1e6, 1), "M"),
                p("capped ADR x nights"), theme = "warning"),
      value_box("Random forest AUC", round(rf_auc, 3), p("test set"), theme = "success")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Cancellation rate by arrival month"),
           plotlyOutput("month_plot", height = "350px")),
      card(card_header("Model comparison (test set)"), DTOutput("model_table"))
    )
  ),

  # Tab 2
  nav_panel("Explore",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("f_hotel", "Hotel", c("All", "City Hotel", "Resort Hotel")),
        selectInput("f_segment", "Market segment",
                    c("All", sort(unique(as.character(hotels$market_segment))))),
        selectInput("f_deposit", "Deposit type",
                    c("All", sort(unique(as.character(hotels$deposit_type))))),
        sliderInput("f_lead", "Lead time (days)", 0, 740, c(0, 740))
      ),
      card(card_header("Cancellation rate by lead time"),
           plotlyOutput("lead_plot", height = "350px")),
      card(card_header("Bookings in the current filter"), textOutput("filter_count"))
    )
  ),

  # Tab 3
  nav_panel("Segments",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Silhouette width for each k"),
           plotlyOutput("sil_plot", height = "320px")),
      card(card_header("Segment size vs cancellation rate"),
           plotlyOutput("seg_plot", height = "320px"))
    ),
    card(card_header("Segment profiles"), DTOutput("seg_table"))
  ),

  # Tab 4
  nav_panel("Risk scorer",
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        selectInput("i_hotel", "Hotel", levels(template$hotel)),
        numericInput("i_lead", "Lead time (days)", 120, min = 0, max = 700),
        numericInput("i_adr", "Average daily rate (EUR)", 110, min = 0, max = 500),
        numericInput("i_nights", "Total nights", 3, min = 1, max = 30),
        selectInput("i_market", "Market segment", levels(template$market_segment),
                    selected = "Online TA"),
        selectInput("i_deposit", "Deposit type", levels(template$deposit_type),
                    selected = "No Deposit"),
        selectInput("i_customer", "Customer type", levels(template$customer_type),
                    selected = "Transient"),
        selectInput("i_country", "Country", levels(template$country_grp), selected = "PRT"),
        sliderInput("i_requests", "Special requests", 0, 5, 0),
        numericInput("i_prev", "Previous cancellations", 0, min = 0, max = 20),
        hr(),
        numericInput("i_rooms", "Rooms in a similar group of bookings", 100, min = 10, max = 500)
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        uiOutput("box_risk"), uiOutput("box_loss"), uiOutput("box_buffer")
      ),
      card(card_header("Suggested action"), uiOutput("advice"))
    )
  )
)

# ---- server -----------------------------------------------------------------
server <- function(input, output, session) {

  # Tab 1
  output$month_plot <- renderPlotly({
    df <- hotels %>%
      group_by(hotel, arrival_date_month) %>%
      summarise(rate = round(mean(is_canceled) * 100, 1), .groups = "drop")
    p <- ggplot(df, aes(arrival_date_month, rate, colour = hotel, group = hotel)) +
      geom_line() + geom_point() +
      scale_colour_manual(values = hotel_cols) +
      labs(x = NULL, y = "Cancellation rate (%)", colour = NULL) +
      theme_minimal() + theme(axis.text.x = element_text(angle = 40, hjust = 1))
    ggplotly(p)
  })

  output$model_table <- renderDT({
    models %>%
      select(Model = model, Accuracy = accuracy, Precision = precision,
             Recall = recall, F1 = f1, AUC = roc_auc) %>%
      datatable(options = list(dom = "t"), rownames = FALSE)
  })

  # Tab 2
  filtered <- reactive({
    df <- hotels %>% filter(lead_time >= input$f_lead[1], lead_time <= input$f_lead[2])
    if (input$f_hotel != "All")   df <- df %>% filter(hotel == input$f_hotel)
    if (input$f_segment != "All") df <- df %>% filter(market_segment == input$f_segment)
    if (input$f_deposit != "All") df <- df %>% filter(deposit_type == input$f_deposit)
    df
  })

  output$lead_plot <- renderPlotly({
    df <- filtered()
    validate(need(nrow(df) > 0, "No bookings match these filters."))
    df <- df %>% group_by(lead_time_tier) %>%
      summarise(rate = round(mean(is_canceled) * 100, 1), n = n(), .groups = "drop")
    p <- ggplot(df, aes(lead_time_tier, rate, text = paste0("n = ", comma(n)))) +
      geom_col(fill = "#1E4E79") +
      labs(x = "Lead time", y = "Cancellation rate (%)") + theme_minimal()
    ggplotly(p, tooltip = c("y", "text"))
  })

  output$filter_count <- renderText({
    df <- filtered()
    paste0(comma(nrow(df)), " bookings, cancellation rate ",
           ifelse(nrow(df) > 0, percent(mean(df$is_canceled), 0.1), "n/a"))
  })

  # Tab 3
  output$sil_plot <- renderPlotly({
    p <- ggplot(clusters$k_metrics, aes(k, avg_silhouette)) +
      geom_line(colour = "#2B7A78") + geom_point(size = 3, colour = "#1E4E79") +
      labs(x = "k", y = "Average silhouette") + theme_minimal()
    ggplotly(p)
  })

  output$seg_plot <- renderPlotly({
    p <- ggplot(clusters$profiles, aes(mean_adr, cancel_rate_pct, size = bookings,
                                       colour = segment)) +
      geom_point(alpha = 0.8) +
      labs(x = "Mean ADR (EUR)", y = "Cancellation rate (%)", colour = NULL, size = NULL) +
      theme_minimal()
    ggplotly(p)
  })

  output$seg_table <- renderDT({
    datatable(clusters$profiles, options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })

  # Tab 4: build one new booking from the template row and score it
  score <- reactive({
    nb <- template
    nb$hotel <- factor(input$i_hotel, levels = levels(template$hotel))
    nb$lead_time <- input$i_lead
    nb$adr_capped <- input$i_adr
    nb$adr_per_guest <- input$i_adr / 2
    nb$total_stay <- input$i_nights
    nb$market_segment <- factor(input$i_market, levels = levels(template$market_segment))
    nb$deposit_type <- factor(input$i_deposit, levels = levels(template$deposit_type))
    nb$customer_type <- factor(input$i_customer, levels = levels(template$customer_type))
    nb$country_grp <- factor(input$i_country, levels = levels(template$country_grp))
    nb$total_of_special_requests <- input$i_requests
    nb$previous_cancellations <- input$i_prev
    nb$adults <- 2; nb$children <- 0; nb$babies <- 0
    nb$weekend_ratio <- 0.3

    prob  <- predict(rf_model, data = nb)$predictions[1, "Canceled"]
    value <- input$i_nights * input$i_adr
    list(prob = prob, value = value, loss = prob * value)
  })

  output$box_risk <- renderUI({
    s <- score()
    col <- if (s$prob >= 0.6) "danger" else if (s$prob >= 0.35) "warning" else "success"
    value_box("Predicted cancellation risk", percent(s$prob, 0.1), theme = col)
  })
  output$box_loss <- renderUI({
    s <- score()
    value_box("Expected revenue at risk", paste0("EUR ", round(s$loss, 0)),
              p(paste0("of EUR ", round(s$value, 0), " booking value")), theme = "primary")
  })
  output$box_buffer <- renderUI({
    s <- score()
    extra <- floor(input$i_rooms * s$prob * 0.85)
    value_box("Illustrative overbooking buffer", paste0("+", extra, " rooms"),
              p(paste0("85% of expected cancellations in ", input$i_rooms, " similar bookings")),
              theme = "secondary")
  })
  output$advice <- renderUI({
    p <- score()$prob
    if (p >= 0.6) {
      div(class = "alert alert-danger",
          strong("High risk: "), "ask for a card guarantee or a refundable deposit and send a reconfirmation message 14 days before arrival.")
    } else if (p >= 0.35) {
      div(class = "alert alert-warning",
          strong("Medium risk: "), "send a personalised pre-arrival message (for example room preferences or transfers) to encourage commitment.")
    } else {
      div(class = "alert alert-success",
          strong("Low risk: "), "no extra action needed. Do not count on this booking for overbooking.")
    }
  })
}

shinyApp(ui, server)
