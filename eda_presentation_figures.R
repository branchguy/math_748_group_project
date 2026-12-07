# Presentation EDA: late-delivery rates and benefit distributions.
# From the project directory: source("eda_presentation_figures.R")
# Uses df_clean when present; otherwise reads the local DataCo_cleaned.csv and
# applies the project's duplicate/canceled-shipment cleaning steps.

library(dplyr)
library(ggplot2)
library(forcats)
library(tidyr)

if (!exists("df_clean")) {
  if (!file.exists("DataCo_cleaned.csv")) {
    stop("Run the project cleaning chunks first, or run from the project directory containing DataCo_cleaned.csv.")
  }
  df_clean <- read.csv("DataCo_cleaned.csv", check.names = FALSE,
                       fileEncoding = "UTF-8") %>%
    select(-any_of(c("Product Description", "Order Zipcode"))) %>%
    distinct() %>%
    filter(`Delivery Status` != "Shipping canceled") %>%
    select(-any_of(c("Customer Email", "Customer Password", "Customer Fname",
                     "Customer Lname", "Customer Street", "Product Image",
                     "Product Description", "Product Status", "Delivery Status",
                     "Days for shipping (real)")))
}

required <- c("Shipping Mode", "Late_delivery_risk", "Category Name", "Benefit per order", "Market",
              "Days for shipment (scheduled)", "Order Item Product Price",
              "Order Item Quantity", "Order Item Discount Rate")
stopifnot(all(required %in% names(df_clean)))
dir.create("eda_figures", showWarnings = FALSE, recursive = TRUE)

# Rates have a group-specific denominator; unobserved/invalid outcomes are excluded.
late_rows <- df_clean %>%
  transmute(mode = as.character(`Shipping Mode`),
            late = as.character(Late_delivery_risk)) %>%
  filter(!is.na(mode), nzchar(trimws(mode)), late %in% c("0", "1"))
stopifnot(nrow(late_rows) > 0)
overall_late <- mean(late_rows$late == "1")
late_summary <- late_rows %>%
  group_by(mode) %>%
  summarise(n = n(), late_n = sum(late == "1"), rate = late_n / n,
            .groups = "drop") %>%
  arrange(desc(rate))

late_plot <- ggplot(late_summary, aes(x = rate, y = fct_reorder(mode, rate))) +
  geom_vline(xintercept = overall_late, linetype = "dashed", colour = "#C36A3A", linewidth = 0.8) +
  geom_col(fill = "#6078A8", width = 0.65) +
  geom_label(aes(label = sprintf("%.1f%%  (n = %s)", 100 * rate, format(n, big.mark = ",", trim = TRUE))),
             hjust = -0.05, size = 4.3, colour = "#333333", fill = "white", linewidth = 0) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"),
                     breaks = seq(0, 1, by = 0.2), limits = c(0, 1.38),
                     expand = expansion(mult = c(0, 0))) +
  labs(title = "Late delivery varies by shipping mode",
       subtitle = sprintf("Dashed line: overall late rate %.1f%%", 100 * overall_late),
       x = "Item rows marked late", y = NULL,
       caption = "Cleaned data; canceled shipments excluded. Counts are item rows, not orders.") +
  theme_minimal(base_size = 15) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.caption = element_text(size = 9))

# Rank categories by available item-row count before viewing their benefits.
benefit_rows <- df_clean %>%
  transmute(category = as.character(`Category Name`), benefit = as.numeric(`Benefit per order`)) %>%
  filter(!is.na(category), nzchar(trimws(category)), is.finite(benefit))
stopifnot(nrow(benefit_rows) > 0)
top_categories <- benefit_rows %>% count(category, sort = TRUE) %>% slice_head(n = 10)
benefit_top <- benefit_rows %>% semi_join(top_categories, by = "category")
benefit_summary <- benefit_top %>%
  group_by(category) %>%
  summarise(n = n(), median = median(benefit), q1 = quantile(benefit, 0.25),
            q3 = quantile(benefit, 0.75), min = min(benefit), max = max(benefit),
            .groups = "drop") %>% arrange(desc(median))

# Zoom for legibility. coord_cartesian zooms after calculating boxplot statistics,
# so it does not discard observations from the summaries.
zoom <- c(-200, 250)
n_outside <- sum(benefit_top$benefit < zoom[1] | benefit_top$benefit > zoom[2])
benefit_top <- benefit_top %>%
  left_join(top_categories, by = "category") %>%
  mutate(category_label = paste0(category, "  (n = ", format(n, big.mark = ",", trim = TRUE), ")"),
         category_label = fct_reorder(category_label, benefit, .fun = median))
benefit_plot <- ggplot(benefit_top, aes(x = benefit, y = category_label)) +
  geom_vline(xintercept = 0, colour = "#C36A3A", linetype = "dashed", linewidth = 0.8) +
  geom_boxplot(fill = "#6078A8", colour = "#374151", width = 0.65,
               staplewidth = 0.5, outlier.shape = 16, outlier.size = 0.7,
               outlier.alpha = 0.20) +
  coord_cartesian(xlim = zoom) +
  scale_x_continuous(labels = function(x) paste0(ifelse(x < 0, "−$", "$"), format(abs(x), big.mark = ","))) +
  labs(title = "Benefit per order by product category",
       subtitle = "10 largest categories; ordered by median benefit",
       x = "Benefit per order ($)", y = NULL,
       caption = sprintf("Item rows; boxes use all data. Zoom: −$200 to $250; %s of %s rows outside view.\nPoints are boxplot outliers; overlapping points may obscure frequency.",
                         format(n_outside, big.mark = ","), format(nrow(benefit_top), big.mark = ","))) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.caption = element_text(size = 9))

# Compare a second, nonredundant categorical predictor with the outcome.
market_rows <- df_clean %>%
  transmute(market = trimws(as.character(Market)), late = as.character(Late_delivery_risk)) %>%
  filter(!is.na(market), nzchar(market), late %in% c("0", "1"))
stopifnot(nrow(market_rows) > 0)
market_overall <- mean(market_rows$late == "1")
market_summary <- market_rows %>% group_by(market) %>%
  summarise(n = n(), late_n = sum(late == "1"), rate = late_n / n, .groups = "drop") %>%
  arrange(desc(rate))
market_plot <- ggplot(market_summary, aes(x = rate, y = fct_reorder(market, rate))) +
  geom_vline(xintercept = market_overall, linetype = "dashed", colour = "#C36A3A", linewidth = 0.8) +
  geom_col(fill = "#6078A8", width = 0.65) +
  geom_label(aes(label = sprintf("%.1f%%  (n = %s)", rate * 100,
                                 format(n, big.mark = ",", trim = TRUE))),
             hjust = -0.05, size = 4.3, fill = "white", linewidth = 0) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2),
                     labels = function(x) paste0(round(x * 100), "%"),
                     expand = expansion(mult = c(0, 0.04))) +
  labs(title = "Late delivery rates are similar across markets",
       subtitle = sprintf("Dashed line: overall late rate %.1f%%", market_overall * 100),
       x = "Item rows marked late", y = NULL,
       caption = "Cleaned data; canceled shipments excluded. Counts are item rows, not orders.") +
  theme_minimal(base_size = 15) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.caption = element_text(size = 9))

# Distribution of the response for all valid cleaned item rows (not just the
# ten categories in the boxplot). Zoom is applied after binning the full data.
hist_values <- as.numeric(df_clean$`Benefit per order`)
hist_values <- hist_values[is.finite(hist_values)]
stopifnot(length(hist_values) > 0)
hist_zoom <- c(-500, 500)
hist_outside <- sum(hist_values < hist_zoom[1] | hist_values > hist_zoom[2])
hist_loss_pct <- 100 * mean(hist_values < 0)
hist_median <- median(hist_values)
benefit_hist <- ggplot(data.frame(benefit = hist_values), aes(x = benefit)) +
  geom_histogram(aes(fill = after_stat(x < 0)), binwidth = 20, boundary = 0, closed = "left",
                 colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, colour = "#283645", linewidth = 0.8) +
  scale_fill_manual(values = c("TRUE" = "#C36A3A", "FALSE" = "#6078A8"),
                    labels = c("FALSE" = "Nonnegative benefit", "TRUE" = "Loss"),
                    name = NULL) +
  scale_x_continuous(breaks = seq(-500, 500, 100),
                     labels = function(x) paste0(ifelse(x < 0, "−$", "$"), abs(x))) +
  scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE),
                     expand = expansion(mult = c(0, 0.05))) +
  coord_cartesian(xlim = hist_zoom) +
  labs(title = "Most item rows have a positive benefit",
       subtitle = sprintf("Median: $%.2f  |  Loss-making rows: %.1f%%  |  Bin width: $20",
                          hist_median, hist_loss_pct),
       x = "Benefit per order ($)", y = "Number of item rows",
       caption = sprintf("Cleaned data (n = %s). Zoom: −$500 to $500; %s rows outside view.\nFull range: −$%s to $%s; canceled shipments excluded.",
                         format(length(hist_values), big.mark = ","),
                         format(hist_outside, big.mark = ","),
                         format(abs(min(hist_values)), big.mark = ",", nsmall = 2),
                         format(max(hist_values), big.mark = ",", nsmall = 2))) +
  theme_minimal(base_size = 15) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold"), plot.caption = element_text(size = 9),
        legend.position = "top", legend.justification = "left")

# Delivery rate by scheduled time, using valid item-row labels.
days_rows <- df_clean %>%
  transmute(days = as.numeric(`Days for shipment (scheduled)`),
            late = as.character(Late_delivery_risk)) %>%
  filter(is.finite(days), late %in% c("0", "1"))
stopifnot(nrow(days_rows) > 0)
days_overall <- mean(days_rows$late == "1")
days_summary <- days_rows %>%
  group_by(days) %>%
  summarise(n = n(), late_n = sum(late == "1"), rate = late_n / n, .groups = "drop") %>%
  arrange(days)
days_plot <- ggplot(days_summary, aes(x = factor(days), y = rate)) +
  geom_hline(yintercept = days_overall, linetype = "dashed", colour = "#C36A3A", linewidth = 0.8) +
  geom_col(fill = "#6078A8", width = 0.58) +
  geom_label(aes(label = sprintf("%.1f%%\nn = %s", rate * 100,
                                format(n, big.mark = ",", trim = TRUE))),
             vjust = -0.1, size = 4.3, fill = "white", linewidth = 0) +
  scale_y_continuous(limits = c(0, 1.20), breaks = seq(0, 1, 0.2),
                     labels = function(x) paste0(round(x * 100), "%"),
                     expand = expansion(mult = c(0, 0))) +
  labs(title = "Late delivery by scheduled shipping time",
       subtitle = sprintf("Dashed line: overall late rate %.1f%%", 100 * days_overall),
       x = "Scheduled shipping days", y = "Item rows marked late",
       caption = "Cleaned data; canceled shipments excluded. Counts are item rows, not orders.") +
  theme_minimal(base_size = 15) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.caption = element_text(size = 9))

# Numeric checkout variables and both responses, on one complete-case sample.
# Direct outcome/leakage columns and identifiers are excluded.
cor_data <- df_clean %>%
  transmute(`Late delivery (0/1)` = suppressWarnings(as.numeric(as.character(Late_delivery_risk))),
            `Benefit ($)` = as.numeric(`Benefit per order`),
            `Scheduled days` = as.numeric(`Days for shipment (scheduled)`),
            `Product price ($)` = as.numeric(`Order Item Product Price`),
            `Item quantity` = as.numeric(`Order Item Quantity`),
            `Discount rate` = as.numeric(`Order Item Discount Rate`)) %>%
  filter(if_all(everything(), is.finite), `Late delivery (0/1)` %in% c(0, 1))
stopifnot(nrow(cor_data) > 2, all(vapply(cor_data, sd, numeric(1)) > 0))
cor_matrix <- cor(cor_data, method = "pearson")
cor_long <- as.data.frame(cor_matrix, check.names = FALSE) %>%
  mutate(variable = rownames(cor_matrix)) %>%
  pivot_longer(-variable, names_to = "other", values_to = "correlation") %>%
  mutate(variable = factor(variable, levels = rev(colnames(cor_matrix))),
         other = factor(other, levels = colnames(cor_matrix)))
cor_plot <- ggplot(cor_long, aes(x = other, y = variable, fill = correlation)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.2f", ifelse(abs(correlation) < 0.005, 0, correlation)),
                colour = abs(correlation) > 0.55), size = 4.2, show.legend = FALSE) +
  scale_colour_manual(values = c("FALSE" = "#263238", "TRUE" = "white")) +
  scale_fill_gradient2(low = "#B75F43", mid = "white", high = "#4C6EA8",
                       midpoint = 0, limits = c(-1, 1), name = "Pearson r") +
  coord_equal() +
  labs(title = "Correlations among selected numeric variables",
       subtitle = sprintf("Pearson correlations; %s complete item rows", format(nrow(cor_data), big.mark = ",")),
       x = NULL, y = NULL,
       caption = "Late delivery coded 0/1; categorical predictors are not shown. Correlation is not causation.") +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 35, hjust = 1),
        plot.title = element_text(face = "bold"), plot.caption = element_text(size = 9))

ggsave("eda_figures/late_rate_by_shipping_mode.png", late_plot,
       width = 11, height = 5.5, dpi = 300, bg = "white")
ggsave("eda_figures/late_rate_by_market.png", market_plot,
       width = 11, height = 5.5, dpi = 300, bg = "white")
ggsave("eda_figures/benefit_by_category.png", benefit_plot,
       width = 11, height = 6.5, dpi = 300, bg = "white")
ggsave("eda_figures/benefit_histogram.png", benefit_hist,
       width = 11, height = 6, dpi = 300, bg = "white")
ggsave("eda_figures/late_rate_by_scheduled_days.png", days_plot,
       width = 11, height = 5.5, dpi = 300, bg = "white")
ggsave("eda_figures/selected_correlations.png", cor_plot,
       width = 11, height = 7, dpi = 300, bg = "white")
# Compact, presentation-ready 4:3 versions. Keep the original plots unchanged.
# Text/label geometries specify their size separately from theme text.
compact_style <- function(p, label_size = 4.8) {
  for (i in seq_along(p$layers)) {
    if (inherits(p$layers[[i]]$geom, "GeomText") ||
        inherits(p$layers[[i]]$geom, "GeomLabel")) {
      p$layers[[i]]$aes_params$size <- label_size
    }
  }
  p + theme(text = element_text(size = 16),
            plot.title = element_text(size = 20, face = "bold"),
            plot.subtitle = element_text(size = 14),
            axis.title = element_text(size = 15),
            axis.text = element_text(size = 13),
            legend.text = element_text(size = 12),
            legend.title = element_text(size = 12),
            plot.caption = element_text(size = 8),
            plot.margin = margin(10, 10, 10, 10))
}
compact_late <- compact_style(late_plot, 4.4) +
  labs(title = "Late delivery by shipping mode",
       caption = "Cleaned data; canceled shipments excluded.\nCounts are item rows, not orders.")
compact_market <- compact_style(market_plot, 4.4) +
  labs(title = "Late delivery by market",
       caption = "Cleaned data; canceled shipments excluded.\nCounts are item rows, not orders.")
compact_benefit <- compact_style(benefit_plot) +
  labs(title = "Benefit per order by category",
       caption = sprintf("Item rows; boxes use all data. Zoom: −$200 to $250.\n%s of %s rows outside view. Points are overlapping boxplot outliers.",
                         format(n_outside, big.mark = ","), format(nrow(benefit_top), big.mark = ","))) +
  theme(axis.text.y = element_text(size = 12))
compact_hist <- compact_style(benefit_hist) +
  labs(title = "Benefit per order",
       subtitle = sprintf("Median: $%.2f  |  Losses: %.1f%%  |  Bins: $20", hist_median, hist_loss_pct))
compact_days <- compact_style(days_plot, 4.7) +
  labs(title = "Late delivery by scheduled days",
       caption = "Cleaned data; canceled shipments excluded.\nCounts are item rows, not orders.")
compact_cor <- compact_style(cor_plot, 4.8) +
  labs(title = "Correlations: selected variables",
       caption = "Late delivery coded 0/1; categorical predictors are not shown.\nCorrelation is not causation.") +
  theme(axis.text.x = element_text(size = 11, angle = 35, hjust = 1),
        axis.text.y = element_text(size = 11))

compact_plots <- list(late_rate_by_shipping_mode = compact_late,
                      late_rate_by_market = compact_market,
                      benefit_by_category = compact_benefit,
                      benefit_histogram = compact_hist,
                      late_rate_by_scheduled_days = compact_days,
                      selected_correlations = compact_cor)
for (plot_name in names(compact_plots)) {
  ggsave(file.path("eda_figures", paste0(plot_name, "_4x3.png")),
         compact_plots[[plot_name]], width = 8, height = 6, dpi = 300, bg = "white")
}

write.csv(late_summary, "eda_figures/late_rate_by_shipping_mode.csv", row.names = FALSE)
write.csv(market_summary, "eda_figures/late_rate_by_market.csv", row.names = FALSE)
write.csv(benefit_summary, "eda_figures/benefit_by_category.csv", row.names = FALSE)
write.csv(days_summary, "eda_figures/late_rate_by_scheduled_days.csv", row.names = FALSE)
write.csv(cor_matrix, "eda_figures/selected_correlations.csv", row.names = TRUE)
print(late_summary)
print(market_summary)
print(benefit_summary)
print(days_summary)
print(round(cor_matrix, 3))
cat(sprintf("Overall late: %.2f%%; rows used: %s\n", 100 * overall_late, format(nrow(late_rows), big.mark = ",")))
cat(sprintf("Profit zoom: %s of %s plotted-category rows outside view\n", format(n_outside, big.mark = ","), format(nrow(benefit_top), big.mark = ",")))
