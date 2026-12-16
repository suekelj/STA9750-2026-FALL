# SQ5 (Akshan) figures for summary_report.qmd
# Reads only the small files in this folder; no downloads or model fitting.
# Set SQ5_DIR to wherever this folder sits in the report repo.
library(tidyverse)
library(sf)

SQ5_DIR <- "sq5_for_group_report"

or_df    <- read_csv(file.path(SQ5_DIR, "sq5_odds_ratios.csv"), show_col_types = FALSE)
samples  <- read_csv(file.path(SQ5_DIR, "sq5_sample_sizes.csv"), show_col_types = FALSE)
income_q <- read_csv(file.path(SQ5_DIR, "sq5_income_quintiles.csv"), show_col_types = FALSE)
road_sp  <- read_csv(file.path(SQ5_DIR, "sq5_road_speed.csv"), show_col_types = FALSE)
zip_cnt  <- read_csv(file.path(SQ5_DIR, "sq5_modzcta_counts.csv"),
                     col_types = cols(modzcta = col_character()))
modzcta  <- st_read(file.path(SQ5_DIR, "modzcta.gpkg"), quiet = TRUE)

n_model <- samples$n[samples$sample == "model sample"]

# Figure 1: odds ratios, neighborhood + road (logistic regression, model 3) ----
labels <- c(
  income_10k                = "Median income (+$10k)",
  density_10k               = "Population density (+10k / sq mi)",
  `road_classHighway/ramp`  = "Highway / ramp",
  `road_classBridge/tunnel` = "Bridge / tunnel",
  `speed_cat30+ mph`        = "Posted speed 30+ mph",
  lanes_cat2                = "2 travel lanes",
  `lanes_cat3-4`            = "3-4 travel lanes",
  `lanes_cat5+`             = "5+ travel lanes",
  truck_route               = "Truck route"
)

fig1_df <- or_df |>
  mutate(
    label   = factor(labels[term], levels = rev(labels)),
    group   = if_else(term %in% c("income_10k", "density_10k"), "Neighborhood", "Road"),
    outcome = if_else(model == "m3", "Severe or killed", "Killed")
  )

fig1 <- ggplot(fig1_df, aes(x = odds_ratio, y = label, colour = outcome)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high),
                  position = position_dodge(width = 0.6)) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  scale_x_log10(breaks = c(0.5, 1, 2, 5, 10, 20)) +
  scale_colour_manual(values = c("Severe or killed" = "#1F2A44", "Killed" = "#E07B3C")) +
  labs(
    title    = "Neighborhood and road characteristics vs. injury severity",
    subtitle = "Odds ratios with 95% CI, logistic regression",
    x = "Odds ratio (log scale; >1 = more likely severe)", y = NULL, colour = NULL,
    caption = paste0("n = ", scales::comma(n_model),
                     " injured/killed pedestrians & cyclists, NYC 2019-2025.\n",
                     "Reference: street, <=25 mph, 1 lane, not a truck route.")
  ) +
  theme_minimal() +
  theme(legend.position = "top", plot.caption = element_text(hjust = 0))
fig1

# Figure 2: severe/fatal share by neighborhood income quintile ----------------
fig2 <- income_q |>
  mutate(share = severe / n,
         se    = sqrt(share * (1 - share) / n)) |>
  ggplot(aes(x = factor(income_quintile), y = share)) +
  geom_col(fill = "#1F2A44") +
  geom_errorbar(aes(ymin = share - 1.96 * se, ymax = share + 1.96 * se), width = 0.2) +
  scale_x_discrete(labels = paste0("Q", 1:5, "\n", scales::dollar(income_q$median_income))) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Severe or fatal share by neighborhood income",
       x = "ZIP-area median income quintile (median shown)",
       y = "Severe or fatal share (95% CI)") +
  theme_minimal()
fig2

# Figure 3: severe/fatal share by road type and posted speed ------------------
fig3 <- road_sp |>
  mutate(share = severe / n,
         road_class = factor(road_class, levels = c("Street", "Highway/ramp", "Bridge/tunnel"))) |>
  ggplot(aes(x = road_class, y = share, fill = speed_cat)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = paste0("n=", scales::comma(n))),
            position = position_dodge(width = 0.9), vjust = -0.4, size = 3) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("<=25 mph" = "#2E9C8F", "30+ mph" = "#E07B3C")) +
  labs(title = "Severe or fatal share by road type and speed limit",
       x = "Road type", y = "Severe or fatal share", fill = "Posted speed") +
  theme_minimal()
fig3

# Figure 4: map of severe/fatal share by ZIP area (50+ cases) -----------------
fig4 <- modzcta |>
  left_join(zip_cnt, by = "modzcta") |>
  mutate(share = if_else(n >= 50, severe / n, NA_real_)) |>
  ggplot() +
  geom_sf(aes(fill = share), colour = "white", linewidth = 0.1) +
  scale_fill_viridis_c(labels = scales::percent, na.value = "grey90") +
  labs(title = "Severe or fatal share by ZIP area",
       fill = "Severe or fatal\n(ZIP areas with 50+ cases)") +
  theme_void()
fig4
