library(tidyverse)
library(scales)

results_path <- "results_per_region.csv"
preds_path   <- "predictions.csv"

col_global <- "#7A7A7A"
col_local  <- "#E69A2C"
col_glon   <- "#2E86AB"

region_order <- c("Asia", "North America", "Europe", "Oceania", "Africa+SA")

results <- read_csv(results_path, show_col_types = FALSE)

preds <- read_csv(preds_path, show_col_types = FALSE) |>
  mutate(Region = factor(Region, levels = region_order))

rmse <- function(o, p) {
  sqrt(mean((o - p)^2, na.rm = TRUE))
}

overall_row <- tibble(
  Region      = "Overall",
  n           = nrow(preds),
  Global_RMSE = rmse(preds$y_log, preds$pred_global),
  Local_RMSE  = rmse(preds$y_log, preds$pred_local),
  GLoN_B_RMSE = rmse(preds$y_log, preds$pred_glon_B)
)

panel_a_df <- bind_rows(
  results |> select(Region, n, Global_RMSE, Local_RMSE, GLoN_B_RMSE),
  overall_row
) |>
  mutate(
    Region = factor(Region, levels = c(region_order, "Overall"))
  ) |>
  pivot_longer(
    c(Global_RMSE, Local_RMSE, GLoN_B_RMSE),
    names_to = "Model",
    values_to = "RMSE"
  ) |>
  mutate(
    Model = factor(
      Model,
      levels = c("Global_RMSE", "Local_RMSE", "GLoN_B_RMSE"),
      labels = c("Global RF", "Local RFs", "GLoN")
    )
  )

n_lab <- panel_a_df |>
  distinct(Region, n)

y_max_a <- max(panel_a_df$RMSE, na.rm = TRUE)
y_top_a <- y_max_a * 1.28

overall_shade <- data.frame(
  xmin = 5.5,
  xmax = 6.5,
  ymin = 0,
  ymax = y_top_a
)

overall_labels <- panel_a_df |>
  filter(Region == "Overall")




####################4a

text_size <- 14 / ggplot2::.pt

p_a <- ggplot(panel_a_df, aes(x = Region, y = RMSE, fill = Model)) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.75,
    colour = "black",
    linewidth = 0.25
  ) +
  geom_text(
    data = n_lab,
    aes(
      x = Region,
      y = y_max_a * 1.07,
      label = paste0("n=", n)
    ),
    inherit.aes = FALSE,
    colour = "black",
    family = "Arial",
    size = text_size
  ) +
 
  scale_fill_manual(
    values = c(
      "Global RF" = col_global,
      "Local RFs" = col_local,
      "GLoN"      = col_glon
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.02)),
    limits = c(0, y_top_a)
  ) +
  labs(
    
    y = "RMSE",
    x = NULL,
    fill = NULL
  ) +
  theme_classic(base_size = 14, base_family = "Arial") +
  theme(
    text = element_text(family = "Arial", size = 14, colour = "black"),
    plot.title = element_text(
      family = "Arial",
      size = 14,
      face = "bold",
      hjust = 0,
      colour = "black"
    ),
    axis.title = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    axis.text = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    legend.text = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    legend.position = c(0.02, 0.97),
    legend.justification = c(0, 1),
    legend.direction = "horizontal",
    legend.background = element_blank()
  )

p_a



## ============================================================================
## Figure 4b only: Variable importance
## 6 subplots: Global RF + 5 regional models
## Arial, 14 pt, black text
## ============================================================================

l## ============================================================================
## Figure 4b only: Variable importance
## Horizontal bar version
## 6 facets: Global RF + 5 regional models
## Arial, 14 pt, black text
## ============================================================================

library(tidyverse)
library(scales)

vi_path <- "variable_importance.csv"

region_order <- c("Asia", "North America", "Europe", "Oceania", "Africa+SA")
model_order  <- c("Global RF", region_order)

region_palette <- c(
  "Global RF"     = "#7A7A7A",
  "Asia"          = "#264653",
  "North America" = "#E76F51",
  "Europe"        = "#2A9D8F",
  "Oceania"       = "#E9C46A",
  "Africa+SA"     = "#8E44AD"
)

vi <- read_csv(vi_path, show_col_types = FALSE) |>
  rename(Variable = 1)

## ============================================================================
## Short variable names
## ============================================================================

rename_map <- c(
  "Mean annual temperature (°C)" = "MAT",
  "Mean annual precipitation (mm)" = "MAP",
  "Latitude" = "Lat",
  "Longitude" = "Lon",
  "Fertilizer rate kg N ha−1 year−1" = "N rate",
  "Soil pH" = "Soil pH",
  "SOC (%)" = "SOC",
  "Annual crop yield (fresh weight Mg ha−1 year−1)" = "Crop yield",
  "Fertilizer type" = "Fert. type",
  "Soil texture" = "Soil texture",
  "Köppen-Geiger climate classification" = "Köppen",
  "Water regime" = "Water regime",
  "Crop type" = "Crop type",
  "Nitrification inhibitor" = "N inhibitor"
)

## ============================================================================
## Prepare variable importance data
## ============================================================================

vi_clean <- vi |>
  mutate(
    Variable = ifelse(
      Variable %in% names(rename_map),
      rename_map[Variable],
      Variable
    )
  ) |>
  select(Variable, all_of(model_order)) |>
  mutate(across(-Variable, ~ replace_na(.x, 0))) |>
  mutate(across(-Variable, ~ .x / sum(.x) * 100))

top8_per_model <- vi_clean |>
  pivot_longer(
    cols = -Variable,
    names_to = "Model",
    values_to = "Importance"
  ) |>
  mutate(
    Model = factor(Model, levels = model_order)
  ) |>
  group_by(Model) |>
  slice_max(Importance, n = 8, with_ties = FALSE) |>
  arrange(Model, Importance) |>
  mutate(
    Variable_model = paste(Model, Variable, sep = "___")
  ) |>
  ungroup()

## This controls the within-facet order.
## Because the bars are horizontal, ascending factor levels put the largest bar at the top.
var_levels <- top8_per_model |>
  arrange(Model, Importance) |>
  pull(Variable_model)

top8_per_model <- top8_per_model |>
  mutate(
    Variable_model = factor(Variable_model, levels = var_levels)
  )

## ============================================================================
## Plot Panel (b): horizontal version
## ============================================================================

text_size <- 14 / ggplot2::.pt
Y_TOP_B <- max(top8_per_model$Importance, na.rm = TRUE) * 1.18

p_b <- ggplot(
  top8_per_model,
  aes(x = Importance, y = Variable_model, fill = Model)
) +
  geom_col(
    colour = "black",
    linewidth = 0.35,
    width = 0.75
  ) +
  geom_text(
    aes(label = sprintf("%.1f", Importance)),
    hjust = -0.15,
    size = text_size,
    family = "Arial",
    colour = "black"
  ) +
  facet_wrap(
    ~ Model,
    nrow = 2,
    scales = "free_y"
  ) +
  scale_fill_manual(
    values = region_palette,
    guide = "none"
  ) +
  scale_y_discrete(
    labels = function(x) sub("^.*___", "", x)
  ) +
  scale_x_continuous(
    limits = c(0, Y_TOP_B),
    breaks = pretty_breaks(n = 5),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "(b) Variable importance",
    x = "Importance (%)",
    y = NULL
  ) +
  theme_classic(
    base_size = 14,
    base_family = "Arial"
  ) +
  theme(
    text = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    plot.title = element_text(
      family = "Arial",
      size = 14,
      face = "bold",
      hjust = 0,
      colour = "black"
    ),
    strip.background = element_blank(),
    strip.text = element_text(
      family = "Arial",
      size = 14,
      face = "bold",
      colour = "black"
    ),
    axis.title.x = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    axis.text.x = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    axis.text.y = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    axis.line = element_line(colour = "black"),
    axis.ticks = element_line(colour = "black"),
    panel.spacing.x = unit(1.8, "lines"),
    panel.spacing.y = unit(2.0, "lines")
  )

p_b

ggsave(
  "Figure4b_variable_importance_horizontal.png",
  p_b,
  width = 13.5,
  height = 7.5,
  dpi = 300,
  units = "in"
)

ggsave(
  "Figure4b_variable_importance_horizontal.pdf",
  p_b,
  width = 13.5,
  height = 7.5,
  units = "in"
)


## ============================================================================
## Figure 4c only: GLoN predicted vs observed
## Requirements:
##   - Arial font
##   - Font size 14
##   - Black text
##   - Full black panel border
##   - 1:1 line: dashed
##   - Fitted line: solid
##   - R2 and RMSE text without box
## ============================================================================

library(tidyverse)

## ============================================================================
## Input
## ============================================================================

preds_path <- "predictions.csv"

region_order <- c("Asia", "North America", "Europe", "Oceania", "Africa+SA")

region_palette <- c(
  "Asia"          = "#264653",
  "North America" = "#E76F51",
  "Europe"        = "#2A9D8F",
  "Oceania"       = "#E9C46A",
  "Africa+SA"     = "#8E44AD"
)

## ============================================================================
## Read data
## ============================================================================

preds <- read_csv(preds_path, show_col_types = FALSE) |>
  mutate(
    Region = factor(Region, levels = region_order)
  )

## ============================================================================
## Functions
## ============================================================================

rmse <- function(o, p) {
  sqrt(mean((o - p)^2, na.rm = TRUE))
}

## ============================================================================
## Prepare labels and statistics
## ============================================================================

n_by_region <- preds |>
  count(Region)

preds_lab <- preds |>
  left_join(n_by_region, by = "Region") |>
  mutate(
    Region_label = factor(
      paste0(Region, " (n=", n, ")"),
      levels = paste0(
        region_order,
        " (n=",
        n_by_region$n[match(region_order, n_by_region$Region)],
        ")"
      )
    )
  )

r2_glon <- 1 -
  sum((preds$y_log - preds$pred_glon_B)^2, na.rm = TRUE) /
  sum((preds$y_log - mean(preds$y_log, na.rm = TRUE))^2, na.rm = TRUE)

rmse_glon <- rmse(preds$y_log, preds$pred_glon_B)

xy_min <- min(c(preds$y_log, preds$pred_glon_B), na.rm = TRUE) - 0.05
xy_max <- max(c(preds$y_log, preds$pred_glon_B), na.rm = TRUE) + 0.05

## ============================================================================
## Plot
## ============================================================================

p_c <- ggplot(
  preds_lab,
  aes(x = y_log, y = pred_glon_B, colour = Region_label)
) +
  ## 1:1 reference line: dashed
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "black",
    linewidth = 0.6
  ) +
  
  ## Points
  geom_point(
    size = 2.0,
    alpha = 0.70
  ) +
  
  ## Overall fitted line: solid
  geom_smooth(
    data = preds_lab,
    aes(x = y_log, y = pred_glon_B),
    method = "lm",
    se = FALSE,
    inherit.aes = FALSE,
    linetype = "solid",
    colour = "black",
    linewidth = 0.8
  ) +
  
  ## Region colours
  scale_colour_manual(
    values = setNames(
      region_palette[region_order],
      levels(preds_lab$Region_label)
    ),
    name = NULL
  ) +
  
  ## Keep x and y axes on the same scale
  coord_equal(
    xlim = c(xy_min, xy_max),
    ylim = c(xy_min, xy_max)
  ) +
  
  ## R2 and RMSE text without box
  annotate(
    "text",
    x = xy_max - 0.03,
    y = xy_min + 0.05,
    label = paste0(
      "italic(R)^2 == ", sprintf("%.3f", r2_glon),
      "*'; RMSE = '*", sprintf("%.3f", rmse_glon)
    ),
    parse = TRUE,
    hjust = 1,
    vjust = 0,
    colour = "black",
    size = 14 / ggplot2::.pt,
    family = "Arial"
  ) +
  
  labs(
    title = "(c) GLoN: predicted vs observed",
    x = expression(Observed ~ log[10](N[2]*O+1)),
    y = expression(Predicted ~ log[10](N[2]*O+1))
  ) +
  
  theme_classic(
    base_size = 14,
    base_family = "Arial"
  ) +
  theme(
    text = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    
    plot.title = element_text(
      family = "Arial",
      size = 14,
      face = "bold",
      hjust = 0,
      colour = "black"
    ),
    
    axis.title = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    
    axis.text = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    ),
    
    ## Full black border around the plotting panel
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.6
    ),
    
    ## Remove default axis lines to avoid double-thick left and bottom borders
    axis.line = element_blank(),
    
    axis.ticks = element_line(
      colour = "black",
      linewidth = 0.5
    ),
    
    legend.position = c(0.03, 0.97),
    legend.justification = c(0, 1),
    
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.4
    ),
    
    legend.key = element_rect(
      fill = "white",
      colour = NA
    ),
    
    legend.text = element_text(
      family = "Arial",
      size = 14,
      colour = "black"
    )
  )

p_c

## ============================================================================
## Save figure
## ============================================================================

ggsave(
  "Figure4c_GLoN_predicted_vs_observed.png",
  p_c,
  width = 6.5,
  height = 6.2,
  dpi = 300,
  units = "in"
)

ggsave(
  "Figure4c_GLoN_predicted_vs_observed.pdf",
  p_c,
  width = 6.5,
  height = 6.2,
  units = "in"
)