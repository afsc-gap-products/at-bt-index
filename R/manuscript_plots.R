# Manuscript plots
# Colour palettes (scico) are set once near the top of the script.
# Browse palettes with scico::scico_palette_show().

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scico)
library(sf)
library(rnaturalearth)

# Set ggplot theme
# if (!requireNamespace("ggsidekick", quietly = TRUE)) {
#   devtools::install_github("seananderson/ggsidekick")
# }
library(ggsidekick)
theme_set(theme_sleek())

# Get land polygons for maps
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
sf_use_s2(FALSE)  # turn off spherical geometry

# Select years for plotting (to keep consistent across plots)
select_years <- c(2007, 2010, 2013, 2017, 2021, 2024)

# Set where to read data from
results_dir <- here("Results", "4F 281226")

# Set output directory (separate subfolder so viridis figures are not overwritten)
out_dir <- here("output", "figures", "4F")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# scico palettes to test; change these to compare options
pal_model <- "batlow"   # discrete: model comparisons (replaces inferno)
pal_compare <- "hawaii" # discrete: comparisons across model runs
pal_depth <- "devon"    # discrete: depth layers (replaces mako)
pal_density <- "batlow" # continuous: density maps (replaces viridis/inferno)
pal_resid <- "vik"      # diverging: residuals (replaces RColorBrewer PuOr)
dir_density <- 1       # -1 reverses the density palette (1 = palette's own order)

# Range of each discrete palette to sample (0-1). Trim pale ends so the lightest
# level stays visible on white; use begin = 0 and end = 1 for the full palette.
# tofino is light at both ends, so raise begin as well as lowering end.
begin_model <- 0
end_model <- 0.8
begin_compare <- 0
end_compare <- 0.8
end_depth <- 0.7        # devon ends in white

# Gear colours from the depth palette, shared by all gear plots: AT lightest
# (matches >16m in depth_plot), BT darkest (matches <0.5m)
gear_cols <- scico(3, palette = pal_depth, end = 0.6, direction = -1)
names(gear_cols) <- c("AT", "AVO", "BT")

# Conceptual model ------------------------------------------------------------
# Define background rectangle regions (right column shading)
# rect_data <- data.frame(
#   xmin = 0.58,
#   xmax = 1.00,
#   ymin = c(0, 10, 35, 70),
#   ymax = c(10, 35, 70, 95),
#   fill = c("#E3E1EE", "#D5E4EF", "#DCF2EE", "#F3FBF7")
# )

# # Define horizontal line segments (colored bars)
# segment_data <- data.frame(
#   x    = c(0.00, 0.00, 0.00, 0.00),
#   xend = c(1.00, 1.00, 1.00, 1.00),
#   y    = c(95, 70, 35, 10),
#   yend = c(95, 70, 35, 10),
#   col  = c("#CBEEDD", "#3CAEA3", "#3F82AA", "#473E73")
# )

# # Define text labels and positions
# text_data <- data.frame(
#   x = c(
#     0.56, 0.56, 0.56, 0.56,  # Left column (right-aligned)
#     0.60, 0.60, 0.60, 0.60   # Right column (left-aligned)
#   ),
#   y = c(
#     90, 65, 30, 5,
#     90, 65, 30, 5
#   ),
#   label = c(
#     "AT blind zone", 
#     "BT effective fishing height", 
#     "AVO classification limit", 
#     "AT dead zone",
#     "<16m from surface", 
#     "16m off bottom", 
#     "3m off bottom", 
#     "<0.5m off bottom"
#   ),
#   hjust = c(1, 1, 1, 1, 0, 0, 0, 0),
#   vjust = c(-4, -1, -1, -1, -4, -1, -1, -1)
# )

# # Build the plot
# model <- ggplot() +
#   # Shaded background blocks on the right
#   geom_rect(
#     data = rect_data,
#     aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill)
#   ) +
#   scale_fill_identity() +
#   # Colored horizontal reference lines
#   geom_segment(
#     data = segment_data,
#     aes(x = x, xend = xend, y = y, yend = yend, color = col),
#     linewidth = 2.5,
#     lineend = "square"
#   ) +
#   scale_color_identity() +
#   # Text annotations
#   geom_text(
#     data = text_data,
#     aes(x = x, y = y, label = label, hjust = hjust, vjust = vjust)
#   ) +
#   # Coordinate limits and clean white background theme
#   coord_cartesian(xlim = c(0, 1), ylim = c(0, 100), expand = FALSE) +
#   theme_void() 
# model

# Data availability in each depth layer in each year --------------------------
at <- data.frame(year = 2007:2025, 
                 gear = "AT",
                 l1 = rep(0, 19),
                 l2 = c(1, 1, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 0, 0, 1, 0, 1, 0),
                 l3 = c(1, 1, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 0, 0, 1, 0, 1, 0),
                 l4 = c(1, 1, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 0, 0, 1, 0, 1, 0))

bt <- data.frame(year = 2007:2025,
                 gear = "BT",
                 l1 = c(rep(1, 13), 0, rep(1, 5)),
                 l2 = c(rep(1, 13), 0, rep(1, 5)),
                 l3 = c(rep(1, 13), 0, rep(1, 5)),
                 l4 = c(rep(0, 19)))

avo <- data.frame(year = 2007:2025,
                  gear = "AVO",
                  l1 = rep(0, 19),
                  l2 = rep(0, 19),
                  l3 = c(0, 0, rep(1, 11), 0, rep(1, 5)),
                  l4 = c(0, 0, rep(1, 11), 0, rep(1, 5)))

dat_avail <- bind_rows(at, bt, avo) %>%
  pivot_longer(cols = c("l1", "l2", "l3", "l4"), 
               names_to = "depth_layer", values_to = "available") %>%
  mutate(depth_layer = factor(depth_layer, levels = c("l4", "l3", "l2", "l1"),
                              labels = c(">16m", "3-16m", "0.5-3m", "<0.5m")),
         gear = factor(gear, levels = c("BT", "AT", "AVO")),
         Available = factor(available, levels = c(0, 1), labels = c("No", "Yes")))

avail <- ggplot(dat_avail) +
  geom_tile(aes(x = year, y = gear, fill = Available), color = "gray") +
  facet_wrap(~ depth_layer, ncol = 1) +
  scale_fill_manual(values = c("transparent", "#2F62A0")) +
  theme(legend.position = "none") +
  xlab("") + ylab("") +
  theme_sleek()
avail

ggsave(avail, filename = here(out_dir, "survey_availability.png"), 
       width = 5.5, height = 5, units = "in", dpi = 300)

# cowplot::plot_grid(model, avail, ncol = 2)

# Sampling locations in selected years ----------------------------------------
dat_loc <- read.csv(here("data", "2025", "dat_all.csv")) %>%
  filter(Gear %in% c("AT2", "BT", "AVO2")) %>%
  mutate(Gear = factor(Gear, levels = c("AT2", "AVO2", "BT"), labels = c("AT", "AVO", "BT"))) 

survey_locations <- ggplot(data = world) +
  geom_sf() +
  geom_point(data = dat_loc %>% filter(Year %in% select_years), 
             aes(x = Lon, y = Lat, color = Gear), size = 0.5) +
  coord_sf(xlim = c(-179, -157), ylim = c(53.8, 63.5), expand = FALSE) +
  scale_color_manual(values = gear_cols) +
  theme(axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.position = "none") +
  labs(x = NULL, y = NULL) +
  facet_grid(Gear ~ Year)
survey_locations
  
ggsave(survey_locations, filename = here(out_dir, "survey_locations.png"),
       width = 9, height = 4, units = "in", dpi = 300)

# Spatial density -------------------------------------------------------------
labels = c("0.5", "0.5-3", "3-16", "16") # , "AT", "BT")  # select which to read in

# Load in and plot spatial density results
spatial_results <- function(interval) {
  den_map <- readRDS(here::here(
    results_dir,
    paste0("Densities", "_", interval, ".rds")
  )) %>%
    mutate(year = as.integer(year))

  plot <- ggplot(den_map) +
    geom_sf(aes(fill = value, color = value)) +
    scale_fill_scico(palette = pal_density, direction = dir_density, na.value = NA) +
    scale_color_scico(palette = pal_density, direction = dir_density, na.value = NA) +
    facet_wrap(~year) +
    labs(fill = "Density", color = "Density") +
    theme(axis.title = element_blank(),
          axis.text = element_blank(),
          axis.ticks = element_blank())
  
  return(list(df = den_map, plot = plot))
}

# Apply function to each layer
spatial_df <- lapply(labels, function(i) {
  df_out <- spatial_results(i) 
  return(df_out$df) 
})

names(spatial_df) <- labels

combined_df <- bind_rows(spatial_df, .id = "interval") %>%
  mutate(interval = factor(
    interval, 
    levels = c("16", "3-16", "0.5-3", "0.5"), 
    labels = c(">16m", "3-16m", "0.5-3m", "<0.5m")
  )) %>%
  filter(year %in% select_years)

# Single, faceted plot of density
ggplot(combined_df) +
  geom_sf(aes(fill = value, color = value)) +
  scale_fill_scico(palette = pal_density, direction = dir_density, na.value = NA) +
  scale_color_scico(palette = pal_density, direction = dir_density, na.value = NA) +
  facet_grid(interval ~ year) + 
  labs(fill = "log(Density)", color = "log(Density)") +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  )

ggsave(
  filename = here(out_dir, "combined_density.png"),
  width = 11, height = 5, units = "in", dpi = 300
)
 
# Comparison plots ------------------------------------------------------------
#' Name model colours from the model palette
#'
#' Gives each model the colour `scale_*_scico_d()` would assign it, so the
#' factor order (and therefore drawing order) can change without changing colours.
#'
#' @param models Character vector of model names, in colour order.
#' @param palette scico palette name.
#' @param begin,end Range of the palette to sample (0-1).
#' @return Named character vector of hex colours.
model_colors <- function(models, palette = pal_model,
                         begin = begin_model, end = end_model) {
  cols <- scico(length(models), palette = palette, begin = begin, end = end)
  names(cols) <- models
  cols
}

# Levels later in the factor are drawn on top, so "No AVO" comes before
# "Final Model"; colours and legend order follow model_cols_2 instead
model_cols_2 <- model_colors(c("Final Model", "No AVO"))
draw_order_2 <- c("No AVO", "Final Model")

# Biomass available by depth
index_depth_all <- bind_rows(
  bind_cols(
    read.csv(here("Results", "no AVO 12-22", "index_depth.csv")),
    Model = "No AVO"),
  bind_cols(
    read.csv(here("Results", "Correlations epsilon", "index_depth.csv")),
    Model = "Final Model")
) %>%
  mutate(Height = factor(Height, levels = c(">16m", "3-16m", "0.5-3m", "<0.5m")),
         Model = factor(Model, levels = draw_order_2))

ind_depth_compare <- ggplot(index_depth_all) +
  geom_ribbon(aes(x = Year, ymin = (Estimate - 2 * SD), ymax = (Estimate + 2 * SD), fill = Model), alpha = 0.3) +
  geom_line(aes(x = Year, y = Estimate, color = Model)) +
  scale_fill_manual(values = model_cols_2, breaks = names(model_cols_2)) +
  scale_color_manual(values = model_cols_2, breaks = names(model_cols_2)) +
  ylab("Biomass (Mt)") + xlab("") +
  facet_wrap(~ Height)
ind_depth_compare

ggsave(
  ind_depth_compare,
  filename = here(out_dir, "index_depth_compare.png"),
  width = 9, height = 5, units = "in", dpi = 300
)

# Biomass available to each gear type
gear_heights <- tribble( # Map heights to the gear that samples them
  ~Height,  ~Gear,
  "<0.5m",  "BT",
  "0.5-3m", "BT",
  "3-16m",  "BT",
  "0.5-3m", "AT",
  "3-16m",  "AT",
  ">16m",   "AT"
)

index_gear_all <- index_depth_all %>%
  mutate(Height = as.character(Height)) %>%
  inner_join(gear_heights, by = "Height", relationship = "many-to-many") %>%
  summarize(
    .by = c(Model, Year, Gear),
    Estimate = sum(Estimate),
    SD = sum(SD)
  )

ind_gear_compare <- ggplot(index_gear_all) +
  geom_ribbon(aes(x = Year, ymin = Estimate - 2 * SD, ymax = Estimate + 2 * SD, fill = Model), alpha = 0.3) +
  geom_line(aes(x = Year, y = Estimate, color = Model)) +
  # geom_point(aes(x = Year, y = Estimate, color = Model, shape = Model)) +
  scale_fill_manual(values = model_cols_2, breaks = names(model_cols_2)) +
  scale_color_manual(values = model_cols_2, breaks = names(model_cols_2)) +
  facet_wrap(~ Gear, ncol = 1) +
  ylab("Biomass (Mt)") + xlab("")
ind_gear_compare

ggsave(
  ind_gear_compare,
  filename = here(out_dir, "index_gear_compare.png"),
  width = 6, height = 5, units = "in", dpi = 300
)

# Total biomass by survey (compared to assessment index) ----------------------
index_gear <- bind_rows(
  read.csv(here("Results", "no AVO 12-22", "index_depth.csv")) %>%
    inner_join(gear_heights, by = "Height", relationship = "many-to-many") %>%
    mutate(Model = "No AVO"),
  read.csv(here("Results", "Correlations epsilon", "index_depth.csv")) %>%
    inner_join(gear_heights, by = "Height", relationship = "many-to-many") %>% 
    mutate(Model = "Final Model")
) %>%
  summarize(
    .by = c(Year, Gear, Model),
    Estimate = sum(Estimate),
    SD = sum(SD)
  ) %>%
  mutate(
    lwr = Estimate - 2 * SD,
    upr = Estimate + 2 * SD
  ) %>%
  select(Year, Gear, Model, Estimate, lwr, upr)

bt_index <- read.csv(here("data", "indices.csv")) %>% 
  filter(region == "EBS") %>%
  filter(year %in% min(index_gear$Year):max(index_gear$Year)) %>%
  mutate(
    Estimate = est / 1e9, 
    lwr = lwr / 1e9,
    upr = upr / 1e9
  ) %>%
  mutate(
    Year = year,
    Gear = "BT",
    Model = "Estimate / Index"
  ) %>%
  select(Year, Gear, Model, Estimate, lwr, upr)

at_index <- read.csv(here("data", "at_estimate.csv")) %>%
  filter(Year %in% min(index_gear$Year):max(index_gear$Year)) %>%
  mutate(
    lwr = Estimate - Estimate * Error,
    upr = Estimate + Estimate * Error,
    Gear = "AT",
    Model = "Estimate / Index"
  ) %>%
  select(Year, Gear, Model, Estimate, lwr, upr)

# Final Model and No AVO keep their model_cols_2 colours; Estimate / Index
# takes the midpoint of the model palette range so it differs from both
col_index <- scico(3, palette = pal_model, begin = begin_model, end = end_model)[2]
model_cols_3 <- c("Estimate / Index" = col_index, model_cols_2)

all_indices <- bind_rows(index_gear, bt_index, at_index) %>%
  mutate(lwr = pmax(0, lwr), # Clamp negative lower bounds to 0
         Model = factor(Model, levels = c("Estimate / Index", "No AVO", "Final Model"))) %>%
  ggplot() +
    geom_ribbon(aes(x = Year, y = Estimate, ymin = lwr, ymax = upr, fill = Model), alpha = 0.3) +
    geom_line(aes(x = Year, y = Estimate, color = Model), alpha = 0.6) +
    geom_point(aes(x = Year, y = Estimate, color = Model, shape = Model)) +
    scale_color_manual(values = model_cols_3, breaks = names(model_cols_3)) +
    scale_fill_manual(values = model_cols_3, breaks = names(model_cols_3)) +
    # Same breaks as colour so the two legends merge into one
    scale_shape_discrete(breaks = names(model_cols_3)) +
    ylab("Biomass (Mt)") + xlab("") +
    coord_cartesian(ylim = c(0, NA)) +
    facet_wrap(~ Gear, ncol = 1)
all_indices

ggsave(
  all_indices,
  filename = here(out_dir, "all_indices.png"),
  width = 7, height = 7, units = "in", dpi = 300
)

# Proportion by depth and biomass by gear (avail_both) ------------------------
# Version of avail_both from at_bt_ridge_correct.R for the model in results_dir,
# with biomass available to each gear in panel B instead of proportion

depth_plot <- read.csv(here(results_dir, "availability_depth.csv")) %>%
  mutate(Height = factor(Height, levels = c(">16m", "3-16m", "0.5-3m", "<0.5m"))) %>%
  ggplot() +
  geom_bar(aes(x = Year, y = Proportion, fill = Height),
           position = "fill", stat = "identity") +
  scale_fill_scico_d(palette = pal_depth, direction = -1, end = end_depth) +
  xlab("")

# SDs are summed across depth layers, as in index_gear_all above
index_gear_model <- read.csv(here(results_dir, "index_depth.csv")) %>%
  inner_join(gear_heights, by = "Height", relationship = "many-to-many") %>%
  summarize(
    .by = c(Year, Gear),
    Estimate = sum(Estimate),
    SD = sum(SD)
  ) %>%
  mutate(Gear = factor(Gear, levels = c("AT", "BT")))

# Mark years when each survey took place
at_years <- unique(dat_loc$Year[dat_loc$Gear == "AT"])
bt_years <- unique(dat_loc$Year[dat_loc$Gear == "BT"])
survey_yr_index <- index_gear_model %>%
  filter((Gear == "AT" & Year %in% at_years) |
           (Gear == "BT" & Year %in% bt_years))

biomass_gear_plot <- ggplot(index_gear_model) +
  geom_ribbon(aes(x = Year, ymin = Estimate - 2 * SD, ymax = Estimate + 2 * SD,
                  fill = Gear), alpha = 0.4) +
  geom_line(aes(x = Year, y = Estimate, color = Gear)) +
  geom_point(data = survey_yr_index,
             aes(x = Year, y = Estimate, color = Gear, shape = Gear)) +
  scale_color_manual(values = gear_cols) +
  scale_fill_manual(values = gear_cols) +
  coord_cartesian(ylim = c(0, NA)) +
  ylab("Biomass (Mt)") + xlab("")

avail_both <- cowplot::plot_grid(depth_plot, biomass_gear_plot,
                                 labels = c("A", "B"), ncol = 1, align = "v")
avail_both

ggsave(avail_both, filename = here(out_dir, "avail_both.png"),
       width = 150, height = 150, units = "mm", dpi = 300)

# Residuals -------------------------------------------------------------------
residuals <- readRDS(here(results_dir, "residuals.RDS")) %>%
  filter(Year %in% select_years) %>%
  mutate(Gear = factor(Gear, levels = c("AT3", "AT2", "AT1", "AVO3", "AVO2", "BT"))) 

ggplot(residuals) +
  geom_sf(aes(fill = Residual, color = Residual)) +
  # midpoint = 0 centres the diverging palette on zero residual
  scale_color_scico(palette = pal_resid, midpoint = 0) +
  scale_fill_scico(palette = pal_resid, midpoint = 0) +
  facet_wrap(~Year) +
  labs(
    fill = "Residual", 
    color = "Residual"
  ) +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  ) +
  facet_grid(Gear ~ Year)

ggsave(
  filename = here(out_dir, "residuals.png"),
  width = 8, height = 6, units = "in", dpi = 300
)

# Comparison plots across model runs ------------------------------------------
# Model runs to compare: results folder and plot label. Row order sets the
# colours, the legend order and the drawing order (later rows on top).
compare_runs <- tribble(
  ~folder,        ~Model,
  "no AVO 12-22", "no AVO",
  "3F 281226",    "3F",
  "4F 281226",    "4F"
)
compare_cols <- model_colors(compare_runs$Model, palette = pal_compare,
                             begin = begin_compare, end = end_compare)

# Read one results file from every comparison run and return a data frame of all runs
read_runs <- function(file_name, runs = compare_runs) {
  reader <- if (grepl("\\.RDS$", file_name)) readRDS else read.csv
  Map(\(folder, model) {
    reader(here("Results", folder, file_name)) %>% mutate(Model = model)
  }, runs$folder, runs$Model) %>%
    bind_rows() %>%
    mutate(Model = factor(Model, levels = runs$Model))
}

# Shared colour, fill and shape scales so the legends merge
compare_scales <- list(
  scale_color_manual(values = compare_cols, breaks = names(compare_cols)),
  scale_fill_manual(values = compare_cols, breaks = names(compare_cols)),
  scale_shape_discrete(breaks = names(compare_cols))
)

all_depth <- read_runs("index_depth.csv") %>%
  mutate(Height = factor(Height, levels = c(">16m", "3-16m", "0.5-3m", "<0.5m")))

all_depth_plot <- ggplot(all_depth) +
  geom_ribbon(aes(x = Year, ymin = (Estimate - 2 * SD), ymax = (Estimate + 2 * SD), fill = Model), alpha = 0.3) +
  geom_line(aes(x = Year, y = Estimate, color = Model)) +
  geom_point(aes(x = Year, y = Estimate, color = Model, shape = Model)) +
  compare_scales +
  ylab("Biomass (Mt)") + xlab("") +
  facet_wrap(~ Height)
all_depth_plot

ggsave(
  all_depth_plot,
  filename = here(out_dir, "all_depth.png"),
  width = 8, height = 5, units = "in", dpi = 300
)

# Proportion available by gear type
all_gear_compare <- read_runs("availability_gear.csv")

ggplot(all_gear_compare) +
  geom_ribbon(aes(x = Year, ymin = (Proportion - 2 * SD), ymax = (Proportion + 2 * SD), fill = Model), alpha = 0.3) +
  geom_line(aes(x = Year, y = Proportion, color = Model)) +
  geom_point(aes(x = Year, y = Proportion, color = Model, shape = Model)) +
  compare_scales +
  facet_wrap(~ Gear, ncol = 1) +
  xlab("")

ggsave(
  filename = here(out_dir, "all_gear_compare.png"),
  width = 5, height = 5, units = "in", dpi = 300
)

# Join to gear_heights so layers sampled by both gears count towards both
all_index_compare <- all_depth %>%
  mutate(Height = as.character(Height)) %>%
  inner_join(gear_heights, by = "Height", relationship = "many-to-many") %>%
  summarize(
    .by = c(Model, Year, Gear),
    Estimate = sum(Estimate),
    SD = sum(SD)
  )

ggplot(all_index_compare) +
  geom_ribbon(aes(x = Year, ymin = (Estimate - 2 * SD), ymax = (Estimate + 2 * SD), fill = Model), alpha = 0.3) +
  geom_line(aes(x = Year, y = Estimate, color = Model)) +
  geom_point(aes(x = Year, y = Estimate, color = Model, shape = Model)) +
  compare_scales +
  facet_wrap(~ Gear, ncol = 1) +
  xlab("") + ylab("Biomass (Mt)")

ggsave(
  filename = here(out_dir, "all_index_compare.png"),
  width = 5, height = 5, units = "in", dpi = 300
)

ggplot(all_gear_compare) +
  geom_line(aes(x = Year, y = SD, color = Model), alpha = 0.4) +
  geom_point(aes(x = Year, y = SD, color = Model)) +
  compare_scales[1] +
  facet_wrap(~ Gear, ncol = 1) +
  xlab("")

ggsave(
  filename = here(out_dir, "sd_compare.png"),
  width = 5, height = 5, units = "in", dpi = 300
)

# Plot residuals across models
# resid_compare <- read_runs("residuals.RDS") %>%
#   mutate(Gear = factor(Gear, levels = c("AT3", "AT2", "AT1", "AVO3", "AVO2", "BT"))) %>%
#   filter(Year %in% select_years)

# for (g in unique(resid_compare$Gear)) {
#   p <- ggplot(resid_compare %>% filter(Gear == g)) +
#     geom_sf(aes(fill = Residual, color = Residual)) +
#     scale_color_scico(palette = pal_resid, midpoint = 0) +
#     scale_fill_scico(palette = pal_resid, midpoint = 0) +
#     facet_grid(Model ~ Year) +
#     labs(
#       fill = "Residual",
#       color = "Residual"
#     ) +
#     theme(
#       axis.title = element_blank(),
#       axis.text = element_blank(),
#       axis.ticks = element_blank()
#     ) +
#     ggtitle(g)

#   ggsave(
#     filename = here(out_dir, paste0("residuals_", g, ".png")),
#     plot = p, width = 8, height = 6, units = "in", dpi = 300
#   )
# }

# # Compare cAIC across models
# cAIC <- read_runs("cAIC.csv")
