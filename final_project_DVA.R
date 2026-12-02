# ==============================================================================
# PART 1: SETUP, DATA CLEANING, IMPUTATION & VISUAL PREPROCESSING AUDIT
# ==============================================================================

# 1. Install & Load Required Packages ------------------------------------------
required_packages <- c(
  "tidyverse",  # Data wrangling & ggplot2
  "janitor",    # Clean column names
  "naniar",     # Missing data diagnostics & gg_miss_var()
  "patchwork",  # Multi-panel figure layout
  "scales"      # Clean axis formatting
)

installed <- rownames(installed.packages())
to_install <- setdiff(required_packages, installed)
if (length(to_install) > 0) {
  install.packages(to_install, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(naniar)
  library(patchwork)
  library(scales)
})

set.seed(42)

for (d in c("data", "figures", "output")) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

# 2. Load Dataset (Uses Local CSV Already in data/, Otherwise Downloads) -------
raw_path <- "C:/data/Electric_Vehicle_Population_Data.csv"
wa_url   <- "https://data.wa.gov/api/views/f6w7-q2d2/rows.csv?accessType=DOWNLOAD"

if (!file.exists(raw_path)) {
  message("Downloading Electric Vehicle Population Data from data.wa.gov...")
  options(timeout = 300)
  download.file(wa_url, destfile = raw_path, mode = "wb")
}

ev_raw <- read_csv(raw_path, show_col_types = FALSE) |>
  clean_names()

n_raw_rows <- nrow(ev_raw)
n_raw_cols <- ncol(ev_raw)
message(sprintf("Loaded raw dataset: %s rows x %d columns",
                format(n_raw_rows, big.mark = ","), n_raw_cols))

# 3. Audit True NAs & Sentinel Zeros (0 = Unresearched Electric Range) ---------
n_zero_range   <- sum(ev_raw$electric_range == 0, na.rm = TRUE)
pct_zero_range <- 100 * n_zero_range / n_raw_rows

# Prepare audit frame converting sentinel 0s in Electric Range to NA
audit_df <- ev_raw |>
  transmute(
    `Electric Range (0 -> NA)` = na_if(electric_range, 0),
    `Electric Utility`         = electric_utility,
    `Legislative District`     = legislative_district,
    `Vehicle Location (GPS)`   = vehicle_location,
    `County`                   = county,
    `Postal Code`              = postal_code,
    `Model Year`               = model_year
  )

# 4. Parse GPS Coordinates & Perform Hierarchical Median Imputation ------------
ev_parsed <- ev_raw |>
  mutate(
    coords    = str_match(vehicle_location, "POINT \\(([-0-9.]+) ([-0-9.]+)\\)"),
    longitude = as.numeric(coords[, 2]),
    latitude  = as.numeric(coords[, 3])
  ) |>
  select(-coords) |>
  filter(
    !is.na(model_year),
    !is.na(make),
    !is.na(electric_vehicle_type),
    model_year >= 2010 & model_year <= 2026
  )

# Impute sentinel 0s in Electric Range: Make + Model Year -> Make -> EV Type
ev_clean <- ev_parsed |>
  mutate(
    range_was_zero = (is.na(electric_range) | electric_range == 0),
    range_raw      = na_if(electric_range, 0),
    ev_type_short  = if_else(str_detect(electric_vehicle_type, "BEV"), "BEV", "PHEV")
  ) |>
  group_by(make, model_year) |>
  mutate(
    electric_range_imp = if_else(
      is.na(range_raw),
      median(range_raw, na.rm = TRUE),
      range_raw
    )
  ) |>
  ungroup() |>
  group_by(make) |>
  mutate(
    electric_range_imp = if_else(
      is.na(electric_range_imp),
      median(range_raw, na.rm = TRUE),
      electric_range_imp
    )
  ) |>
  ungroup() |>
  group_by(ev_type_short) |>
  mutate(
    electric_range_imp = if_else(
      is.na(electric_range_imp),
      median(range_raw, na.rm = TRUE),
      electric_range_imp
    )
  ) |>
  ungroup()

# 5. Engineer Derived Features & Save Clean Dataset ----------------------------
ref_year     <- 2026
top_makes    <- ev_clean |> count(make, sort = TRUE) |> slice_head(n = 12) |> pull(make)
top_counties <- ev_clean |> filter(!is.na(county)) |> count(county, sort = TRUE) |> slice_head(n = 15) |> pull(county)

ev_featured <- ev_clean |>
  add_count(county, name = "county_ev_count") |>
  group_by(make) |>
  mutate(
    range_vs_make_median = electric_range_imp - median(electric_range_imp, na.rm = TRUE)
  ) |>
  ungroup() |>
  mutate(
    county_ev_count = if_else(is.na(county), 0L, county_ev_count),
    vehicle_age     = pmax(0, ref_year - model_year),
    is_bev          = factor(ev_type_short, levels = c("BEV", "PHEV")),
    cafv_status     = case_when(
      str_detect(clean_alternative_fuel_vehicle_cafv_eligibility, "Clean Alternative Fuel Vehicle Eligible") ~ "Eligible",
      str_detect(clean_alternative_fuel_vehicle_cafv_eligibility, "Not eligible") ~ "Not_Eligible",
      TRUE ~ "Unknown"
    ),
    make_grouped    = factor(if_else(make %in% top_makes, make, "OTHER")),
    county_grouped  = factor(if_else(county %in% top_counties, county, "OTHER"))
  )

saveRDS(ev_featured, "data/ev_clean.rds")

# 6. Print Summary Metrics for Your LaTeX Report (Section 2) -------------------
bev_share      <- 100 * mean(ev_featured$is_bev == "BEV")
med_range_bev  <- median(ev_featured$electric_range_imp[ev_featured$is_bev == "BEV"], na.rm = TRUE)
med_range_phev <- median(ev_featured$electric_range_imp[ev_featured$is_bev == "PHEV"], na.rm = TRUE)
top_county_row <- ev_featured |> filter(!is.na(county)) |> count(county, sort = TRUE) |> slice(1)

metrics_lines <- c(
  "=== PART 1: PREPROCESSING & EDA METRICS FOR LATEX REPORT ===",
  sprintf("Raw Row Count: %s", format(n_raw_rows, big.mark = ",")),
  sprintf("Raw Column Count: %d", n_raw_cols),
  sprintf("Clean Row Count: %s", format(nrow(ev_featured), big.mark = ",")),
  sprintf("Zero-Range Records Imputed: %s (%.1f%%)", format(n_zero_range, big.mark = ","), pct_zero_range),
  sprintf("BEV Fleet Share: %.1f%% (PHEV: %.1f%%)", bev_share, 100 - bev_share),
  sprintf("Median Electric Range (BEV): %.0f miles", med_range_bev),
  sprintf("Median Electric Range (PHEV): %.0f miles", med_range_phev),
  sprintf("Top County: %s (%s EVs)", top_county_row$county, format(top_county_row$n, big.mark = ","))
)

writeLines(metrics_lines, "output/report_metrics.txt")
cat("\n", paste(metrics_lines, collapse = "\n"), "\n\n")

# 7. Visual Representation: Before vs. After Preprocessing Audit ---------------
p_miss <- gg_miss_var(audit_df, show_pct = TRUE) +
  labs(
    title    = "A. Missingness & Sentinel-Zero Audit",
    subtitle = "Percentage of unrecorded values prior to imputation",
    x        = NULL,
    y        = "Missing / Sentinel-Zero (%)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", color = "#1B263B"))

compare_range <- bind_rows(
  tibble(Stage = "1. Raw (With Sentinel 0s)", Range = ev_parsed$electric_range),
  tibble(Stage = "2. Cleaned & Imputed",      Range = ev_featured$electric_range_imp)
)

p_imp <- ggplot(compare_range, aes(x = Range, fill = Stage)) +
  geom_histogram(bins = 35, alpha = 0.85, color = "white", linewidth = 0.2) +
  facet_wrap(~Stage, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("#D55E00", "#0072B2")) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title    = "B. Electric Range Before vs. After Imputation",
    subtitle = "Removing the artificial 0-mile spike recovers true range distribution",
    x        = "Electric Range (miles)",
    y        = "Vehicle Count"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold", color = "#1B263B"),
    legend.position = "none",
    strip.text      = element_text(face = "bold")
  )

fig0 <- (p_miss + p_imp) + plot_layout(widths = c(1.05, 1))

# Display directly in RStudio Plots window AND save PDF for your LaTeX report
print(fig0)
ggsave("figures/fig0_preprocessing_audit.pdf", fig0, width = 9.5, height = 4.3)
message("Saved figures/fig0_preprocessing_audit.pdf and data/ev_clean.rds!")



# ==============================================================================
# PART 2: EXPLORATORY, TEMPORAL & SPATIAL VISUALIZATIONS (FIGURES 1 - 4)
# Pure Base R Graphics (Zero ggplot2 S7 Conflicts)
# ==============================================================================

if (!requireNamespace("maps", quietly = TRUE)) {
  install.packages("maps", repos = "https://cloud.r-project.org")
}
library(maps)

if (!file.exists("data/ev_clean.rds")) {
  stop("data/ev_clean.rds not found. Please run Part 1 first.")
}

ev <- readRDS("data/ev_clean.rds")

# Okabe-Ito colorblind-safe palette
col_bev       <- "#0072B2"
col_phev      <- "#D55E00"
col_bev_fill  <- rgb(0, 114/255, 178/255, alpha = 0.65)
col_phev_fill <- rgb(213/255, 94/255, 0, alpha = 0.65)

# Helper: displays plot in RStudio Plots pane AND exports vector PDF
save_and_show <- function(filename, width, height, plot_fn) {
  plot_fn()
  pdf(filename, width = width, height = height)
  on.exit(dev.off(), add = TRUE)
  plot_fn()
}

# ==============================================================================
# FIGURE 1: Multi-Panel EDA Distributions (Boxplots by Make + Range Histogram)
# ==============================================================================
draw_fig1 <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mfrow = c(1, 2), family = "sans", las = 1, bty = "n")
  
  # Panel A: Horizontal Boxplot of Electric Range by Top 10 Makes
  make_counts <- sort(table(ev$make), decreasing = TRUE)
  top10_names <- names(make_counts)[1:10]
  sub_df      <- ev[ev$make %in% top10_names, ]
  
  meds       <- tapply(sub_df$electric_range_imp, sub_df$make, median, na.rm = TRUE)
  ordered_mk <- names(sort(meds))
  sub_df$make_f <- factor(sub_df$make, levels = ordered_mk)
  
  bev_majority <- sapply(ordered_mk, function(m) {
    mean(sub_df$is_bev[sub_df$make == m] == "BEV") >= 0.5
  })
  box_cols <- ifelse(bev_majority, col_bev_fill, col_phev_fill)
  
  par(mar = c(4.5, 7.5, 3.8, 1.2))
  boxplot(
    electric_range_imp ~ make_f,
    data       = sub_df,
    horizontal = TRUE,
    col        = box_cols,
    border     = "#1B263B",
    outline    = FALSE,
    xlab       = "Electric Range (miles)",
    ylab       = "",
    main       = "A. Range by Top 10 Makes",
    cex.main   = 1.15,
    cex.axis   = 0.85
  )
  grid(nx = NULL, ny = NA, col = "#E2E8F0", lty = 3)
  legend("bottomright",
         legend = c("BEV-Dominant Make", "PHEV-Dominant Make"),
         fill   = c(col_bev_fill, col_phev_fill),
         bty    = "n", cex = 0.8)
  
  # Panel B: Overlaid Bimodal Range Distribution (BEV vs. PHEV)
  par(mar = c(4.5, 4.8, 3.8, 1.5))
  max_rng <- max(ev$electric_range_imp, na.rm = TRUE)
  brks    <- seq(0, ceiling(max_rng / 15) * 15, by = 15)
  
  h_bev  <- hist(ev$electric_range_imp[ev$is_bev == "BEV"],  breaks = brks, plot = FALSE)
  h_phev <- hist(ev$electric_range_imp[ev$is_bev == "PHEV"], breaks = brks, plot = FALSE)
  ymax   <- max(c(h_bev$counts, h_phev$counts)) * 1.15
  
  plot(h_bev, col = col_bev_fill, border = "white",
       ylim = c(0, ymax), xlim = c(0, max_rng),
       xlab = "Electric Range (miles)",
       ylab = "Vehicles (thousands)",
       yaxt = "n",
       main = "B. Bimodal Range Distribution",
       cex.main = 1.15)
  plot(h_phev, col = col_phev_fill, border = "white", add = TRUE)
  yticks <- pretty(c(0, ymax))
  axis(2, at = yticks, labels = paste0(round(yticks / 1000), "k"), cex.axis = 0.85)
  grid(nx = NA, ny = NULL, col = "#E2E8F0", lty = 3)
  legend("topright",
         legend = c("BEV (All-Electric)", "PHEV (Plug-in Hybrid)"),
         fill   = c(col_bev_fill, col_phev_fill),
         bty    = "n", cex = 0.85)
}

save_and_show("figures/fig1_eda_distributions.pdf", 9.5, 4.4, draw_fig1)

# ==============================================================================
# FIGURE 2: Annotated Feature Correlation Heatmap
# ==============================================================================
draw_fig2 <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(6.5, 9.5, 4.0, 5.5), family = "sans", las = 1)
  
  num_mat <- cbind(
    `Model Year`            = ev$model_year,
    `Vehicle Age`           = ev$vehicle_age,
    `Electric Range`        = ev$electric_range_imp,
    `County EV Volume`      = ev$county_ev_count,
    `Range vs. Make Median` = ev$range_vs_make_median
  )
  cor_mat <- cor(num_mat, use = "complete.obs", method = "pearson")
  n       <- ncol(cor_mat)
  
  # Flip rows so diagonal runs top-left to bottom-right
  mat_plot <- t(cor_mat[n:1, ])
  pal      <- colorRampPalette(c("#D55E00", "#F8FAFC", "#0072B2"))(100)
  
  image(1:n, 1:n, mat_plot, col = pal, zlim = c(-1, 1),
        axes = FALSE, xlab = "", ylab = "",
        main = "Pearson Correlation Matrix Across Vehicle Predictors",
        cex.main = 1.15)
  
  # Crisp white cell borders
  abline(h = seq(0.5, n + 0.5, by = 1), v = seq(0.5, n + 0.5, by = 1),
         col = "white", lwd = 2.5)
  
  # Print correlation values inside cells
  for (i in 1:n) {
    for (j in 1:n) {
      val     <- mat_plot[i, j]
      txt_col <- if (abs(val) > 0.55) "white" else "#1B263B"
      text(i, j, labels = sprintf("%.2f", val), col = txt_col, font = 2, cex = 0.95)
    }
  }
  
  axis(2, at = 1:n, labels = rev(colnames(cor_mat)), tick = FALSE, cex.axis = 0.9)
  text(x = 1:n, y = 0.35, labels = colnames(cor_mat),
       srt = 28, adj = 1, xpd = TRUE, cex = 0.9, font = 2)
  
  # Right-side color scale bar
  usr <- par("usr")
  x_left  <- usr[2] + 0.25
  x_right <- usr[2] + 0.55
  y_seq   <- seq(usr[3], usr[4], length.out = 101)
  for (k in 1:100) {
    rect(x_left, y_seq[k], x_right, y_seq[k + 1], col = pal[k], border = NA, xpd = TRUE)
  }
  rect(x_left, usr[3], x_right, usr[4], border = "#94A3B8", xpd = TRUE)
  tick_vals <- c(-1, -0.5, 0, 0.5, 1)
  tick_y    <- usr[3] + (tick_vals + 1) / 2 * (usr[4] - usr[3])
  text(x_right + 0.12, tick_y, labels = sprintf("%.1f", tick_vals),
       adj = 0, xpd = TRUE, cex = 0.8)
  text((x_left + x_right) / 2, usr[4] + 0.28, labels = "Pearson r",
       font = 2, xpd = TRUE, cex = 0.85)
}

save_and_show("figures/fig2_correlation_heatmap.pdf", 8.0, 4.8, draw_fig2)

# ==============================================================================
# FIGURE 3: Temporal Adoption Trajectory (Annual & Cumulative Growth)
# ==============================================================================
draw_fig3 <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mfrow = c(1, 2), family = "sans", las = 1, bty = "n")
  
  sub_yr <- ev[ev$model_year >= 2011 & ev$model_year <= 2026, ]
  yrs    <- sort(unique(sub_yr$model_year))
  bev_ct <- sapply(yrs, function(y) sum(sub_yr$model_year == y & sub_yr$is_bev == "BEV"))
  phe_ct <- sapply(yrs, function(y) sum(sub_yr$model_year == y & sub_yr$is_bev == "PHEV"))
  
  # Panel A: Stacked Annual Bar Chart
  par(mar = c(4.5, 4.8, 3.8, 1.2))
  mat_yr <- rbind(BEV = bev_ct, PHEV = phe_ct)
  ymax_a <- max(colSums(mat_yr)) * 1.15
  bp <- barplot(
    mat_yr,
    names.arg = yrs,
    col       = c(col_bev, col_phev),
    border    = "white",
    ylim      = c(0, ymax_a),
    yaxt      = "n",
    las       = 2,
    cex.names = 0.8,
    ylab      = "Annual Registrations (k)",
    main      = "A. Annual Registrations by Year",
    cex.main  = 1.15
  )
  yticks_a <- pretty(c(0, ymax_a))
  axis(2, at = yticks_a, labels = paste0(round(yticks_a / 1000), "k"), cex.axis = 0.85)
  legend("topleft", legend = c("BEV", "PHEV"),
         fill = c(col_bev, col_phev), bty = "n", cex = 0.85)
  
  # Panel B: Cumulative Fleet Growth Curves
  par(mar = c(4.5, 4.8, 3.8, 1.5))
  cum_bev <- cumsum(bev_ct)
  cum_phe <- cumsum(phe_ct)
  ymax_b  <- max(c(cum_bev, cum_phe)) * 1.12
  
  plot(yrs, cum_bev, type = "b", pch = 19, lwd = 2.4, col = col_bev,
       ylim = c(0, ymax_b), yaxt = "n",
       xlab = "Model Year", ylab = "Cumulative Fleet (k)",
       main = "B. Cumulative Fleet Trajectory", cex.main = 1.15)
  lines(yrs, cum_phe, type = "b", pch = 17, lwd = 2.4, col = col_phev)
  yticks_b <- pretty(c(0, ymax_b))
  axis(2, at = yticks_b, labels = paste0(round(yticks_b / 1000), "k"), cex.axis = 0.85)
  grid(nx = NA, ny = NULL, col = "#E2E8F0", lty = 3)
  legend("topleft", legend = c("Cumulative BEV", "Cumulative PHEV"),
         col = c(col_bev, col_phev), pch = c(19, 17), lwd = 2.4, bty = "n", cex = 0.85)
}

save_and_show("figures/fig3_temporal_adoption.pdf", 9.5, 4.3, draw_fig3)

# ==============================================================================
# FIGURE 4: Spatial Choropleth Map of Washington State County EV Density
# ==============================================================================
draw_fig4 <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mar = c(2.0, 1.5, 3.8, 1.5), family = "sans")
  
  wa_ev         <- ev[ev$state == "WA" & !is.na(ev$county), ]
  county_counts <- table(toupper(trimws(wa_ev$county)))
  
  map_obj     <- map("county", "washington", plot = FALSE, fill = TRUE)
  poly_names  <- toupper(trimws(sub(":.*$", "", sub("^washington,", "", map_obj$names))))
  poly_counts <- as.numeric(county_counts[poly_names])
  
  # Log10 color bins
  pal_map  <- hcl.colors(100, "YlGnBu", rev = TRUE)
  log_vals <- log10(pmax(poly_counts, 1))
  rng_log  <- range(log_vals, na.rm = TRUE)
  idx      <- round((log_vals - rng_log[1]) / diff(rng_log) * 99) + 1
  poly_col <- ifelse(is.na(idx), "#E5E7EB", pal_map[idx])
  
  map("county", "washington", fill = TRUE, col = poly_col, border = "white", lwd = 0.7)
  title(
    main     = "Spatial Distribution of Registered EVs Across Washington Counties",
    sub      = "Puget Sound corridor (King, Snohomish, Pierce) dominates statewide EV registrations",
    cex.main = 1.15,
    cex.sub  = 0.9
  )
  
  legend_vals <- c(10, 100, 1000, 10000, 100000)
  legend_idx  <- pmin(100, pmax(1, round((log10(legend_vals) - rng_log[1]) / diff(rng_log) * 99) + 1))
  legend(
    "bottomleft",
    title  = "Registered EVs",
    legend = c("10", "100", "1,000", "10,000", "100,000+"),
    fill   = pal_map[legend_idx],
    border = "#94A3B8",
    bty    = "n",
    cex    = 0.85
  )
}

save_and_show("figures/fig4_spatial_map.pdf", 8.8, 4.6, draw_fig4)
message("Part 2 complete! All 4 charts displayed and saved in figures/ directory.")




# ==============================================================================
# PART 3: MACHINE LEARNING (RANDOM FOREST) & SHAP EXPLAINABILITY (FIGURES 5 - 6)
# Pure Base R Graphics (Zero ggplot2 S7 Conflicts)
# ==============================================================================

for (pkg in c("ranger", "kernelshap")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

suppressPackageStartupMessages({
  library(ranger)
  library(kernelshap)
})

set.seed(42)

if (!file.exists("data/ev_clean.rds")) {
  stop("data/ev_clean.rds not found. Please run Part 1 first.")
}

ev <- readRDS("data/ev_clean.rds")

# Helper: displays plot in RStudio Plots pane AND exports vector PDF
save_and_show <- function(filename, width, height, plot_fn) {
  plot_fn()
  pdf(filename, width = width, height = height)
  on.exit(dev.off(), add = TRUE)
  plot_fn()
}

# ==============================================================================
# 1. STRATIFIED SAMPLING, TRAIN/TEST SPLIT & Z-SCORE NORMALIZATION
# ==============================================================================
feature_cols <- c(
  "model_year",
  "vehicle_age",
  "electric_range_imp",
  "county_ev_count",
  "range_vs_make_median",
  "make_grouped",
  "county_grouped"
)

model_df <- ev[, c("is_bev", feature_cols)]
model_df <- model_df[complete.cases(model_df), ]

# Stratified sample (up to 20,000 per class = 40,000 rows) for fast training
bev_idx  <- which(model_df$is_bev == "BEV")
phev_idx <- which(model_df$is_bev == "PHEV")
sub_idx  <- c(
  sample(bev_idx,  min(length(bev_idx),  20000)),
  sample(phev_idx, min(length(phev_idx), 20000))
)
sub_df <- model_df[sub_idx, ]

# 80/20 Stratified Train/Test Split
tr_bev     <- sample(which(sub_df$is_bev == "BEV"),  floor(0.8 * sum(sub_df$is_bev == "BEV")))
tr_phev    <- sample(which(sub_df$is_bev == "PHEV"), floor(0.8 * sum(sub_df$is_bev == "PHEV")))
train_idx  <- c(tr_bev, tr_phev)
train_data <- sub_df[train_idx, ]
test_data  <- sub_df[-train_idx, ]

# Fit Z-score standardization on training set only (prevents data leakage)
num_cols <- c("model_year", "vehicle_age", "electric_range_imp",
              "county_ev_count", "range_vs_make_median")
num_means <- sapply(train_data[, num_cols], mean)
num_sds   <- sapply(train_data[, num_cols], sd)
num_sds[num_sds == 0] <- 1

for (col in num_cols) {
  train_data[[col]] <- (train_data[[col]] - num_means[col]) / num_sds[col]
  test_data[[col]]  <- (test_data[[col]]  - num_means[col]) / num_sds[col]
}

# ==============================================================================
# 2. FIT RANDOM FOREST CLASSIFIER & EVALUATE ON HELD-OUT TEST SET
# ==============================================================================
message("Training Random Forest classifier (ranger)...")
rf_fit <- ranger(
  formula       = is_bev ~ .,
  data          = train_data,
  num.trees     = 200,
  mtry          = 3,
  min.node.size = 10,
  probability   = TRUE,
  num.threads   = 4,
  seed          = 42
)

prob_mat   <- predict(rf_fit, data = test_data)$predictions
prob_bev   <- prob_mat[, "BEV"]
pred_class <- factor(ifelse(prob_bev >= 0.5, "BEV", "PHEV"), levels = c("BEV", "PHEV"))
truth      <- test_data$is_bev

# ROC Curve & ROC-AUC
ord         <- order(prob_bev, decreasing = TRUE)
y_ord       <- (truth[ord] == "BEV")
n_pos       <- sum(y_ord)
n_neg       <- sum(!y_ord)
tpr         <- c(0, cumsum(y_ord) / n_pos)
fpr         <- c(0, cumsum(!y_ord) / n_neg)
roc_auc_val <- sum(diff(fpr) * (head(tpr, -1) + tail(tpr, -1)) / 2)

# Confusion Matrix & F1 Metrics
cm        <- table(Predicted = pred_class, Actual = truth)
acc_val   <- sum(diag(cm)) / sum(cm)
prec_bev  <- cm["BEV", "BEV"] / sum(cm["BEV", ])
rec_bev   <- cm["BEV", "BEV"] / sum(cm[, "BEV"])
f1_bev    <- 2 * prec_bev * rec_bev / (prec_bev + rec_bev)
prec_phev <- cm["PHEV", "PHEV"] / sum(cm["PHEV", ])
rec_phev  <- cm["PHEV", "PHEV"] / sum(cm[, "PHEV"])
f1_phev   <- 2 * prec_phev * rec_phev / (prec_phev + rec_phev)
macro_f1  <- (f1_bev + f1_phev) / 2

# ==============================================================================
# FIGURE 5: ROC Curve + Row-Normalized Confusion Matrix Heatmap
# ==============================================================================
draw_fig5 <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mfrow = c(1, 2), family = "sans", las = 1)
  
  # Panel A: ROC Curve
  par(mar = c(4.5, 4.8, 3.8, 1.5), bty = "l")
  plot(fpr, tpr, type = "l", lwd = 2.6, col = "#0072B2",
       xlim = c(0, 1), ylim = c(0, 1),
       xlab = "1 - Specificity (False Positive Rate)",
       ylab = "Sensitivity (True Positive Rate)",
       main = "A. Receiver Operating Characteristic (ROC)",
       cex.main = 1.12)
  abline(0, 1, lty = 2, col = "#94A3B8", lwd = 1.5)
  polygon(c(fpr, 1, 0), c(tpr, 0, 0),
          col = rgb(0, 114/255, 178/255, alpha = 0.12), border = NA)
  legend("bottomright",
         legend = c(
           sprintf("Test ROC-AUC = %.3f", roc_auc_val),
           sprintf("Test Accuracy = %.1f%%", 100 * acc_val),
           sprintf("Macro F1-Score = %.3f", macro_f1)
         ),
         bty = "n", text.font = 2, text.col = "#1B263B", cex = 0.9)
  
  # Panel B: Confusion Matrix Heatmap (Column-Normalized by Observed Class)
  par(mar = c(4.5, 5.5, 3.8, 2.0), bty = "n")
  col_totals <- colSums(cm)
  pct_mat    <- sweep(cm, 2, col_totals, "/") * 100
  
  # Arrange so rows are Predicted (PHEV bottom, BEV top) and cols are Actual (BEV left, PHEV right)
  z_mat   <- t(pct_mat[c("PHEV", "BEV"), c("BEV", "PHEV")])
  cnt_mat <- t(cm[c("PHEV", "BEV"), c("BEV", "PHEV")])
  pal_cm  <- colorRampPalette(c("#F1F5F9", "#60A5FA", "#0072B2"))(100)
  
  image(1:2, 1:2, z_mat, col = pal_cm, zlim = c(0, 100),
        axes = FALSE,
        xlab = "Observed Powertrain Class",
        ylab = "Predicted Powertrain Class",
        main = "B. Confusion Matrix (Test Set)",
        cex.main = 1.12)
  abline(h = 1.5, v = 1.5, col = "white", lwd = 3)
  
  for (i in 1:2) {
    for (j in 1:2) {
      pct_val <- z_mat[i, j]
      cnt_val <- cnt_mat[i, j]
      txt_col <- if (pct_val > 50) "white" else "#1B263B"
      text(i, j,
           labels = sprintf("%s\n(%.1f%%)", format(cnt_val, big.mark = ","), pct_val),
           col = txt_col, font = 2, cex = 1.0)
    }
  }
  axis(1, at = 1:2, labels = c("BEV", "PHEV"), tick = FALSE, font = 2)
  axis(2, at = 1:2, labels = c("PHEV", "BEV"), tick = FALSE, font = 2)
}

save_and_show("figures/fig5_ml_evaluation.pdf", 9.2, 4.3, draw_fig5)

# ==============================================================================
# 3. COMPUTE PERMUTATION SHAP VALUES & EXPORT FIGURE 6
# ==============================================================================
message("Computing exact Permutation SHAP values (kernelshap::permshap)...")
X_explain <- test_data[sample(nrow(test_data), 200), feature_cols]
X_bg      <- train_data[sample(nrow(train_data), 60), feature_cols]

pred_fun_bev <- function(m, X) {
  predict(m, data = X)$predictions[, "BEV"]
}

ps <- permshap(
  object   = rf_fit,
  X        = X_explain,
  bg_X     = X_bg,
  pred_fun = pred_fun_bev,
  verbose  = FALSE
)

shap_mat <- ps$S
if (is.list(shap_mat)) shap_mat <- shap_mat[[1]]

# Clean human-readable labels for features
nice_names <- c(
  model_year           = "Model Year",
  vehicle_age          = "Vehicle Age",
  electric_range_imp   = "Electric Range",
  county_ev_count      = "County EV Volume",
  range_vs_make_median = "Range vs. Make Median",
  make_grouped         = "Manufacturer (Make)",
  county_grouped       = "County"
)
colnames(shap_mat) <- nice_names[colnames(shap_mat)]

draw_fig6 <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  par(mfrow = c(1, 2), family = "sans", las = 1)
  
  mean_abs <- colMeans(abs(shap_mat))
  ord_f    <- order(mean_abs, decreasing = FALSE) # ascending so top feature is at top
  sorted_m <- mean_abs[ord_f]
  p        <- length(sorted_m)
  
  # Panel A: Global Mean |SHAP| Importance Bar Chart
  par(mar = c(4.5, 10.5, 3.8, 1.2), bty = "n")
  bp <- barplot(
    sorted_m,
    horiz     = TRUE,
    col       = "#0072B2",
    border    = "white",
    xlim      = c(0, max(sorted_m) * 1.22),
    xlab      = "Mean |SHAP value| (Impact on P(BEV))",
    main      = "A. Global SHAP Feature Importance",
    cex.main  = 1.12,
    cex.names = 0.88
  )
  text(sorted_m + max(sorted_m) * 0.03, bp,
       labels = sprintf("%.3f", sorted_m),
       adj = 0, font = 2, cex = 0.82, col = "#1B263B")
  
  # Panel B: SHAP Attribution Strip / Beeswarm Plot Colored by Feature Value
  par(mar = c(4.5, 2.0, 3.8, 1.5), bty = "l")
  x_lim <- range(shap_mat) * 1.08
  plot(NA, xlim = x_lim, ylim = c(0.5, p + 0.5),
       yaxt = "n",
       xlab = "SHAP value (Impact on P(BEV))",
       ylab = "",
       main = "B. SHAP Feature Attribution Distribution",
       cex.main = 1.12)
  abline(v = 0, lty = 2, col = "#64748B", lwd = 1.3)
  abline(h = 1:p, col = "#F1F5F9", lwd = 1)
  
  pal_pts <- colorRampPalette(c("#D55E00", "#94A3B8", "#0072B2"))(100)
  
  for (idx_pos in seq_along(ord_f)) {
    col_idx  <- ord_f[idx_pos]
    raw_col  <- X_explain[[feature_cols[col_idx]]]
    num_val  <- as.numeric(raw_col)
    rng_v    <- range(num_val, na.rm = TRUE)
    scaled_v <- if (diff(rng_v) == 0) rep(50, length(num_val)) else
      round((num_val - rng_v[1]) / diff(rng_v) * 99) + 1
    pt_cols  <- adjustcolor(pal_pts[scaled_v], alpha.f = 0.72)
    
    y_jitter <- idx_pos + runif(nrow(shap_mat), -0.22, 0.22)
    points(shap_mat[, col_idx], y_jitter, pch = 16, cex = 0.75, col = pt_cols)
  }
  
  legend("bottomright",
         legend = c("Low Feature Value", "Mid Feature Value", "High Feature Value"),
         pch    = 16,
         col    = c("#D55E00", "#94A3B8", "#0072B2"),
         bty    = "n", cex = 0.8)
}

save_and_show("figures/fig6_shap_importance.pdf", 9.6, 4.4, draw_fig6)

# ==============================================================================
# 4. APPEND ML & SHAP METRICS TO output/report_metrics.txt
# ==============================================================================
ml_lines <- c(
  "",
  "=== PART 3: MACHINE LEARNING & SHAP METRICS FOR LATEX REPORT ===",
  sprintf("Train / Test Sample Size: %s / %s",
          format(nrow(train_data), big.mark = ","),
          format(nrow(test_data), big.mark = ",")),
  sprintf("Test Set ROC-AUC: %.3f", roc_auc_val),
  sprintf("Test Set Accuracy: %.1f%%", 100 * acc_val),
  sprintf("Test Set Macro F1-Score: %.3f", macro_f1)
)

cat(paste(ml_lines, collapse = "\n"), file = "output/report_metrics.txt", append = TRUE)
cat("\n", paste(ml_lines, collapse = "\n"), "\n\n")
message("Part 3 complete! Saved Figures 5 & 6 and updated output/report_metrics.txt.")



# ==============================================================================
# PART 4: INTERACTIVE R SHINY + PLOTLY + CROSSTALK DASHBOARD (app.R)
# Features: Real-time cross-filtering, lasso brushing & multi-view linking
# ==============================================================================

for (pkg in c("shiny", "bslib", "plotly", "crosstalk")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(plotly)
  library(crosstalk)
})

set.seed(42)

if (!file.exists("data/ev_clean.rds")) {
  stop("data/ev_clean.rds not found. Please run Part 1 first.")
}

ev <- readRDS("data/ev_clean.rds")

# 1. Prepare Stratified 6,000-Row Washington State Sample for Fast Browser Sync -
wa_valid <- ev[
  ev$state == "WA" &
    !is.na(ev$longitude) & !is.na(ev$latitude) &
    ev$longitude >= -125 & ev$longitude <= -116.5 &
    ev$latitude  >= 45.4 & ev$latitude  <= 49.1,
]

bev_rows  <- which(wa_valid$is_bev == "BEV")
phev_rows <- which(wa_valid$is_bev == "PHEV")

sample_idx <- c(
  sample(bev_rows,  min(length(bev_rows),  3000)),
  sample(phev_rows, min(length(phev_rows), 3000))
)

ev_sample <- wa_valid[sample_idx, ]

# Slight horizontal jitter on model_year prevents overlapping points in scatter view
ev_sample$year_jitter <- ev_sample$model_year + runif(nrow(ev_sample), -0.32, 0.32)

ev_sample$tooltip_text <- sprintf(
  "<b>%d %s %s</b><br>Powertrain: %s<br>Electric Range: %d mi<br>vs. Make Median: %+d mi<br>County: %s<br>CAFV: %s",
  ev_sample$model_year,
  ev_sample$make,
  ev_sample$model,
  ev_sample$is_bev,
  round(ev_sample$electric_range_imp),
  round(ev_sample$range_vs_make_median),
  ev_sample$county,
  ev_sample$cafv_status
)

saveRDS(ev_sample, "data/ev_dashboard_sample.rds")

# Wrap in crosstalk::SharedData for client-side brushing & linking across charts
sd <- SharedData$new(ev_sample)

# ==============================================================================
# 2. DEFINE DASHBOARD UI (Bootstrap 5 Layout via bslib)
# ==============================================================================
ui <- page_sidebar(
  title = "Electric Vehicle (EV) Population & Range Explorer",
  theme = bs_theme(
    version    = 5,
    bootswatch = "flatly",
    primary    = "#0072B2",
    secondary  = "#D55E00"
  ),
  sidebar = sidebar(
    width = 300,
    h5("Interactive Cross-Filters", class = "fw-bold"),
    p("Filter via controls below or drag a lasso on Charts 1 or 2 to brush and link all views.",
      class = "text-muted small"),
    filter_checkbox(
      id         = "filter_type",
      label      = "Powertrain Type",
      sharedData = sd,
      group      = ~is_bev,
      inline     = TRUE
    ),
    filter_checkbox(
      id         = "filter_cafv",
      label      = "CAFV Tax Eligibility",
      sharedData = sd,
      group      = ~cafv_status,
      inline     = FALSE
    ),
    filter_select(
      id         = "filter_make",
      label      = "Manufacturer (Make)",
      sharedData = sd,
      group      = ~make_grouped
    ),
    filter_select(
      id         = "filter_county",
      label      = "Washington County",
      sharedData = sd,
      group      = ~county_grouped
    ),
    filter_slider(
      id         = "filter_year",
      label      = "Model Year",
      sharedData = sd,
      column     = ~model_year,
      step       = 1,
      sep        = ""
    ),
    filter_slider(
      id         = "filter_range",
      label      = "Electric Range (miles)",
      sharedData = sd,
      column     = ~electric_range_imp,
      step       = 10
    ),
    hr(),
    p("Tip: Double-click inside any Plotly chart to reset lasso/box selection.",
      class = "small text-secondary")
  ),
  
  layout_columns(
    col_widths = c(6, 6),
    card(
      card_header("1. Model Year vs. Electric Range (Lasso-Selectable)"),
      plotlyOutput("scatter_year_range", height = "340px")
    ),
    card(
      card_header("2. Spatial Registration Map (Washington State)"),
      plotlyOutput("spatial_ev_map", height = "340px")
    )
  ),
  layout_columns(
    col_widths = c(6, 6),
    card(
      card_header("3. Adoption Trajectory by Model Year"),
      plotlyOutput("temporal_bar", height = "310px")
    ),
    card(
      card_header("4. Fleet Share by Top Manufacturers"),
      plotlyOutput("make_bar", height = "310px")
    )
  )
)

# ==============================================================================
# 3. DEFINE LINKED PLOTLY SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  pal <- c("BEV" = "#0072B2", "PHEV" = "#D55E00")
  
  # View 1: Model Year vs. Electric Range Scatter Plot
  output$scatter_year_range <- renderPlotly({
    plot_ly(
      data      = sd,
      x         = ~year_jitter,
      y         = ~electric_range_imp,
      color     = ~is_bev,
      colors    = pal,
      text      = ~tooltip_text,
      hoverinfo = "text",
      type      = "scatter",
      mode      = "markers",
      marker    = list(size = 6, opacity = 0.65)
    ) |>
      layout(
        xaxis    = list(title = "Model Year", dtick = 2),
        yaxis    = list(title = "Electric Range (miles)"),
        dragmode = "lasso",
        legend   = list(orientation = "h", y = 1.12)
      ) |>
      highlight(on = "plotly_selected", off = "plotly_doubleclick", opacityDim = 0.15)
  })
  
  # View 2: Spatial Registration Map across Washington State
  output$spatial_ev_map <- renderPlotly({
    plot_ly(
      data      = sd,
      x         = ~longitude,
      y         = ~latitude,
      color     = ~is_bev,
      colors    = pal,
      text      = ~tooltip_text,
      hoverinfo = "text",
      type      = "scatter",
      mode      = "markers",
      marker    = list(size = 5, opacity = 0.55)
    ) |>
      layout(
        xaxis      = list(title = "Longitude"),
        yaxis      = list(title = "Latitude", scaleanchor = "x", scaleratio = 1.38),
        dragmode   = "lasso",
        showlegend = FALSE
      ) |>
      highlight(on = "plotly_selected", off = "plotly_doubleclick", opacityDim = 0.15)
  })
  
  # View 3: Temporal Model Year Stacked Histogram
  output$temporal_bar <- renderPlotly({
    plot_ly(
      data   = sd,
      x      = ~model_year,
      color  = ~is_bev,
      colors = pal,
      type   = "histogram"
    ) |>
      layout(
        barmode    = "stack",
        xaxis      = list(title = "Model Year"),
        yaxis      = list(title = "Selected Vehicles"),
        showlegend = FALSE
      ) |>
      highlight(on = "plotly_selected", off = "plotly_doubleclick", opacityDim = 0.2)
  })
  
  # View 4: Manufacturer Distribution Horizontal Bar Chart
  output$make_bar <- renderPlotly({
    plot_ly(
      data   = sd,
      y      = ~make_grouped,
      color  = ~is_bev,
      colors = pal,
      type   = "histogram"
    ) |>
      layout(
        barmode    = "stack",
        xaxis      = list(title = "Selected Vehicles"),
        yaxis      = list(title = "", categoryorder = "total ascending"),
        showlegend = FALSE
      ) |>
      highlight(on = "plotly_selected", off = "plotly_doubleclick", opacityDim = 0.2)
  })
}

# Launch the interactive dashboard
shinyApp(ui = ui, server = server)