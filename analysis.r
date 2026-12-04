prices <- read.csv(
  "prices_clean.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = c("", "NA")
)

currency_cols <- c("price", "regular_price", "non_deal_price")
prices[currency_cols] <- lapply(
  prices[currency_cols],
  function(x) as.numeric(gsub("[$,]", "", x))
)

# Restore package-level baselines that were recorded as per-unit prices.
original_unit_count <- prices$unit_count
per_unit_baseline <- !is.na(prices$baseline_price) &
  !is.na(original_unit_count) & original_unit_count > 1 &
  (
    prices$baseline_price < 1 |
      (!is.na(prices$unit_price) &
         abs(prices$baseline_price - prices$unit_price) < 1e-8)
  ) &
  !(prices$pair_id %in% "baby_wipes")
prices$baseline_price[per_unit_baseline] <-
  prices$baseline_price[per_unit_baseline] * original_unit_count[per_unit_baseline]

# The wipes' baseline values were also recorded as per-wipe prices.
prices$baseline_price[
  prices$pair_id %in% "baby_wipes" & prices$asin %in% "B07H4V7M4C"
] <- 24.99
bad_huggies_baseline <- prices$pair_id %in% "baby_wipes" &
  prices$asin %in% "B0BL8RWHV2" &
  !is.na(prices$baseline_price) & prices$baseline_price < 1
prices$baseline_price[bad_huggies_baseline] <- prices$price[bad_huggies_baseline]

# Fill missing baselines from observed price; use regular price only if price is absent.
missing_baseline <- is.na(prices$baseline_price) | prices$baseline_price <= 0
fallback_price <- prices$price
missing_price <- is.na(fallback_price) | fallback_price <= 0
fallback_price[missing_price] <- prices$regular_price[missing_price]
prices$baseline_price[missing_baseline] <- fallback_price[missing_baseline]

# Compare package prices for all pairs except diapers and wipes, which use item counts.
paired_rows <- !is.na(prices$pair_id)
prices$unit_count[paired_rows & !(prices$pair_id %in% c("diaper_pail_refills", "baby_wipes"))] <- 1
prices$unit_count[prices$pair_id %in% "diaper_pail_refills"] <- 8
prices$unit_count[prices$pair_id %in% "baby_wipes" & prices$asin %in% "B07H4V7M4C"] <- 810
prices$unit_count[prices$pair_id %in% "baby_wipes" & prices$asin %in% "B0BL8RWHV2"] <- 960

library(fixest)
library(ggplot2)

setFixest_notes(FALSE)

output_dir <- "analysis_output"
dir.create(output_dir, showWarnings = FALSE)

# Matched-brand models require observations for both Amazon Basics and the twin.
pair_rows <- !is.na(prices$pair_id) & !is.na(prices$is_basics)
pair_roles <- split(prices$is_basics[pair_rows], prices$pair_id[pair_rows])
complete_pairs <- names(pair_roles)[
  vapply(pair_roles, function(roles) all(c(0, 1) %in% roles), logical(1))
]
all_pair_ids <- sort(unique(as.character(prices$pair_id[!is.na(prices$pair_id)])))
incomplete_pairs <- setdiff(all_pair_ids, complete_pairs)
if (!length(complete_pairs)) {
  stop("No pair IDs have both Amazon Basics and matched-twin observations.")
}
analysis_prices <- subset(prices, pair_id %in% complete_pairs)
analysis_dates <- as.Date(substr(prices$timestamp, 1, 10))
writeLines(
  c(
    "Analysis dataset summary",
    sprintf("Rows in cleaned input: %s", format(nrow(prices), big.mark = ",")),
    sprintf(
      "Observation period: %s through %s",
      min(analysis_dates, na.rm = TRUE),
      max(analysis_dates, na.rm = TRUE)
    ),
    sprintf("Pair IDs in cleaned input: %d", length(all_pair_ids)),
    sprintf("Complete matched pairs used in models: %d", length(complete_pairs)),
    sprintf(
      "Incomplete pair IDs excluded from matched models: %s",
      if (length(incomplete_pairs)) paste(incomplete_pairs, collapse = ", ") else "None"
    )
  ),
  file.path(output_dir, "analysis_run_summary.txt")
)

# The CSV has no category column; pair_id identifies each matched product pair.
# Use only rows with a valid positive baseline price and unit count.
baseline_rows <- subset(
  analysis_prices,
  !is.na(pair_id) &
    !is.na(unit_count) & unit_count > 0 &
    !is.na(baseline_price) & baseline_price > 0
)
baseline_rows$ln_unit_baseline <- log(
  baseline_rows$baseline_price / baseline_rows$unit_count
)

# 1. Collapse repeated observations to pair, item, and unit-count level.
df_item_base <- aggregate(
  ln_unit_baseline ~ pair_id + is_basics + unit_count,
  data = baseline_rows,
  FUN = median
)

# 2. Paired fixed-effects regression on unit-normalized log baseline price.
reg_baseline <- feols(ln_unit_baseline ~ is_basics | pair_id,
                      data = df_item_base,
                      cluster = ~pair_id)

# The CSV has timestamp but no time_bucket; use calendar day as the time bucket.
panel_rows <- baseline_rows
panel_rows$time_bucket <- factor(substr(panel_rows$timestamp, 1, 10))

# The strategic-interaction section expects a daily price panel with the same
# variable names used elsewhere in this script.
df <- subset(
  analysis_prices,
  !is.na(pair_id) &
    !is.na(is_basics) &
    !is.na(price) &
    price > 0
)
df$time_bucket <- factor(substr(df$timestamp, 1, 10))

# Panel sensitivity check with pair and day fixed effects.
reg_baseline_panel <- feols(ln_unit_baseline ~ is_basics | pair_id + time_bucket,
                            data = panel_rows,
                            cluster = ~pair_id)

regression_table <- etable(
  reg_baseline,
  reg_baseline_panel,
  headers = c("Item Median Baseline", "Panel w/ Pair and Day FE")
)
writeLines(
  capture.output(print(regression_table)),
  file.path(output_dir, "baseline_regression.txt")
)

# Convert log coefficient to exact percentage gap (Amazon Basics vs. 3P Twin)
pct_gap_est <- 100 * (exp(coef(reg_baseline)["is_basics"]) - 1)
cat("Average Baseline Price Gap (%):", round(pct_gap_est, 2), "%\n")

# 3. Paired dot plot (one dot per pair, converted to percent).
df_pair_gaps <- aggregate(
  ln_unit_baseline ~ pair_id + is_basics,
  data = df_item_base,
  FUN = median
)
df_pair_gaps <- reshape(
  df_pair_gaps,
  idvar = "pair_id",
  timevar = "is_basics",
  direction = "wide"
)
df_pair_gaps$pct_gap <- 100 * (
  exp(df_pair_gaps$ln_unit_baseline.1 - df_pair_gaps$ln_unit_baseline.0) - 1
)
df_pair_gaps <- df_pair_gaps[is.finite(df_pair_gaps$pct_gap), ]

pair_categories <- c(
  aa_batteries = "Electronics, computers & office",
  keyboard_mouse_combo = "Electronics, computers & office",
  led_strip = "Electronics, computers & office",
  markers = "Electronics, computers & office",
  staples = "Electronics, computers & office",
  tablet_stand = "Electronics, computers & office",
  paper_plates = "Grocery & Whole foods market",
  baby_wipes = "Toys, kids, baby, & STEM",
  diaper_pail_refills = "Toys, kids, baby, & STEM",
  play_climber = "Toys, kids, baby, & STEM",
  fabric_shaver = "Clothing, shoes, & jewellery",
  golf_balls = "Sports & outdoors",
  water_bottle = "Sports & outdoors",
  car_cover = "Automotive & Industrial",
  razor_blades = "Automotive & Industrial",
  safety_hammer = "Automotive & Industrial",
  cleaning_cloths = "Home, garden, pets, & tools",
  flashlight = "Home, garden, pets, & tools",
  picture_frames = "Home, garden, pets, & tools",
  spatulas = "Home, garden, pets, & tools",
  trash_bags = "Home, garden, pets, & tools",
  necklaces = "Clothing, shoes, & jewellery",
  shirts = "Clothing, shoes, & jewellery",
  socks = "Clothing, shoes, & jewellery",
  tweezers = "Beauty & Personal Care"
)
pair_labels <- c(
  aa_batteries = "AA batteries",
  baby_wipes = "Baby wipes",
  car_cover = "Car cover",
  cleaning_cloths = "Microfiber cleaning cloths",
  diaper_pail_refills = "Diaper pail refills",
  fabric_shaver = "Fabric shaver",
  flashlight = "Tactical flashlight",
  golf_balls = "Golf balls",
  keyboard_mouse_combo = "Keyboard + mouse combo",
  led_strip = "Smart LED strip",
  markers = "Permanent markers",
  paper_plates = "Disposable paper plates",
  picture_frames = "Picture frames",
  play_climber = "Indoor play climber",
  razor_blades = "Industrial scraper blades",
  safety_hammer = "Car escape hammer",
  spatulas = "Silicone spatula sets",
  staples = "Staples",
  tablet_stand = "Tablet stand",
  trash_bags = "Kitchen trash bags",
  water_bottle = "Insulated sport bottle",
  necklaces = "Chain necklaces",
  shirts = "Women's 3/4-sleeve shirts",
  socks = "Women's crew socks",
  tweezers = "Eyebrow tweezers"
)
category_order <- c(
  "Electronics, computers & office",
  "Grocery & Whole foods market",
  "Toys, kids, baby, & STEM",
  "Clothing, shoes, & jewellery",
  "Beauty & Personal Care",
  "Sports & outdoors",
  "Automotive & Industrial",
  "Home, garden, pets, & tools"
)
unmapped_pairs <- setdiff(as.character(df_pair_gaps$pair_id), names(pair_categories))
if (length(unmapped_pairs)) {
  stop("Baseline price chart has uncategorized pairs: ",
       paste(unmapped_pairs, collapse = ", "))
}
df_pair_gaps$category <- unname(pair_categories[df_pair_gaps$pair_id])
df_pair_gaps$item_label <- unname(pair_labels[df_pair_gaps$pair_id])
if (anyNA(df_pair_gaps$item_label)) {
  stop("Baseline price chart is missing a display label for one or more pairs.")
}
df_pair_gaps <- df_pair_gaps[
  order(match(df_pair_gaps$category, category_order), df_pair_gaps$pct_gap),
]

write.csv(
  df_pair_gaps,
  file.path(output_dir, "baseline_price_gaps.csv"),
  row.names = FALSE
)

present_categories <- category_order[category_order %in% df_pair_gaps$category]
category_colors <- setNames(
  grDevices::hcl.colors(length(present_categories), palette = "Dark 3"),
  present_categories
)
category_summary <- aggregate(
  pct_gap ~ category,
  data = df_pair_gaps,
  FUN = median
)
category_summary <- category_summary[
  match(present_categories, category_summary$category),
]
category_positions <- seq_len(nrow(category_summary))
plot_range <- range(c(0, category_summary$pct_gap))
plot_padding <- max(diff(plot_range) * 0.05, 5)
plot_xlim <- c(plot_range[1] - plot_padding, plot_range[2] + plot_padding)
cheaper_category_count <- sum(category_summary$pct_gap < 0)

png(
  file.path(output_dir, "baseline_price_gaps.png"),
  width = 1800,
  height = 1000,
  res = 150
)
par(mar = c(5, 20, 5, 4) + 0.1)
plot(
  category_summary$pct_gap,
  category_positions,
  type = "n",
  xlim = plot_xlim,
  ylim = c(nrow(category_summary) + 0.5, 0.5),
  yaxt = "n",
  xlab = "Median baseline unit-price gap vs. matched product (%)",
  ylab = "",
  main = sprintf(
    "Amazon Basics has lower median prices in %d of %d categories",
    cheaper_category_count,
    nrow(category_summary)
  ),
  sub = "Each bar shows the category median; negative gaps mean Amazon Basics is cheaper."
)
grid(nx = NULL, ny = NA, col = "grey90")
abline(v = 0, lty = 2, lwd = 1.5, col = "grey40")
axis(
  2,
  at = category_positions,
  labels = category_summary$category,
  las = 1,
  tick = FALSE,
  cex.axis = 0.9
)
for (i in seq_len(nrow(category_summary))) {
  category <- category_summary$category[i]
  category_gap <- category_summary$pct_gap[i]
  category_color <- category_colors[category]
  segments(
    x0 = 0,
    y0 = category_positions[i],
    x1 = category_gap,
    y1 = category_positions[i],
    col = category_color,
    lwd = 8,
    lend = "butt"
  )
  points(
    category_gap,
    category_positions[i],
    pch = 21,
    cex = 1.4,
    col = category_color,
    bg = category_color
  )
  text(
    category_gap,
    category_positions[i],
    labels = sprintf("%+.1f%%", category_gap),
    pos = if (category_gap >= 0) 4 else 2,
    offset = 0.6,
    cex = 0.9
  )
}
dev.off()

# Promotional analysis uses columns that exist in prices_clean.csv.
# A time bucket is a calendar day; sale episodes are starts of observed sale runs per ASIN.
promo_rows <- subset(analysis_prices, !is.na(pair_id) & !is.na(is_on_sale))
promo_rows$time_bucket <- factor(substr(promo_rows$timestamp, 1, 10))
promo_rows <- promo_rows[order(promo_rows$asin, promo_rows$timestamp), ]
promo_rows$episode_start <- 0L
for (asin_rows in split(seq_len(nrow(promo_rows)), promo_rows$asin)) {
  sale_status <- promo_rows$is_on_sale[asin_rows] == 1
  previous_sale <- c(FALSE, head(sale_status, -1))
  promo_rows$episode_start[asin_rows] <- as.integer(sale_status & !previous_sale)
}
promo_rows$discount_depth_all <- ifelse(
  promo_rows$is_on_sale == 1,
  promo_rows$discount_depth,
  0
)

# Summarize each matched pair and brand side, weighting calendar days equally.
df_item_sales <- do.call(
  rbind,
  lapply(
    split(
      promo_rows,
      interaction(promo_rows$pair_id, promo_rows$is_basics, drop = TRUE)
    ),
    function(item_rows) {
      daily_rows <- split(item_rows, as.character(item_rows$time_bucket))
      daily_sale_share <- vapply(
        daily_rows,
        function(day) mean(day$is_on_sale == 1),
        numeric(1)
      )
      daily_sale_depth <- vapply(
        daily_rows,
        function(day) {
          values <- day$discount_depth_all
          if (any(!is.na(values))) mean(values, na.rm = TRUE) else NA_real_
        },
        numeric(1)
      )
      sale_depths <- item_rows$discount_depth[
        item_rows$is_on_sale == 1 & !is.na(item_rows$discount_depth)
      ]

      data.frame(
        pair_id = item_rows$pair_id[1],
        is_basics = item_rows$is_basics[1],
        observed_buckets = length(daily_rows),
        sale_buckets = sum(vapply(
          daily_rows,
          function(day) any(day$is_on_sale == 1),
          logical(1)
        )),
        sale_share = mean(daily_sale_share),
        episodes = sum(item_rows$episode_start),
        ep_per_30 = 30 * sum(item_rows$episode_start) / length(daily_rows),
        depth_if_sale = if (length(sale_depths)) mean(sale_depths) else NA_real_,
        depth_all = if (any(!is.na(daily_sale_depth))) {
          mean(daily_sale_depth, na.rm = TRUE)
        } else {
          NA_real_
        },
        max_depth = if (length(sale_depths)) max(sale_depths) else NA_real_
      )
    }
  )
)
rownames(df_item_sales) <- NULL

# Summary table comparing Amazon Basics (1) vs. 3P Twin (0).
sales_metrics <- c(
  "sale_share", "ep_per_30", "depth_if_sale", "depth_all", "max_depth"
)
df_sales_summary <- do.call(
  rbind,
  lapply(split(df_item_sales, df_item_sales$is_basics), function(group) {
    data.frame(
      is_basics = group$is_basics[1],
      matched_pairs = length(unique(group$pair_id)),
      sale_share = mean(group$sale_share, na.rm = TRUE),
      ep_per_30 = mean(group$ep_per_30, na.rm = TRUE),
      depth_if_sale = mean(group$depth_if_sale, na.rm = TRUE),
      depth_all = mean(group$depth_all, na.rm = TRUE),
      max_depth = mean(group$max_depth, na.rm = TRUE)
    )
  })
)
print(df_sales_summary)
write.csv(
  df_sales_summary,
  file.path(output_dir, "promotional_summary.csv"),
  row.names = FALSE
)

# Pair and calendar-day fixed effects; standard errors are clustered by pair.
m_sale_lpm <- feols(
  is_on_sale ~ is_basics | pair_id + time_bucket,
  data = promo_rows,
  cluster = ~pair_id
)
m_sale_logit <- feglm(
  is_on_sale ~ is_basics | pair_id + time_bucket,
  family = binomial(link = "logit"),
  data = promo_rows,
  cluster = ~pair_id
)
m_depth_all <- feols(
  discount_depth_all ~ is_basics | pair_id + time_bucket,
  data = promo_rows,
  cluster = ~pair_id
)
m_depth_cond <- feols(
  discount_depth ~ is_basics | pair_id + time_bucket,
  data = subset(promo_rows, is_on_sale == 1 & !is.na(discount_depth)),
  cluster = ~pair_id
)
m_episodes <- fepois(
  episodes ~ is_basics | pair_id,
  offset = ~log(observed_buckets),
  data = df_item_sales,
  cluster = ~pair_id
)

promotional_table <- etable(
  m_sale_lpm,
  m_sale_logit,
  m_depth_all,
  m_depth_cond,
  m_episodes,
  headers = c(
    "P(Sale) LPM", "P(Sale) Logit", "Depth (All)",
    "Depth (On Sale)", "Episodes (Poisson)"
  )
)
writeLines(
  capture.output(print(promotional_table)),
  file.path(output_dir, "promotional_regression.txt")
)

irr_episodes <- exp(coef(m_episodes)["is_basics"])
cat("Sale Episodes Incidence Rate Ratio (AB / Twin):", round(irr_episodes, 2), "\n")

unmapped_promo_pairs <- setdiff(unique(df_item_sales$pair_id), names(pair_categories))
if (length(unmapped_promo_pairs)) {
  stop("Promotional summary has uncategorized pairs: ",
       paste(unmapped_promo_pairs, collapse = ", "))
}
df_item_sales$category <- unname(pair_categories[df_item_sales$pair_id])
present_promo_categories <- category_order[
  category_order %in% df_item_sales$category
]

# Pair-level sticker-price versus promotion-frequency substitution analysis.
# Both sale rates use only calendar days observed for both products in a pair.
promo_story_daily <- promo_rows[
  !duplicated(promo_rows[c("asin", "time_bucket")], fromLast = TRUE),
  c("pair_id", "is_basics", "time_bucket", "is_on_sale")
]
promo_story_pair_days <- reshape(
  promo_story_daily,
  idvar = c("pair_id", "time_bucket"),
  timevar = "is_basics",
  direction = "wide"
)
promo_story_pair_days <- subset(
  promo_story_pair_days,
  !is.na(is_on_sale.0) & !is.na(is_on_sale.1)
)
promo_story_frequency <- do.call(
  rbind,
  lapply(
    split(promo_story_pair_days, promo_story_pair_days$pair_id),
    function(pair_days) {
      data.frame(
        pair_id = pair_days$pair_id[1],
        matched_days = nrow(pair_days),
        twin_sale_share = mean(pair_days$is_on_sale.0),
        basics_sale_share = mean(pair_days$is_on_sale.1)
      )
    }
  )
)
promo_story_frequency$frequency_gap_pp <- 100 * (
  promo_story_frequency$twin_sale_share -
    promo_story_frequency$basics_sale_share
)

sticker_price_sales <- merge(
  df_pair_gaps[
    ,
    c(
      "pair_id", "ln_unit_baseline.0", "ln_unit_baseline.1",
      "category", "item_label"
    )
  ],
  promo_story_frequency,
  by = "pair_id"
)
sticker_price_sales$baseline_price_advantage_pct <- 100 * (
  1 - exp(
    sticker_price_sales$ln_unit_baseline.1 -
      sticker_price_sales$ln_unit_baseline.0
  )
)
sticker_price_sales$baseline_price_advantage_10pp <-
  sticker_price_sales$baseline_price_advantage_pct / 10
sticker_price_sales <- sticker_price_sales[
  is.finite(sticker_price_sales$baseline_price_advantage_10pp) &
    is.finite(sticker_price_sales$frequency_gap_pp),
]
sticker_price_sales <- sticker_price_sales[
  order(match(sticker_price_sales$category, category_order), sticker_price_sales$pair_id),
]

sticker_price_sales_model <- lm(
  frequency_gap_pp ~ baseline_price_advantage_10pp,
  data = sticker_price_sales
)
sticker_price_sales_vcov <- sandwich::vcovHC(
  sticker_price_sales_model,
  type = "HC3"
)
sticker_price_sales_term <- "baseline_price_advantage_10pp"
sticker_price_sales_estimate <- unname(
  coef(sticker_price_sales_model)[sticker_price_sales_term]
)
sticker_price_sales_se <- sqrt(
  sticker_price_sales_vcov[sticker_price_sales_term, sticker_price_sales_term]
)
sticker_price_sales_df <- df.residual(sticker_price_sales_model)
sticker_price_sales_critical <- qt(0.975, df = sticker_price_sales_df)
sticker_price_sales_ci <- sticker_price_sales_estimate +
  c(-1, 1) * sticker_price_sales_critical * sticker_price_sales_se
sticker_price_sales_t <- sticker_price_sales_estimate / sticker_price_sales_se
sticker_price_sales_p <- 2 * pt(
  abs(sticker_price_sales_t),
  df = sticker_price_sales_df,
  lower.tail = FALSE
)

write.csv(
  sticker_price_sales,
  file.path(output_dir, "sticker_price_sales_pairs.csv"),
  row.names = FALSE
)
writeLines(
  c(
    "Sticker price versus promotional frequency",
    "",
    sprintf("Matched product pairs: %d.", nrow(sticker_price_sales)),
    sprintf(
      "Outcome: twin minus Amazon Basics sale frequency, in percentage points, computed over matched observed days (median matched days per pair: %d).",
      as.integer(median(sticker_price_sales$matched_days))
    ),
    "Predictor: Amazon Basics baseline-price advantage, in 10-percentage-point increments; positive values mean Basics has a lower baseline price.",
    "Model: pair-level ordinary least squares with HC3 heteroskedasticity-robust standard errors.",
    sprintf(
      "Estimated slope: %.2f percentage points per 10-point baseline-price advantage (95%% CI %.2f to %.2f; p = %.3f; R-squared = %.3f).",
      sticker_price_sales_estimate,
      sticker_price_sales_ci[1],
      sticker_price_sales_ci[2],
      sticker_price_sales_p,
      summary(sticker_price_sales_model)$r.squared
    ),
    "A positive slope is consistent with lower Basics sticker prices substituting for promotions; this observational association does not establish causality.",
    "Points are colored by category for description only; the model does not adjust for category because several categories contain very few pairs."
  ),
  file.path(output_dir, "sticker_price_sales_model.txt")
)

sticker_price_x <- sticker_price_sales$baseline_price_advantage_pct
sticker_price_y <- sticker_price_sales$frequency_gap_pp
sticker_price_grid <- seq(
  min(sticker_price_x),
  max(sticker_price_x),
  length.out = 100
)
sticker_price_newdata <- data.frame(
  baseline_price_advantage_10pp = sticker_price_grid / 10
)
sticker_price_fit <- as.numeric(
  predict(sticker_price_sales_model, newdata = sticker_price_newdata)
)
sticker_price_design <- model.matrix(
  ~ baseline_price_advantage_10pp,
  data = sticker_price_newdata
)
sticker_price_fit_se <- sqrt(
  pmax(
    0,
    rowSums((sticker_price_design %*% sticker_price_sales_vcov) *
      sticker_price_design)
  )
)
sticker_price_fit_half_width <- sticker_price_sales_critical *
  sticker_price_fit_se
story_categories <- category_order[
  category_order %in% sticker_price_sales$category
]
story_category_labels <- c(
  "Electronics, computers & office" = "Electronics / office",
  "Grocery & Whole foods market" = "Grocery / Whole foods",
  "Toys, kids, baby, & STEM" = "Toys / kids / STEM",
  "Clothing, shoes, & jewellery" = "Clothing",
  "Sports & outdoors" = "Sports / outdoors",
  "Beauty & Personal Care" = "Beauty / personal care",
  "Automotive & Industrial" = "Automotive / industrial",
  "Home, garden, pets, & tools" = "Home / garden / tools"
)
png(
  file.path(output_dir, "sticker_price_vs_sales.png"),
  width = 2200,
  height = 1400,
  res = 160
)
par(mar = c(5.5, 6.5, 5, 19) + 0.1, xpd = NA)
plot(
  sticker_price_x,
  sticker_price_y,
  type = "n",
  xlim = range(c(sticker_price_x, 0)),
  ylim = range(c(sticker_price_y, 0)),
  xlab = "Amazon Basics baseline-price advantage (% cheaper than matched twin)",
  ylab = "Twin minus Amazon Basics sale frequency (percentage points)",
  main = "Sticker price versus promotional frequency",
  cex.lab = 1.05
)
grid(col = "grey90")
abline(h = 0, v = 0, col = "grey55", lty = 2)
polygon(
  c(sticker_price_grid, rev(sticker_price_grid)),
  c(
    sticker_price_fit - sticker_price_fit_half_width,
    rev(sticker_price_fit + sticker_price_fit_half_width)
  ),
  col = grDevices::adjustcolor("grey35", alpha.f = 0.18),
  border = NA
)
lines(sticker_price_grid, sticker_price_fit, col = "grey25", lwd = 2)
points(
  sticker_price_x,
  sticker_price_y,
  pch = 21,
  bg = unname(category_colors[as.character(sticker_price_sales$category)]),
  col = "grey15",
  cex = 1.25
)
mtext(
  "Each point is one matched pair; positive x = Basics is cheaper, positive y = Basics is promoted less.",
  side = 3,
  line = 0.5,
  cex = 0.88
)
legend(
  x = par("usr")[2] + 0.04 * diff(par("usr")[1:2]),
  y = par("usr")[4],
  title = "Product category",
  legend = unname(story_category_labels[story_categories]),
  pch = 21,
  pt.bg = unname(category_colors[story_categories]),
  col = "grey15",
  xjust = 0,
  yjust = 1,
  bty = "n",
  cex = 0.88
)
dev.off()

# Descriptive pricing-mechanism indicators from observed price changes.
# Change times are first-detection timestamps; actual changes occur between scrapes.
mechanism_rows <- subset(
  analysis_prices,
  !is.na(pair_id) & !is.na(is_basics) &
    is.finite(price) & price > 0 & !is.na(timestamp)
)
mechanism_rows$observed_at <- as.POSIXct(
  mechanism_rows$timestamp,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "America/Toronto"
)
mechanism_rows <- mechanism_rows[!is.na(mechanism_rows$observed_at), ]
mechanism_rows <- mechanism_rows[
  order(mechanism_rows$asin, mechanism_rows$observed_at),
]
mechanism_rows$previous_price <- NA_real_
for (asin_rows in split(seq_len(nrow(mechanism_rows)), mechanism_rows$asin)) {
  if (length(asin_rows) > 1) {
    current_rows <- asin_rows[-1]
    previous_rows <- asin_rows[-length(asin_rows)]
    mechanism_rows$previous_price[current_rows] <-
      mechanism_rows$price[previous_rows]
  }
}
mechanism_rows$price_changed <- !is.na(mechanism_rows$previous_price) &
  round(mechanism_rows$price * 100) != round(mechanism_rows$previous_price * 100)
mechanism_rows$ending_cents <- as.integer(round(mechanism_rows$price * 100) %% 100)
mechanism_changes <- subset(mechanism_rows, price_changed)
mechanism_brands <- c(0, 1)
mechanism_brand_labels <- c("3P Twin", "Amazon Basics")

mechanism_brand_summary <- do.call(
  rbind,
  lapply(seq_along(mechanism_brands), function(i) {
    brand_rows <- mechanism_changes[
      mechanism_changes$is_basics == mechanism_brands[i],
    ]
    data.frame(
      brand = mechanism_brand_labels[i],
      products_with_changes = length(unique(brand_rows$asin)),
      detected_price_changes = nrow(brand_rows),
      endings_99 = sum(brand_rows$ending_cents == 99),
      endings_99_pct = 100 * mean(brand_rows$ending_cents == 99),
      stringsAsFactors = FALSE
    )
  })
)

mechanism_item_summary <- do.call(
  rbind,
  lapply(
    split(
      mechanism_rows,
      interaction(mechanism_rows$pair_id, mechanism_rows$is_basics, drop = TRUE)
    ),
    function(item_rows) {
      item_changes <- item_rows[item_rows$price_changed, ]
      data.frame(
        pair_id = item_rows$pair_id[1],
        is_basics = item_rows$is_basics[1],
        observed_days = length(unique(as.Date(
          item_rows$observed_at,
          tz = "America/Toronto"
        ))),
        price_changes = nrow(item_changes),
        endings_99 = sum(item_changes$ending_cents == 99),
        ending_99_share = if (nrow(item_changes)) {
          mean(item_changes$ending_cents == 99)
        } else {
          NA_real_
        }
      )
    }
  )
)
mechanism_change_model <- fepois(
  price_changes ~ is_basics | pair_id,
  offset = ~log(observed_days),
  data = mechanism_item_summary,
  cluster = ~pair_id
)
ending_share_wide <- reshape(
  mechanism_item_summary[
    , c("pair_id", "is_basics", "ending_99_share")
  ],
  idvar = "pair_id",
  timevar = "is_basics",
  direction = "wide"
)
eligible_ending_pairs <- ending_share_wide$pair_id[
  complete.cases(ending_share_wide[
    , c("ending_99_share.0", "ending_99_share.1")
  ])
]
mechanism_ending_items <- subset(
  mechanism_item_summary,
  pair_id %in% eligible_ending_pairs
)
mechanism_ending_model <- feols(
  ending_99_share ~ is_basics | pair_id,
  data = mechanism_ending_items,
  cluster = ~pair_id
)
ending_share_differences <- ending_share_wide$ending_99_share.1 -
  ending_share_wide$ending_99_share.0
ending_share_differences <- ending_share_differences[
  is.finite(ending_share_differences)
]
ending_share_discordant <- ending_share_differences[
  ending_share_differences != 0
]
ending_share_sign_test <- binom.test(
  sum(ending_share_discordant > 0),
  length(ending_share_discordant),
  p = 0.5
)
mechanism_model_table <- etable(
  mechanism_change_model,
  mechanism_ending_model,
  headers = c("Price changes", "Price endings: .99 share"),
  fitstat = ~n
)
change_rate_coef <- coeftable(mechanism_change_model)["is_basics", ]
change_rate_ci <- exp(
  unname(change_rate_coef["Estimate"]) +
    c(-1, 1) * qnorm(0.975) * unname(change_rate_coef["Std. Error"])
)
change_rate_ratio <- exp(unname(change_rate_coef["Estimate"]))
ending_share_coef <- coeftable(mechanism_ending_model)["is_basics", ]
ending_share_direction <- if (unname(ending_share_coef["Estimate"]) < 0) {
  "lower"
} else {
  "higher"
}
non_ending_share_estimate <- -unname(ending_share_coef["Estimate"])
non_ending_share_direction <- if (non_ending_share_estimate < 0) {
  "lower"
} else {
  "higher"
}
ending_loo_results <- do.call(
  rbind,
  lapply(eligible_ending_pairs, function(omitted_pair) {
    loo_data <- subset(
      mechanism_ending_items,
      pair_id != omitted_pair
    )
    loo_model <- feols(
      ending_99_share ~ is_basics | pair_id,
      data = loo_data,
      cluster = ~pair_id
    )
    loo_coef <- coeftable(loo_model)["is_basics", ]
    data.frame(
      omitted_pair_id = as.character(omitted_pair),
      omitted_pair = unname(pair_labels[as.character(omitted_pair)]),
      estimate_pp = 100 * unname(loo_coef["Estimate"]),
      p_value = unname(loo_coef["Pr(>|t|)"]),
      stringsAsFactors = FALSE
    )
  })
)
if (anyNA(ending_loo_results$omitted_pair)) {
  stop("The .99 sensitivity report is missing a display label for one or more pairs.")
}
ending_loo_results <- ending_loo_results[
  order(ending_loo_results$omitted_pair),
]
ending_loo_flashlight <- ending_loo_results[
  ending_loo_results$omitted_pair_id == "flashlight",
]
ending_loo_table_lines <- c(
  sprintf("%-30s %12s %10s", "Omitted pair", "Gap (pp)", "p-value"),
  sprintf(
    "%-30s %12.1f %10.3f",
    ending_loo_results$omitted_pair,
    ending_loo_results$estimate_pp,
    ending_loo_results$p_value
  )
)
writeLines(
  c(
    capture.output(print(mechanism_model_table)),
    "",
    sprintf(
      "Price-change rate ratio (Amazon Basics / 3P Twin): %.2f (95%% CI %.2f to %.2f; clustered p = %.3f).",
      change_rate_ratio,
      change_rate_ci[1],
      change_rate_ci[2],
      unname(change_rate_coef["Pr(>|z|)"])
    ),
    sprintf(
      "Price-change model uses %d matched pairs after dropping pairs with no observed changes on either side.",
      nobs(mechanism_change_model) / 2
    ),
    sprintf(
      "Among %d pairs with price changes for both products, Amazon Basics' .99 share is %.1f percentage points %s than its twin's (clustered p = %.3f).",
      length(eligible_ending_pairs),
      abs(100 * unname(ending_share_coef["Estimate"])),
      ending_share_direction,
      unname(ending_share_coef["Pr(>|t|)"])
    ),
    sprintf(
      "Paired exact sign check: of %d non-tied pairs, %d favored Amazon Basics and %d favored the twin (p = %.4f).",
      length(ending_share_discordant),
      sum(ending_share_discordant > 0),
      sum(ending_share_discordant < 0),
      ending_share_sign_test$p.value
    ),
    sprintf(
      "Equivalent complement: Amazon Basics' non-.99 share is %.1f percentage points %s than its twin's (clustered p = %.3f).",
      abs(100 * non_ending_share_estimate),
      non_ending_share_direction,
      unname(ending_share_coef["Pr(>|t|)"])
    ),
    sprintf(
      "Complementary sign check: of %d non-tied pairs, %d favored Amazon Basics and %d favored the twin on non-.99 endings (p = %.4f).",
      length(ending_share_discordant),
      sum(ending_share_differences < 0),
      sum(ending_share_differences > 0),
      ending_share_sign_test$p.value
    ),
    "The .99 model gives each product equal weight and is restricted to pairs with at least one detected price change for both products.",
    "The non-.99 result is the exact complement of the .99 result, not an independent test.",
    sprintf(
      "Leave-one-pair-out: Basics' .99 share remained lower in %d of %d omissions; p < .05 in %d of %d omissions.",
      sum(ending_loo_results$estimate_pp < 0),
      nrow(ending_loo_results),
      sum(ending_loo_results$p_value < 0.05),
      nrow(ending_loo_results)
    ),
    "Both models use pair fixed effects and standard errors clustered by pair. Results are exploratory and are not adjusted for testing multiple patterns."
  ),
  file.path(output_dir, "mechanism_regression.txt")
)

writeLines(
  c(
    "Leave-one-pair-out sensitivity: .99 ending share",
    "",
    ending_loo_table_lines,
    "",
    sprintf(
      "Across omissions, the Amazon Basics minus twin estimate ranged from %.1f to %.1f percentage points.",
      min(ending_loo_results$estimate_pp),
      max(ending_loo_results$estimate_pp)
    ),
    sprintf(
      "The estimate remained negative in %d of %d omissions; p < .05 in %d of %d omissions.",
      sum(ending_loo_results$estimate_pp < 0),
      nrow(ending_loo_results),
      sum(ending_loo_results$p_value < 0.05),
      nrow(ending_loo_results)
    ),
    sprintf(
      "Omitting the flashlight pair: estimate = %.1f percentage points (p = %.3f).",
      ending_loo_flashlight$estimate_pp,
      ending_loo_flashlight$p_value
    ),
    "Each estimate reruns the same pair-fixed-effects OLS with standard errors clustered by pair, dropping one matched pair.",
    "These are sensitivity checks, not independent replications; category-specific sample sizes remain small."
  ),
  file.path(output_dir, "mechanism_99_sensitivity.txt")
)

flashlight_basics_99 <- sum(
  mechanism_changes$pair_id == "flashlight" &
    mechanism_changes$is_basics == 1 &
    mechanism_changes$ending_cents == 99,
  na.rm = TRUE
)
writeLines(
  c(
    "Descriptive indicators of algorithmic-looking pricing patterns",
    "",
    sprintf(
      "Detected price changes: %d (%d 3P Twin; %d Amazon Basics).",
      nrow(mechanism_changes),
      mechanism_brand_summary$detected_price_changes[1],
      mechanism_brand_summary$detected_price_changes[2]
    ),
    sprintf(
      "Prices ending in .99: 3P Twin %d/%d (%.1f%%); Amazon Basics %d/%d (%.1f%%).",
      mechanism_brand_summary$endings_99[1],
      mechanism_brand_summary$detected_price_changes[1],
      mechanism_brand_summary$endings_99_pct[1],
      mechanism_brand_summary$endings_99[2],
      mechanism_brand_summary$detected_price_changes[2],
      mechanism_brand_summary$endings_99_pct[2]
    ),
    sprintf(
      "Prices not ending in .99: 3P Twin %d/%d (%.1f%%); Amazon Basics %d/%d (%.1f%%).",
      mechanism_brand_summary$detected_price_changes[1] -
        mechanism_brand_summary$endings_99[1],
      mechanism_brand_summary$detected_price_changes[1],
      100 - mechanism_brand_summary$endings_99_pct[1],
      mechanism_brand_summary$detected_price_changes[2] -
        mechanism_brand_summary$endings_99[2],
      mechanism_brand_summary$detected_price_changes[2],
      100 - mechanism_brand_summary$endings_99_pct[2]
    ),
    "Change times are first-detection timestamps; actual changes happened between scrapes.",
    "Timestamps are interpreted as Ontario Eastern Time (America/Toronto; EST/EDT as applicable).",
    "The pooled .99-ending share weights each detected change equally, so products with more changes contribute more.",
    sprintf(
      "Of Amazon Basics' %d .99-ending changes, %d came from the flashlight pair; interpret pooled shares cautiously.",
      mechanism_brand_summary$endings_99[2],
      flashlight_basics_99
    ),
    "These comparisons are descriptive and cannot establish that pricing was algorithmic."
  ),
  file.path(output_dir, "mechanism_pricing_summary.txt")
)

ending_category_items <- mechanism_ending_items
ending_category_items$category <- unname(
  pair_categories[as.character(ending_category_items$pair_id)]
)
if (anyNA(ending_category_items$category)) {
  stop("The .99 category summary is missing a category for one or more pairs.")
}
ending_category_wide <- reshape(
  ending_category_items[
    , c("pair_id", "category", "is_basics", "ending_99_share")
  ],
  idvar = c("pair_id", "category"),
  timevar = "is_basics",
  direction = "wide"
)
ending_category_wide$gap_pp <- 100 * (
  ending_category_wide$ending_99_share.1 -
    ending_category_wide$ending_99_share.0
)
ending_category_summary <- aggregate(
  cbind(
    ending_99_share.0,
    ending_99_share.1,
    gap_pp
  ) ~ category,
  data = ending_category_wide,
  FUN = mean
)
ending_category_counts <- as.data.frame(
  table(factor(ending_category_wide$category, levels = category_order))
)
names(ending_category_counts) <- c("category", "matched_pairs")
ending_category_summary <- merge(
  ending_category_counts,
  ending_category_summary,
  by = "category",
  all.x = TRUE,
  sort = FALSE
)
ending_category_summary <- ending_category_summary[
  match(category_order, ending_category_summary$category),
]
ending_category_table <- data.frame(
  Category = ending_category_summary$category,
  Pairs = ending_category_summary$matched_pairs,
  Twin_99 = ifelse(
    is.na(ending_category_summary$ending_99_share.0),
    "NA",
    sprintf("%.1f%%", 100 * ending_category_summary$ending_99_share.0)
  ),
  Basics_99 = ifelse(
    is.na(ending_category_summary$ending_99_share.1),
    "NA",
    sprintf("%.1f%%", 100 * ending_category_summary$ending_99_share.1)
  ),
  Gap_pp = ifelse(
    is.na(ending_category_summary$gap_pp),
    "NA",
    sprintf("%.1f", ending_category_summary$gap_pp)
  ),
  check.names = FALSE
)
ending_category_table_lines <- c(
  sprintf("%-40s %5s %10s %10s %10s", "Category", "Pairs", "Twin .99", "Basics .99", "Gap pp"),
  sprintf(
    "%-40s %5d %10s %10s %10s",
    ending_category_table$Category,
    ending_category_table$Pairs,
    ending_category_table$Twin_99,
    ending_category_table$Basics_99,
    ending_category_table$Gap_pp
  )
)
writeLines(
  c(
    "Matched-pair .99 ending shares by product category",
    "",
    ending_category_table_lines,
    "",
    sprintf(
      "Overall paired estimate: Amazon Basics' .99 share is %.1f percentage points %s than its twin's (p = %.3f).",
      abs(100 * unname(ending_share_coef["Estimate"])),
      ending_share_direction,
      unname(ending_share_coef["Pr(>|t|)"])
    ),
    "Category shares are equal-weighted averages across matched pairs with at least one detected price change for each product.",
    "Category pair counts are small; these breakdowns are descriptive and are not separate significance tests."
  ),
  file.path(output_dir, "mechanism_99_by_category.txt")
)

mean_or_na <- function(values) {
  values <- values[is.finite(values)]
  if (length(values)) mean(values) else NA_real_
}
promo_category_summary <- do.call(
  rbind,
  lapply(present_promo_categories, function(category) {
    category_rows <- df_item_sales[df_item_sales$category == category, ]
    twin_rows <- category_rows[category_rows$is_basics == 0, ]
    basics_rows <- category_rows[category_rows$is_basics == 1, ]
    data.frame(
      category = category,
      matched_pairs = length(unique(category_rows$pair_id)),
      twin_pairs_with_sales = sum(is.finite(twin_rows$depth_if_sale)),
      basics_pairs_with_sales = sum(is.finite(basics_rows$depth_if_sale)),
      twin_sale_share = mean(twin_rows$sale_share),
      basics_sale_share = mean(basics_rows$sale_share),
      twin_depth_if_sale = mean_or_na(twin_rows$depth_if_sale),
      basics_depth_if_sale = mean_or_na(basics_rows$depth_if_sale),
      twin_ep_per_30 = mean(twin_rows$ep_per_30),
      basics_ep_per_30 = mean(basics_rows$ep_per_30),
      stringsAsFactors = FALSE
    )
  })
)
promo_category_summary$frequency_diff_pp <- 100 * (
  promo_category_summary$basics_sale_share -
    promo_category_summary$twin_sale_share
)
promo_category_summary$depth_diff_pp <- 100 * (
  promo_category_summary$basics_depth_if_sale -
    promo_category_summary$twin_depth_if_sale
)
promo_category_summary$interpretation <- vapply(
  seq_len(nrow(promo_category_summary)),
  function(i) {
    frequency_diff <- promo_category_summary$frequency_diff_pp[i]
    depth_diff <- promo_category_summary$depth_diff_pp[i]
    frequency_text <- if (frequency_diff > 0.05) {
      sprintf("More often (+%.1f pp)", frequency_diff)
    } else if (frequency_diff < -0.05) {
      sprintf("Less often (%.1f pp)", frequency_diff)
    } else {
      sprintf("Similar frequency (%+.1f pp)", frequency_diff)
    }
    depth_text <- if (is.na(depth_diff)) {
      if (is.na(promo_category_summary$basics_depth_if_sale[i]) &&
          is.na(promo_category_summary$twin_depth_if_sale[i])) {
        "No sales for either brand"
      } else if (is.na(promo_category_summary$basics_depth_if_sale[i])) {
        "No Amazon Basics sales"
      } else {
        "No twin sales"
      }
    } else if (depth_diff > 0.05) {
      sprintf("Deeper cuts (+%.1f pp)", depth_diff)
    } else if (depth_diff < -0.05) {
      sprintf("Shallower cuts (%.1f pp)", depth_diff)
    } else {
      sprintf("Similar depth (%+.1f pp)", depth_diff)
    }
    paste(frequency_text, depth_text, sep = "; ")
  },
  character(1)
)
write.csv(
  promo_category_summary,
  file.path(output_dir, "promotional_category_summary.csv"),
  row.names = FALSE
)

format_percent <- function(value) {
  if (is.finite(value)) sprintf("%.1f%%", 100 * value) else "n/a"
}
png(
  file.path(output_dir, "promotional_category_summary.png"),
  width = 2200,
  height = 1300,
  res = 150
)
par(mar = c(0.2, 0.2, 0.2, 0.2))
plot(
  0,
  0,
  type = "n",
  xlim = c(0, 1),
  ylim = c(0, 1),
  xaxs = "i",
  yaxs = "i",
  axes = FALSE,
  xlab = "",
  ylab = ""
)
text(
  0.5,
  0.965,
  "Promotional patterns by product category",
  cex = 1.55,
  font = 2
)
text(
  0.5,
  0.925,
  "Means across matched products. Frequency = % of observed days on sale; depth = average discount on sale days. Last column is Amazon Basics minus Twin; pp = percentage points.",
  cex = 0.88
)
text(0.025, 0.865, "Category", adj = 0, font = 2, cex = 1.02)
text(0.43, 0.865, "On-sale frequency", font = 2, cex = 1.02)
text(0.64, 0.865, "Discount depth", font = 2, cex = 1.02)
text(0.78, 0.865, "What it means for Amazon Basics", adj = 0, font = 2, cex = 1.02)
twin_color <- "grey25"
basics_color <- "#0072B2"
text(0.385, 0.83, "3P Twin", col = twin_color, font = 2, cex = 0.9)
text(0.485, 0.83, "Amazon Basics", col = basics_color, font = 2, cex = 0.9)
text(0.59, 0.83, "3P Twin", col = twin_color, font = 2, cex = 0.9)
text(0.69, 0.83, "Amazon Basics", col = basics_color, font = 2, cex = 0.9)
text(0.64, 0.805, "(sale days only; n with sales)", cex = 0.72)
abline(h = 0.79, col = "grey45")
row_positions <- seq(0.75, 0.21, length.out = nrow(promo_category_summary))
for (i in seq_len(nrow(promo_category_summary))) {
  row <- promo_category_summary[i, ]
  y <- row_positions[i]
  rect(
    0.015,
    y - 0.037,
    0.985,
    y + 0.037,
    col = if (i %% 2) "grey96" else "white",
    border = NA
  )
  text(0.025, y, row$category, adj = 0, cex = 0.92)
  text(0.385, y, format_percent(row$twin_sale_share), col = twin_color, cex = 0.95)
  text(0.485, y, format_percent(row$basics_sale_share), col = basics_color, cex = 0.95)
  text(
    0.59,
    y,
    sprintf(
      "%s (%d)",
      format_percent(row$twin_depth_if_sale),
      row$twin_pairs_with_sales
    ),
    col = twin_color,
    cex = 0.88
  )
  text(
    0.69,
    y,
    sprintf(
      "%s (%d)",
      format_percent(row$basics_depth_if_sale),
      row$basics_pairs_with_sales
    ),
    col = basics_color,
    cex = 0.88
  )
  text(0.78, y, row$interpretation, adj = 0, cex = 0.88)
}
text(
  0.025,
  0.095,
  "Depth averages exclude products with no observed sales; n with sales is shown in parentheses.",
  adj = 0,
  cex = 0.85
)
text(
  0.025,
  0.06,
  "Frequency and depth are category averages across matched pairs; they describe this sample, not every Amazon product.",
  adj = 0,
  cex = 0.8,
  col = "grey35"
)
dev.off()

plot_promo_category_metric <- function(
  data,
  twin_col,
  basics_col,
  x_label,
  plot_title,
  file_name,
  scale_factor,
  value_format
) {
  twin_values <- data[[twin_col]] * scale_factor
  basics_values <- data[[basics_col]] * scale_factor
  finite_values <- c(twin_values, basics_values)
  finite_values <- finite_values[is.finite(finite_values)]
  x_max <- if (length(finite_values)) max(finite_values) * 1.35 else 1
  if (x_max <= 0) x_max <- 1
  x_ticks <- pretty(c(0, x_max), n = 5)
  x_ticks <- x_ticks[x_ticks >= 0 & x_ticks <= x_max]
  category_y <- rev(seq_len(nrow(data)))

  png(file.path(output_dir, file_name), width = 1800, height = 1100, res = 150)
  par(mar = c(5, 23, 5, 3) + 0.1)
  plot(
    c(twin_values, basics_values),
    rep(category_y, 2),
    type = "n",
    xlim = c(0, x_max),
    ylim = c(0.5, nrow(data) + 0.5),
    xaxt = "n",
    yaxt = "n",
    xlab = x_label,
    ylab = "",
    main = plot_title,
    sub = "Category means; grey = 3P Twin, blue = Amazon Basics."
  )
  axis(1, at = x_ticks)
  axis(2, at = category_y, labels = data$category, las = 1, tick = FALSE)
  grid(nx = NULL, ny = NA, col = "grey90")
  abline(v = 0, col = "grey70")
  twin_y <- category_y + 0.16
  basics_y <- category_y - 0.16
  for (i in seq_len(nrow(data))) {
    if (is.finite(twin_values[i])) {
      segments(0, twin_y[i], twin_values[i], twin_y[i], col = twin_color, lwd = 4)
      points(twin_values[i], twin_y[i], pch = 17, col = twin_color)
      text(
        twin_values[i],
        twin_y[i],
        labels = value_format(twin_values[i]),
        pos = 4,
        offset = 0.45,
        cex = 0.78,
        col = twin_color
      )
    } else {
      text(
        0,
        twin_y[i],
        labels = "No sales",
        pos = 4,
        offset = 0.45,
        cex = 0.78,
        col = twin_color
      )
    }
    if (is.finite(basics_values[i])) {
      segments(0, basics_y[i], basics_values[i], basics_y[i], col = basics_color, lwd = 4)
      points(basics_values[i], basics_y[i], pch = 19, col = basics_color)
      text(
        basics_values[i],
        basics_y[i],
        labels = value_format(basics_values[i]),
        pos = 4,
        offset = 0.45,
        cex = 0.78,
        col = basics_color
      )
    } else {
      text(
        0,
        basics_y[i],
        labels = "No sales",
        pos = 4,
        offset = 0.45,
        cex = 0.78,
        col = basics_color
      )
    }
  }
  dev.off()
}
plot_promo_category_metric(
  promo_category_summary,
  "twin_sale_share",
  "basics_sale_share",
  "Mean share of observed days on sale (%)",
  "Promotional frequency by category",
  "promotional_frequency.png",
  100,
  function(value) sprintf("%.1f%%", value)
)
plot_promo_category_metric(
  promo_category_summary,
  "twin_depth_if_sale",
  "basics_depth_if_sale",
  "Mean discount depth when on sale (%)",
  "Promotional depth by category",
  "promotional_depth.png",
  100,
  function(value) sprintf("%.1f%%", value)
)
plot_promo_category_metric(
  promo_category_summary,
  "twin_ep_per_30",
  "basics_ep_per_30",
  "Mean sale episodes per 30 observed days",
  "Promotional episodes by category",
  "promotional_episodes.png",
  1,
  function(value) sprintf("%.2f", value)
)

# Four product-level examples that make the pricing patterns visible.
figure_pairs <- c(
  "diaper_pail_refills",
  "baby_wipes",
  "car_cover",
  "trash_bags"
)
figure_panel_labels <- c(
  diaper_pail_refills = "01 | Twin on sale every day: diaper refills",
  baby_wipes = "02 | Steady AB, erratic twin: baby wipes",
  car_cover = "03 | AB reprices: car cover",
  trash_bags = "04 | Twin price spike: trash bags"
)
figure_rows <- subset(
  prices,
  pair_id %in% figure_pairs &
    !is.na(price) & price > 0 &
    !is.na(is_basics)
)
figure_rows$date <- as.Date(substr(figure_rows$timestamp, 1, 10))
figure_rows <- figure_rows[
  order(
    figure_rows$pair_id,
    figure_rows$is_basics,
    figure_rows$date,
    figure_rows$timestamp
  ),
]
# Keep one point per product and brand per day to make the timelines readable.
figure_day_key <- paste(
  figure_rows$pair_id,
  figure_rows$is_basics,
  figure_rows$date,
  sep = "\r"
)
figure_rows <- figure_rows[!duplicated(figure_day_key, fromLast = TRUE), ]
figure_rows$plot_date <- as.POSIXct(figure_rows$date, tz = "UTC")
figure_rows$brand <- factor(
  ifelse(figure_rows$is_basics == 1, "Amazon Basics", "Twin"),
  levels = c("Amazon Basics", "Twin")
)
figure_rows$panel <- factor(
  unname(figure_panel_labels[figure_rows$pair_id]),
  levels = unname(figure_panel_labels)
)

# Shade a date if either listing was marked on sale that day.
sale_by_day <- aggregate(
  is_on_sale ~ pair_id + date,
  data = figure_rows,
  FUN = function(values) any(values == 1, na.rm = TRUE)
)
sale_days <- sale_by_day[sale_by_day$is_on_sale, ]
sale_spans <- do.call(
  rbind,
  lapply(split(sale_days, sale_days$pair_id), function(days) {
    days <- days[order(days$date), ]
    sale_run <- cumsum(c(TRUE, diff(as.integer(days$date)) > 1))
    do.call(
      rbind,
      lapply(split(days, sale_run), function(run) {
        data.frame(
          pair_id = run$pair_id[1],
          xmin = as.POSIXct(min(run$date), tz = "UTC") - 12 * 60 * 60,
          xmax = as.POSIXct(max(run$date), tz = "UTC") + 12 * 60 * 60
        )
      })
    )
  })
)
sale_spans$panel <- factor(
  unname(figure_panel_labels[sale_spans$pair_id]),
  levels = unname(figure_panel_labels)
)

pricing_personalities <- ggplot() +
  geom_rect(
    data = sale_spans,
    aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#F2D58A",
    alpha = 0.35
  ) +
  geom_line(
    data = figure_rows,
    aes(x = plot_date, y = price, color = brand, group = brand),
    linewidth = 0.85
  ) +
  geom_point(
    data = figure_rows,
    aes(x = plot_date, y = price, color = brand),
    size = 1.15
  ) +
  facet_wrap(~panel, ncol = 2, scales = "free_y") +
  scale_color_manual(
    values = c("Amazon Basics" = "#0072B2", "Twin" = "#D55E00")
  ) +
  scale_x_datetime(
    date_breaks = "2 weeks",
    date_labels = "%b %d",
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(prefix = "$", accuracy = 1)
  ) +
  labs(
    title = "Seeing is believing: four pricing personalities",
    subtitle = "Daily listed prices for matched products; sale days are shaded in gold.",
    x = NULL,
    y = "Observed price (CAD)",
    color = NULL,
    caption = paste(
      "One final observation per product per day. Gold marks days when either listing was flagged on sale.",
      "Buy Box ownership is not available in the scrape; the twin spike is an observed listing-price change.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    panel.spacing = grid::unit(1.1, "lines"),
    strip.text = element_text(face = "bold", hjust = 0),
    plot.title = element_text(face = "bold", size = 16),
    plot.caption = element_text(hjust = 0, color = "grey35")
  )

ggsave(
  file.path(output_dir, "pricing_personalities.png"),
  plot = pricing_personalities,
  width = 11,
  height = 8,
  dpi = 300
)

car_cover_rows <- subset(figure_rows, pair_id == "car_cover")
car_cover_spans <- subset(sale_spans, pair_id == "car_cover")
car_cover_plot <- ggplot() +
  geom_rect(
    data = car_cover_spans,
    aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#F2D58A",
    alpha = 0.35
  ) +
  geom_line(
    data = car_cover_rows,
    aes(x = plot_date, y = price, color = brand, group = brand),
    linewidth = 1
  ) +
  geom_point(
    data = car_cover_rows,
    aes(x = plot_date, y = price, color = brand),
    size = 1.8
  ) +
  scale_color_manual(
    values = c("Amazon Basics" = "#0072B2", "Twin" = "#D55E00")
  ) +
  scale_x_datetime(
    date_breaks = "2 weeks",
    date_labels = "%b %d",
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(prefix = "$", accuracy = 1)
  ) +
  labs(
    title = "Amazon Basics reprices: car cover",
    subtitle = "Daily listed prices for one matched product pair; sale days are shaded in gold.",
    x = NULL,
    y = "Observed price (CAD)",
    color = NULL,
    caption = paste(
      "One final observation per product per day. Gold marks days when either listing was flagged on sale.",
      "This individual pair illustrates a price path; it does not establish an average pattern.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 18),
    plot.caption = element_text(hjust = 0, color = "grey35")
  )

ggsave(
  file.path(output_dir, "car_cover_repricing.png"),
  plot = car_cover_plot,
  width = 10,
  height = 5.8,
  dpi = 300
)

# ============ PILLAR 3: STRATEGIC INTERACTION & LEADER-FOLLOWER DYNAMICS ============
library(tidyverse)
library(fixest)
library(survival)

# ---- 3a. Panel & Lag Preparation ----
# Ensure daily/time-bucket alignment: pick the last observation per pair-brand-date
df_daily <- df %>%
  mutate(date = as_date(time_bucket)) %>%
  group_by(pair_id, is_basics, date) %>%
  slice_tail(n = 1) %>%
  ungroup()

# Verify that every pair has both Amazon Basics (is_basics == 1) and Twin (is_basics == 0)
bad_pairs <- df_daily %>%
  group_by(pair_id) %>%
  summarize(roles = n_distinct(is_basics), .groups = "drop") %>%
  filter(roles != 2)

if (nrow(bad_pairs) > 0) {
  stop("Pairs missing an Amazon Basics or a Twin series: ", paste(bad_pairs$pair_id, collapse = ", "))
}

# Create a complete calendar balanced panel per pair and brand
pair_calendar <- df_daily %>%
  group_by(pair_id) %>%
  reframe(date = seq(min(date), max(date), by = "day"))

df_panel <- pair_calendar %>%
  left_join(df_daily %>% select(pair_id, is_basics, date, price), by = c("pair_id", "date")) %>%
  arrange(pair_id, is_basics, date) %>%
  group_by(pair_id, is_basics) %>%
  mutate(dlnp = log(price) - log(lag(price))) %>%
  ungroup()

# Reshape wide so both AB (is_basics == 1) and Twin (is_basics == 0) changes sit side-by-side
pair_date_cal <- df_daily %>%
  group_by(pair_id) %>%
  reframe(date = seq(min(date), max(date), by = "day"))

df_wide <- pair_date_cal %>%
  left_join(df_panel %>% filter(is_basics == 1) %>% select(pair_id, date, d_ab = dlnp), by = c("pair_id", "date")) %>%
  left_join(df_panel %>% filter(is_basics == 0) %>% select(pair_id, date, d_tw = dlnp), by = c("pair_id", "date")) %>%
  arrange(pair_id, date)

# Generate positive/negative components and K lags (e.g., K = 5 days) for distributed-lag modeling
K <- 5
for (s in c("ab", "tw")) {
  df_wide[[paste0("d_", s, "_pos")]] <- pmax(df_wide[[paste0("d_", s)]], 0)
  df_wide[[paste0("d_", s, "_neg")]] <- pmin(df_wide[[paste0("d_", s)]], 0)
  for (k in 0:K) {
    for (suf in c("", "_pos", "_neg")) {
      src <- paste0("d_", s, suf)
      df_wide[[paste0("L", k, suf, "_", s)]] <- ave(df_wide[[src]], df_wide$pair_id, FUN = function(z) dplyr::lag(z, k))
    }
  }
}

# ---- 3b. Stacked Distributed-Lag Regression & Response Curves ----
make_stack <- function(w) {
  mk <- function(follower, leader, fab) {
    out <- tibble(pair_id = w$pair_id, date = w$date, follower_is_ab = fab, y = w[[paste0("d_", follower)]])
    for (k in 0:K) {
      out[[paste0("x_L",  k)]] <- w[[paste0("L", k, "_",      leader)]]
      out[[paste0("xp_L", k)]] <- w[[paste0("L", k, "_pos_", leader)]]
      out[[paste0("xn_L", k)]] <- w[[paste0("L", k, "_neg_", leader)]]
    }
    out
  }
  bind_rows(mk("ab", "tw", 1L), mk("tw", "ab", 0L)) %>%
    mutate(role_id = paste(pair_id, follower_is_ab), day_str = as.character(date))
}

stk <- make_stack(df_wide)

lag_terms <- paste0("x_L", 0:K)
fml_resp <- as.formula(paste("y ~", paste(c(lag_terms, paste0(lag_terms, ":follower_is_ab")), collapse = " + "),
                             "| role_id + day_str^follower_is_ab"))
m_resp <- feols(fml_resp, data = stk, cluster = ~pair_id)
response_table <- etable(m_resp, headers = c("Distributed Lag Response Model"))
response_brand_test <- fixest::wald(m_resp, keep = "follower_is_ab")
writeLines(
  c(
    capture.output(print(response_table)),
    "",
    sprintf(
      "Joint cross-brand response-profile test: F(%d, %d) = %.2f, p = %.3f.",
      response_brand_test$df1,
      response_brand_test$df2,
      response_brand_test$stat,
      response_brand_test$p
    ),
    "The null is that all six Amazon Basics-by-lag interactions are zero.",
    "This compares observed price responses; it cannot establish whether pricing was automated."
  ),
  file.path(output_dir, "strategic_response_regression.txt")
)
print(response_table)

# Helper function for linear combinations of coefficients
lincom <- function(m, terms, w = rep(1, length(terms))) {
  b <- coef(m)[terms]; V <- vcov(m)[terms, terms, drop = FALSE]
  est <- sum(w * b); se <- sqrt(drop(t(w) %T*% V %*% w)); dfree <- degrees_freedom(m, type = "t")
  tibble(est = est, se = se, lo = est - qt(.975, dfree) * se, hi = est + qt(.975, dfree) * se,
         p = 2 * pt(-abs(est / se), dfree))
}

# ---- 3c. Asymmetry (Response to Price Increases vs. Price Cuts) ----
fml_asym <- as.formula(paste("y ~",
  paste(c(paste0("xp_L", 0:K), paste0("xn_L", 0:K),
          paste0("xp_L", 0:K, ":follower_is_ab"), paste0("xn_L", 0:K, ":follower_is_ab")), collapse = " + "),
  "| role_id + day_str^follower_is_ab"))
m_asym <- feols(fml_asym, data = stk, cluster = ~pair_id)
asymmetry_table <- etable(m_asym, headers = c("Price Increase vs. Cut Response"))
asymmetry_brand_test <- fixest::wald(m_asym, keep = "follower_is_ab")
writeLines(
  c(
    capture.output(print(asymmetry_table)),
    "",
    sprintf(
      "Joint cross-brand directional-response test: F(%d, %d) = %.2f, p = %.3g.",
      asymmetry_brand_test$df1,
      asymmetry_brand_test$df2,
      asymmetry_brand_test$stat,
      asymmetry_brand_test$p
    ),
    "The null is that all twelve Amazon Basics-by-lag interactions for price increases and cuts are zero.",
    "This indicates different observed response profiles, not proof of algorithmic pricing."
  ),
  file.path(output_dir, "strategic_asymmetry_regression.txt")
)
print(asymmetry_table)

asymmetry_response_grid <- expand.grid(
  lag = 0:K,
  direction = c("Competitor price increase", "Competitor price cut"),
  responding_brand = c("Amazon Basics", "3P Twin"),
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
asymmetry_response_plot_data <- do.call(
  rbind,
  lapply(seq_len(nrow(asymmetry_response_grid)), function(i) {
    point <- asymmetry_response_grid[i, ]
    lag_prefix <- if (point$direction == "Competitor price increase") {
      "xp_L"
    } else {
      "xn_L"
    }
    base_term <- paste0(lag_prefix, point$lag)
    terms <- if (point$responding_brand == "Amazon Basics") {
      c(base_term, paste0(base_term, ":follower_is_ab"))
    } else {
      base_term
    }
    weights <- rep(1, length(terms))
    coefficients <- coef(m_asym)[terms]
    covariance <- vcov(m_asym)[terms, terms, drop = FALSE]
    estimate <- sum(weights * coefficients)
    standard_error <- sqrt(drop(t(weights) %*% covariance %*% weights))
    critical_value <- qt(
      0.975,
      fixest::degrees_freedom(m_asym, type = "t")
    )
    data.frame(
      lag = point$lag,
      direction = factor(
        point$direction,
        levels = c("Competitor price increase", "Competitor price cut")
      ),
      responding_brand = point$responding_brand,
      estimate = estimate,
      lower = estimate - critical_value * standard_error,
      upper = estimate + critical_value * standard_error
    )
  })
)
response_position <- position_dodge(width = 0.18)
response_comparison_plot <- ggplot(
  asymmetry_response_plot_data,
  aes(
    x = lag,
    y = estimate,
    color = responding_brand,
    group = responding_brand
  )
) +
  geom_hline(yintercept = 0, color = "grey55", linetype = "dashed") +
  geom_line(position = response_position, linewidth = 0.8) +
  geom_point(position = response_position, size = 2) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    position = response_position,
    width = 0.12
  ) +
  facet_wrap(~direction, nrow = 1) +
  scale_x_continuous(breaks = 0:K) +
  scale_color_manual(
    values = c("Amazon Basics" = "#0072B2", "3P Twin" = "#D55E00"),
    name = "Responding product"
  ) +
  labs(
    title = "Observed price responses after competitor price changes",
    subtitle = "Lag 0 is the same day; lags 1–5 are the following days.",
    x = "Days since competitor price change",
    y = "Follower price response to a 1% competitor move (%)",
    caption = stringr::str_wrap(sprintf(
      paste(
        "Points are lag-specific estimates; bars are 95%% CIs clustered by pair.",
        "Cross-brand signed-response test p = %.3f; increase/cut profile test p = %.3g.",
        "These associations do not establish automated pricing."
      ),
      response_brand_test$p,
      asymmetry_brand_test$p
    ), width = 115)
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.caption = element_text(hjust = 0)
  )
ggsave(
  file.path(output_dir, "strategic_response_comparison.png"),
  plot = response_comparison_plot,
  width = 10,
  height = 6,
  dpi = 300
)

# ---- 3d. Response Time (Survival Analysis & Kaplan-Meier Curves) ----
min_change <- 0.01 # 1% log price change threshold to trigger an event
max_wait   <- 7    # 7-day follow-up window

make_events <- function(w, leader, follower) {
  w %>%
    group_by(pair_id) %>%
    group_modify(function(g, key) {
      dl <- g[[paste0("d_", leader)]]; dfw <- g[[paste0("d_", follower)]]; n <- length(dl)
      idx <- which(!is.na(dl) & abs(dl) >= min_change)
      map_dfr(idx, function(i) {
        js <- seq_len(min(max_wait, n - i))
        if (length(js) == 0) return(NULL)
        fol <- dfw[i + js]
        hit <- which(!is.na(fol) & abs(fol) >= min_change)
        if (length(hit) > 0) return(tibble(date = g$date[i], time = js[hit[1]], event = 1L, trig = dl[i]))
        seen <- which(!is.na(fol))
        if (length(seen) == 0) return(NULL)
        tibble(date = g$date[i], time = js[max(seen)], event = 0L, trig = dl[i])
      })
    }) %>%
    ungroup()
}

ev_df <- bind_rows(
    make_events(df_wide, "tw", "ab") %>% mutate(follower_is_ab = 1L),
    make_events(df_wide, "ab", "tw") %>% mutate(follower_is_ab = 0L)
  ) %>%
  mutate(
    trig_abs  = abs(trig),
    trig_down = as.integer(trig < 0),
    trig_dir  = if_else(trig < 0, "Price cut", "Price increase"),
    follower  = if_else(follower_is_ab == 1, "Amazon Basics follows Twin", "Twin follows Amazon Basics")
  )

# Kaplan-Meier Survival Curves for Response Time
km_all <- survfit(Surv(time, event) ~ follower, data = ev_df)

km_tidy <- function(fit) {
  s <- if (is.null(fit$strata)) rep("all", length(fit$time)) else rep(names(fit$strata), fit$strata)
  tibble(time = fit$time, surv = fit$surv, lo = fit$lower, hi = fit$upper, strata = s) %>%
    group_by(strata) %>%
    group_modify(~ bind_rows(tibble(time = 0, surv = 1, lo = 1, hi = 1), .x)) %>%
    ungroup() %>%
    mutate(follower = str_match(strata, "follower=([^,]+)")[, 2])
}

col_follow <- c("Amazon Basics follows Twin" = "#d95f02", "Twin follows Amazon Basics" = "grey40")

km_plot <- ggplot(km_tidy(km_all), aes(x = time, y = 1 - surv, color = follower, fill = follower)) +
  geom_ribbon(aes(ymin = 1 - hi, ymax = 1 - lo), alpha = 0.15, color = NA) +
  geom_step(linewidth = 1) +
  scale_color_manual(values = col_follow) +
  scale_fill_manual(values = col_follow) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Time-to-Response Survival Curves",
    subtitle = "Cumulative share of products responding to competitor price changes",
    x = "Days after Competitor Price Change",
    y = "Share That Has Responded",
    color = NULL, fill = NULL
  )
ggsave(
  file.path(output_dir, "strategic_response_survival.png"),
  plot = km_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# Cox Proportional Hazards Model (testing response speed between Amazon Basics and twins)
cox_within <- coxph(Surv(time, event) ~ follower_is_ab + trig_abs + trig_down + strata(pair_id) + cluster(pair_id),
                    data = ev_df, ties = "efron")

cox_summary <- summary(cox_within)
writeLines(
  capture.output(print(cox_summary)),
  file.path(output_dir, "strategic_cox_model.txt")
)
print(cox_summary)