# <=============================================================================
# <=============================================================================
# <=============================================================================

# PROJECT TITLE:  FLASCHENPOST PRICE MONITORING
# CODE AUTHOR:    SENADIN
# DATE STARTED:   261201

# <=============================================================================
# <=============================================================================
# <=============================================================================

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 0) ESSENTIALS
# <-----------------------------------------------------------------------------
rm(list = ls())

pack =
  c("dplyr", "ggplot2", "openxlsx", "tidyr", "ggthemes", "scales",
    "xml2", "jsonlite", "digest", "httr2", "tibble")

# Install packages not yet installed
installed_pack = pack %in% rownames(installed.packages())
if (any(installed_pack == F)) {
  install.packages(pack[!installed_pack])
}

invisible(lapply(pack, library, character.only = T))
options(pillar.sigfig = 10)

# current date:
DATE = format(Sys.Date(), "%Y%m%d")

# R environment
readRenviron(".Renviron")

# Paths
repo_dir = path.expand(Sys.getenv("FP_REPO_DIR"))
store_dir = path.expand(Sys.getenv("FP_STORE_DIR"))
plot_dir = path.expand(Sys.getenv("FP_PLOT_DIR"))
output_dir = path.expand(Sys.getenv("FP_OUTPUT_DIR"))

# observation period
first_day = as.Date("2026-11-25")
last_day = as.Date("2026-12-01")
days = seq(first_day, last_day, by = "day")
warehouse_id = 36L
export_workbook = F

# functions
source(file.path(repo_dir, "R/versioned.R"))
source(file.path(repo_dir, "R/annotations.R"))
source(file.path(repo_dir, "R/remote.R"))
source(file.path(repo_dir, "R/recovery.R"))
source(file.path(repo_dir, "R/analysis_view.R"))
source(file.path(repo_dir, "R/coverage.R"))
source(file.path(repo_dir, "R/regional_price.R"))
source(file.path(repo_dir, "R/preparation_api.R"))

prep = fp_load_preparation(repo_dir)

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 1) DATA IMPORT
# <-----------------------------------------------------------------------------

history = fp_vs_history(store_dir)
supplements = fp_an_supplements(store_dir)
for (kind in c("commit", "supplement")) {
  ids = if (kind == "commit") names(history) else names(supplements)
  for (id in ids) {
    path = file.path(store_dir, "markers", paste0(kind, "s"),
      paste0(id, ".json"))
    marker = read_json(path, simplifyVector = T)
    expected = fp_rm_marker(store_dir, kind, id)
    fields = setdiff(names(expected), "files")
    stopifnot(identical(marker[fields], expected[fields]),
      identical(dim(marker$files), dim(expected$files)),
      all(marker$files == expected$files))
  }
}

daily_commits = bind_rows(lapply(names(history), \(id) {
  m = history[[id]]
  tibble(commit = id, date = as.Date(m$date), warehouse = m$warehouse_id,
    run_id = m$run_id, observations = m$n_products)
})) %>%
  filter(warehouse == warehouse_id, date %in% days) %>%
  arrange(date)
stopifnot(identical(format(daily_commits$date), format(days)))

# restore the product version and annotations effective on each day
raw_panel = fp_vs_restore(store_dir, format(first_day), format(last_day),
  warehouse_id)
stopifnot(nrow(raw_panel) == sum(daily_commits$observations),
  !anyDuplicated(raw_panel[c("daily_date", "sku")]))

# minimum order size is recorded in the archived API response only
order_rows = \(node) {
  if (!is.list(node)) return(NULL)
  if (is.character(node$sku) && length(node$sku) == 1L &&
      is.list(node$price) && !is.null(node$price$value$centAmount)) {
    cents = node$price$value$centAmount
    size = node$price$custom$fields$OrderPackageSize
    return(tibble(sku = node$sku, archive_cents = cents,
      order_package_size = if (length(size)) as.numeric(size) else NA_real_))
  }
  bind_rows(lapply(node, order_rows))
}
order_terms = bind_rows(lapply(seq_len(nrow(daily_commits)), \(i) {
  day = daily_commits[i, ]
  commit_dir = file.path(store_dir, "commits", day$commit)
  receipt = read_json(file.path(commit_dir, "origin_receipt.json"))
  stopifnot(receipt$run_id == day$run_id,
    isTRUE(receipt$coverage_assessment$passed),
    receipt$proof_status == "inventory_proof_passed" ||
      identical(receipt$reassessment$mode, "manual_offline_reassessment"))
  run_dir = file.path(store_dir, "runs", format(day$date),
    paste0("w", warehouse_id), sub(".*_", "", day$run_id))
  manifest_hash = fp_vs_hash(file.path(commit_dir, "manifest.json"))
  checkpoints = list.files(run_dir, "^capture_[0-9a-f]{64}[.]rds$",
    full.names = T)
  matching = Filter(\(path) {
    x = readRDS(path)
    identical(x$id, day$commit) && identical(x$run_id, day$run_id) &&
      identical(x$marker$manifest_sha256, manifest_hash)
  }, checkpoints)
  stopifnot(length(matching) == 1L, fp_vs_hash(matching) ==
    sub("^capture_(.*)[.]rds$", "\\1", basename(matching)))
  capture = readRDS(matching)
  responses = file.path(run_dir, "responses",
    sprintf("%04d.rds", capture$raw$seq))
  bind_rows(lapply(seq_along(responses), \(j) {
    record = readRDS(responses[j])
    stopifnot(fp_rc_raw_hash(record$body) == capture$raw$sha256[j])
    order_rows(fromJSON(record$body, simplifyVector = F))
  })) %>%
    distinct() %>%
    mutate(daily_date = format(day$date))
}))

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 2) DATA PREPARATION
# <-----------------------------------------------------------------------------

product_panel = fp_apply_annotations(raw_panel, repo_dir) %>%
  fp_rp_prepare() %>%
  left_join(order_terms, by = c("daily_date", "sku"),
    relationship = "one-to-one") %>%
  mutate(date = as.Date(daily_date))
stopifnot(!anyNA(product_panel$archive_cents),
  all(product_panel$price_cents == product_panel$archive_cents))

# apply classification, quality and availability gates, including ABV > 0.5%
product_panel = prep$fp_price_readiness(product_panel, "available_only")
density = prep$fp_classifier(prep$collector)$env$ETHANOL_DENSITY_G_ML
product_panel$base_price_conflict = F
for (day in format(days)) {
  at = product_panel$daily_date == day
  suppressed = fp_cv_suppressed_price_skus(store_dir, day, warehouse_id)
  checked = fp_cv_ethanol_price(product_panel[at, ], suppressed, density)
  product_panel$base_price_conflict[at] = checked$price_metrics_suppressed
}
category_labels = setNames(c("Beer", "Wine", "Sparkling wine", "Spirits",
  "Intermediate products ≤15% ABV", "Intermediate products >15% ABV",
  "Alcopops"), prep$classifier_levels(product_panel))
no_category = "No assigned price category"
category_levels = c(unname(category_labels), no_category, "Total")
product_panel = product_panel %>%
  mutate(
    main_eligible = price_eligible_primary & !base_price_conflict,
    category = coalesce(unname(category_labels[price_category]), no_category)
  ) %>%
  arrange(sku, date) %>%
  group_by(sku) %>%
  mutate(sku_category = last(category)) %>%
  ungroup()
main_panel = filter(product_panel, main_eligible)

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 3) PRODUCT ASSORTMENT
# <-----------------------------------------------------------------------------

# assign weekly unique SKUs to their last observed category
table_assortment = product_panel %>%
  group_by(sku_category) %>%
  summarise(unique_skus = n_distinct(sku), .groups = "drop") %>%
  rename(category = sku_category) %>%
  full_join(product_panel %>%
    group_by(category) %>%
    summarise(mean_daily_skus = n() / length(days),
      latest_skus = sum(date == last_day), .groups = "drop"),
    by = "category") %>%
  bind_rows(summarise(product_panel, category = "Total",
    unique_skus = n_distinct(sku), mean_daily_skus = n() / length(days),
    latest_skus = sum(date == last_day))) %>%
  complete(category = category_levels,
    fill = list(unique_skus = 0L, mean_daily_skus = 0, latest_skus = 0L)) %>%
  arrange(match(category, category_levels))

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 4) PRICE CHANGES
# <-----------------------------------------------------------------------------

price_comparisons = main_panel %>%
  arrange(sku, date) %>%
  group_by(sku) %>%
  mutate(
    previous_date = lag(date),
    previous_cents = lag(price_cents),
    same_sale_unit = fp_rp_same(product_key, lag(product_key)) &
      fp_rp_same(pack_count, lag(pack_count)) &
      fp_rp_same(unit_volume_l, lag(unit_volume_l)) &
      fp_rp_same(total_volume_l, lag(total_volume_l)) &
      fp_rp_same(container_type, lag(container_type)) &
      fp_rp_same(order_package_size, lag(order_package_size)),
    same_abv = fp_rp_same(alcohol_content, lag(alcohol_content))
  ) %>%
  ungroup() %>%
  filter(date - previous_date == 1, same_sale_unit, same_abv) %>%
  transmute(sku, category = sku_category, previous_date, date,
    previous_cents, price_cents, change_cents = price_cents - previous_cents)

table_price_changes = price_comparisons %>%
  bind_rows(mutate(price_comparisons, category = "Total")) %>%
  group_by(category) %>%
  summarise(comparable_skus = n_distinct(sku),
    changed_skus = n_distinct(sku[change_cents != 0]),
    share_changed = changed_skus / comparable_skus,
    increases = sum(change_cents > 0),
    decreases = sum(change_cents < 0), .groups = "drop") %>%
  tidyr::complete(category = category_levels, fill = list(
    comparable_skus = 0L, changed_skus = 0L, increases = 0L, decreases = 0L
  )) %>%
  arrange(match(category, category_levels))

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 5) PRICE DISTRIBUTION
# <-----------------------------------------------------------------------------

latest_main = main_panel %>%
  filter(date == last_day) %>%
  mutate(ethanol_grams = total_volume_l * 1000 * alcohol_content / 100 *
    density, recalculated_price_10g = price_eur * 10 / ethanol_grams)
stopifnot(isTRUE(all.equal(density, 0.789)),
  isTRUE(all.equal(latest_main$recalculated_price_10g,
    latest_main$price_eur_per_10g, tolerance = 1e-12)))

table_price_distribution = latest_main %>%
  bind_rows(mutate(latest_main, category = "Total")) %>%
  group_by(category) %>%
  summarise(
    n = n(),
    minimum = min(price_eur_per_10g),
    p05 = quantile(price_eur_per_10g, 0.05, names = F),
    p25 = quantile(price_eur_per_10g, 0.25, names = F),
    median = median(price_eur_per_10g),
    mean = mean(price_eur_per_10g),
    sd = sd(price_eur_per_10g),
    p75 = quantile(price_eur_per_10g, 0.75, names = F),
    p95 = quantile(price_eur_per_10g, 0.95, names = F),
    maximum = max(price_eur_per_10g),
    .groups = "drop"
  ) %>%
  tidyr::complete(category = category_levels, fill = list(n = 0L)) %>%
  arrange(match(category, category_levels))

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 6) VISUALISATION
# <-----------------------------------------------------------------------------

plot_data = latest_main %>%
  group_by(category) %>%
  mutate(sample_n = n(), cumulative = cume_dist(price_eur_per_10g)) %>%
  ungroup() %>%
  mutate(category = factor(category, levels = rev(category_levels)))
colors = setNames(
  c("#287D7A", "#96513D", "#B07916", "#425D8B", "#795977", 
    "#55734F", "#805F3B"), unname(category_labels))

plot_boxplot = ggplot(plot_data, aes(price_eur_per_10g, category)) +
  geom_boxplot(data = filter(plot_data, sample_n > 5), aes(fill = category),
    orientation = "y") +
  geom_point(data = filter(plot_data, sample_n <= 5), aes(color = category),
    position = position_jitter(width = 0, height = 0.15, seed = 1)) +
  scale_y_discrete(limits = rev(category_levels[category_levels %in%
    plot_data$category])) +
  scale_fill_manual(values = colors) +
  scale_color_manual(values = colors) +
  labs(x = "EUR per 10 g of pure alcohol", y = NULL,
    subtitle = paste(format(last_day), "· Main price sample"),
    caption = "Categories with five or fewer SKUs show individual prices.") +
  theme_gdocs() +
  theme(legend.position = "none")

plot_ecdf = ggplot(plot_data, aes(price_eur_per_10g, color = category)) +
  stat_ecdf(pad = F) +
  geom_point(data = filter(plot_data, sample_n <= 5), aes(y = cumulative)) +
  facet_wrap(vars(category), ncol = 3) +
  scale_x_log10() +
  scale_y_continuous(labels = label_percent()) +
  scale_color_manual(values = colors) +
  labs(x = "EUR per 10 g of pure alcohol (log scale)",
    y = "Share of SKUs at or below price",
    subtitle = paste(format(last_day), "· Main price sample")) +
  ggthemes::theme_gdocs() +
  theme(legend.position = "none")

if (interactive()) print(plot_boxplot)
if (interactive()) print(plot_ecdf)

# ggsave(file.path(plot_dir, "boxplots.svg"), plot_boxplot, width = 10, height = 6)
# ggsave(file.path(plot_dir, "ecdf.svg"), plot_ecdf, width = 12, height = 8)

# combined empirical cumulative distribution functions
plot_ecdf_combined =
  ggplot(plot_data, aes(x = price_eur_per_10g, color = category)) +
  stat_ecdf(pad = T, linewidth = 1) +
  scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 4, 8)) +
  scale_y_continuous(
    breaks = seq(0, 1, 0.2), labels = label_percent()) +
  scale_color_manual(values = colors, breaks = unname(category_labels)) +
  labs(
    x = "EUR per 10 g of pure alcohol (log scale)",
    y = "Share of SKUs at or below price",
    color = NULL,
    subtitle = paste(format(last_day), "· Main price sample")) +
  theme_gdocs() +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 2)); plot_ecdf_combined

ggsave(file.path(plot_dir, "ecdf_combined.svg"),
  plot_ecdf_combined, width = 10, height = 6)

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 7) EXPORT
# <-----------------------------------------------------------------------------

# prepare tables for export
sheets =
  list(
    "Product assortment" = setNames(
      table_assortment,
      c("Price category", "Unique SKUs", "Mean SKUs per day", "Last day")
    ),
    "Price changes" = setNames(
      table_price_changes %>%
        mutate(share_changed = share_changed * 100),
      c("Price category", "Comparable SKUs", "Changed SKUs",
        "Share changed (%)", "Increase events", "Decrease events")
    ),
    "Price distribution" = setNames(
      table_price_distribution,
      c("Price category", "N", "Minimum", "P5", "P25", "Median",
        "Mean", "SD", "P75", "P95", "Maximum")
    )
  )

# Filename
filename = paste0(
  "Flaschenpost_",
  format(first_day, "%Y%m%d"), "_",
  format(last_day, "%Y%m%d"), ".xlsx"
)

# Export tables
write.xlsx(
  sheets,
  file = file.path(output_dir, filename),
  colWidths = "auto",
  firstRow = T,
  overwrite = T
)

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 8) PRODUCT CLASSIFICATION REVIEW
# <-----------------------------------------------------------------------------

# Select the latest observation of each SKU
table_products =
  product_panel %>%
  group_by(sku) %>%
  mutate(
    first_observed = min(date),
    last_observed = max(date),
    observed_days = n_distinct(date)) %>%
  slice_max(date, n = 1, with_ties = F) %>%
  ungroup() %>%
  mutate(
    observed_on_last_day = last_observed == last_day,
    proposed_category = NA_character_,
    review_comment = NA_character_) %>%
  select(
    sku, product_name,
    any_of(c("designation_raw", "retailer_category")), category, category_state,
    any_of(c("product_type", "refinement_decision", "project_status")),
    alcohol_content, total_volume_l, price_eur,price_eur_per_10g, available,
    main_eligible, first_observed, last_observed, observed_days,
    observed_on_last_day, proposed_category, review_comment) %>%
  arrange(category != no_category, category, product_name)

# Review product list
View(table_products)

# Verify that each SKU occurs only once
stopifnot(
  !anyDuplicated(table_products$sku),
  nrow(table_products) == n_distinct(product_panel$sku)
)

# Export product list
write.xlsx(
  table_products,
  file = file.path(output_dir, paste0("Flaschenpost_Products_", DATE,
    ".xlsx")),
  colWidths = "auto",
  firstRow = T,
  withFilter = T,
  overwrite = T
)
