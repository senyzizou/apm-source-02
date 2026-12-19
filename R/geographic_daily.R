# <=============================================================================
# <=============================================================================
# <=============================================================================

# PROJECT TITLE:  ALCOHOL PRICE MONITORING
# CODE AUTHOR:    SENADIN
# DATE STARTED:   261213

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 1) PRIVATE REFERENCES AND WAREHOUSE BINDING
# <-----------------------------------------------------------------------------

fp_geo_references = \(ids, source = Sys.getenv("FP_REGIONAL_SITES")) {
  sites = jsonlite::fromJSON(source)
  fields = c("site_id", "historical_warehouse_id", "warehouse_id",
    "gisd_score", "gisd_quintile", "gisd_year")
  stopifnot(is.data.frame(sites), all(fields %in% names(sites)),
    !anyDuplicated(sites$site_id), nrow(sites) == length(ids),
    setequal(sites$historical_warehouse_id, ids),
    is.numeric(sites$gisd_score), all(is.finite(sites$gisd_score)),
    all(sites$gisd_quintile %in% 1:5), all(!is.na(sites$gisd_year)))
  invisible(vapply(sites$site_id, fp_geo_slug, ""))
  stopifnot(all(!is.na(vapply(as.list(sites$warehouse_id),
    fp_rg_warehouse, 1L))))
  copy = sites
  copy$warehouse_id = copy$historical_warehouse_id
  fp_rg_sites(ids, jsonlite::toJSON(copy, digits = NA))
  sites
}

fp_geo_reassign = \(mw, cfg, previous, actual) {
  if (previous != actual) {
    ids = rp_mw_ids(mw)
    stopifnot(previous %in% ids)
    mw$warehouses = mw$warehouses[ids != actual]
    index = match(previous, rp_mw_ids(mw))
    mw$warehouses[[index]]$warehouse_id = actual
    if (previous == as.integer(mw$reference_warehouse_id)) {
      mw$warehouses[[index]]$category_set = "baseline_reviewed"
      mw$warehouses[[index]]$first_baseline_approved = T
    }
    key = paste0("w", actual)
    old = paste0("w", previous)
    cfg$warehouses[[key]] = cfg$warehouses[[old]]
    cfg$warehouses[[key]]$warehouse_id = actual
    cfg$warehouses[[old]] = NULL
  }
  list(mw = mw, cfg = cfg)
}

fp_geo_bind = \(site, expected, pace, work, register, browser) {
  bind = \(id) {
    site$warehouse_id = id
    tryCatch(fp_rg_open(site, pace, work, register, browser, guard = T),
      fp_address_unconfirmed = identity)
  }
  first = bind(expected)
  if (is.function(first)) return(list(request = first, warehouse_id = expected))
  actual = first$actual_warehouse
  if (!identical(first$stage, "warehouse_id") || is.na(actual)) stop(first)
  second = bind(actual)
  if (!is.function(second)) stop(second)
  list(request = second, warehouse_id = actual)
}

fp_geo_prior = \(transport, date, site) {
  days = fp_rm_children(transport, paste0(fp_geo_base, "/days"))
  days = sort(days[days < date & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", days)],
    decreasing = T)
  for (day in days) {
    row = fp_rc_get(transport, fp_geo_receipt_path(day, site$site_id))
    if (!identical(row$status, "verified")) next
    fp_geo_check_reference(row$site, site)
    return(row$warehouse_id)
  }
  as.integer(site$warehouse_id)
}

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 2) SITE-DAY COLLECTION UNDER THE STANDARD WRITER LOCK
# <-----------------------------------------------------------------------------

# Fresh evidence is required for disagreements between retailer list reads.
# Do not promote mixed or other validation failures to eligible retries.
fp_geo_retryable_validation = \(result) {
  allowed = c("list_unstable_between_fetches", "sku_conflict_between_lists")
  identical(result$status, "blocked_collector") &&
    !length(result$failed) && is.character(result$blocking) &&
    length(result$blocking) > 0L && all(result$blocking %in% allowed)
}

fp_geo_site_day = \(root, fp, mw, cfg, auto, site, date, transport, work,
  pace, register, browser, clock, capture_run) {
  id = site$site_id
  receipt_path = fp_geo_receipt_path(date, id)
  saved = fp_rc_get(transport, receipt_path)
  store = tempfile("site-store-", tmpdir = work)
  on.exit(unlink(store, recursive = T), add = T)
  if (!is.null(saved)) {
    fp_geo_check_reference(saved$site, site)
    return(fp_geo_restore_site(transport, date, id, store))
  }
  claims = paste0(fp_geo_base, "/claims/", date)
  path = paste0(claims, "/", id, ".rds")
  claim = fp_rc_get(transport, path)
  prior = fp_geo_prior(transport, date, site)
  branch = fp_geo_series(transport, id)
  destination = if (identical(claim$archive, "site")) branch else transport
  # A crash after publication can be recovered without contacting the retailer.
  if (!is.null(claim)) {
    fp_geo_check_reference(claim$site, site)
    fp_rm_restore(destination, store)
    if (!is.null(fp_vs_find_commit(store, date, claim$warehouse_id))) {
      return(fp_geo_finish(transport, destination, store, site,
        date, claim, receipt_path, root))
    }
    unlink(store, recursive = T)
  }
  attempts = paste0(fp_geo_base, "/attempts/", date, "/", id)
  issued = grep("^a[0-9]{2}[.]rds$", fp_rm_children(transport, attempts),
    value = T)
  cap = auto$limits$max_attempts_per_warehouse_per_day
  if (length(issued) >= cap) return(NULL)
  attempt = sprintf("%s/a%02d.rds", attempts, length(issued) + 1L)
  fp_geo_put(transport, attempt, list(started_at = clock()))
  expected = if (is.null(claim)) prior else claim$warehouse_id
  bound = tryCatch(fp_geo_bind(site, expected, pace, work, register, browser),
    fp_address_unconfirmed = identity)
  if (inherits(bound, "fp_address_unconfirmed")) {
    fp_geo_put(transport, sub("[.]rds$", "-rejected.rds", attempt),
      list(stage = bound$stage, http_status = bound$http_status,
        expected_warehouse_id = expected,
        actual_warehouse_id = bound$actual_warehouse))
    return(NULL)
  }
  on.exit(attr(bound$request, "close")(), add = T)
  actual = bound$warehouse_id
  if (!is.null(claim) && claim$warehouse_id != actual) {
    fp_geo_put(transport, sub("[.]rds$", "-rejected.rds", attempt),
      list(stage = "same_day_warehouse_changed",
        expected_warehouse_id = claim$warehouse_id,
        actual_warehouse_id = actual))
    return(NULL)
  }
  if (is.null(claim)) {
    files = fp_rm_children(transport, claims)
    duplicate = any(vapply(files, \(file) {
      other = fp_rc_get(transport, paste0(claims, "/", file))
      identical(other$warehouse_id, actual) && identical(other$archive, "main")
    }, logical(1)))
    if (!duplicate) {
      existing = tempfile("main-check-", tmpdir = work)
      fp_rm_restore(transport, existing)
      duplicate = !is.null(fp_vs_find_commit(existing, date, actual))
      unlink(existing, recursive = T)
    }
    seeded = !is.null(fp_rc_get(branch, paste0(fp_rm_base, "/seed.rds")))
    if (duplicate || seeded) {
      fp_geo_seed(transport, branch, date, work)
      destination = branch
    }
    claim = list(warehouse_id = actual, prior_warehouse_id = prior,
      archive = if (duplicate || seeded) "site" else "main",
      site = as.list(site))
    fp_geo_put(transport, path, claim)
  }
  release = fp_geo_reassign(mw, cfg, site$historical_warehouse_id, actual)
  auto$warehouse_order = list(actual)
  factory = \(wid) {
    stopifnot(identical(wid, actual))
    request = bound$request
    # The outer site run closes the cart after final verification.
    attr(request, "close") = NULL
    request
  }
  retry = new.env(parent = emptyenv())
  retry$eligible = F
  guarded = \(..., sleep) {
    result = capture_run(..., sleep = sleep)
    if (identical(sleep, Sys.sleep)) {
      retry$eligible = fp_geo_retryable_validation(result)
      if (result$status %in% c("committed", "already_committed")) {
        attr(bound$request, "verify")()
      }
    }
    result
  }
  result = fp_dy_run_day(root, fp, release$mw, release$cfg, auto, store, work,
    destination, now = clock(), clock = clock, address_factory = factory,
    capture_run = guarded, only = actual, current_only = T,
    with_lock = \(transport, work) work())
  if (!identical(result$status, "complete")) {
    if (retry$eligible && length(issued) + 1L < cap)
      return(structure(list(), class = "fp_geo_retryable_site"))
    return(NULL)
  }
  fp_geo_finish(transport, destination, store, site, date, claim,
    receipt_path, root)
}

fp_geo_finish = \(transport, destination, store, site, date, claim,
  receipt_path, root) {
  actual = claim$warehouse_id
  checked = fp_geo_checkpoint(destination, store, date, site$site_id, actual)
  summary = fp_dy_summary(store, date, root)
  summary = summary[summary$warehouse_id == actual, , drop = F]
  stopifnot(nrow(summary) == 1L, summary$commit == checked$commit)
  receipt = c(checked, list(site = as.list(site), status = "verified",
    archive = claim$archive, prior_warehouse_id = claim$prior_warehouse_id,
    warehouse_changed = actual != claim$prior_warehouse_id,
    product_count = summary$skus, availability = summary$available,
    main_analysis = summary$main_analysis,
    sensitivity_analysis = summary$sensitivity_analysis))
  fp_geo_put(transport, receipt_path, receipt)
  receipt
}

fp_geo_run = \(root, fp, mw, cfg, auto, sites, work, transport, only = NULL,
  clock = Sys.time, browser = fp_rg_browser,
  capture_run = fp_lr_run_warehouse) {
  date = fp_dy_today(auto, clock())
  stopifnot(fp_dy_authorized(auto, date), isTRUE(auto$verify_addresses),
    is.null(only) || only %in% sites$site_id)
  fp_rm_with_lock(transport, \() {
    archive = fp_geo_cache(transport, work)
    pace = fp_rg_pacer(cfg$min_request_interval_seconds)
    cart = new.env(parent = emptyenv())
    cart$ids = character()
    register = \(id) {
      if (id %in% cart$ids) return(F)
      cart$ids = c(cart$ids, id)
      T
    }
    block = paste0(fp_geo_base, "/access/", date, ".rds")
    if (!is.null(fp_rc_get(archive, block))) {
      stop("A retailer access block is recorded for this day.")
    }
    done = character()
    retry = integer()
    selected = if (is.null(only)) seq_len(nrow(sites)) else
      which(sites$site_id == only)
    collect = \(i) {
      stopifnot(identical(fp_dy_today(auto, clock()), date))
      site = sites[i, , drop = F]
      tryCatch(fp_geo_site_day(root, fp, mw, cfg, auto, site, date,
        archive, work, pace, register, browser, clock, capture_run),
        fp_access_blocked = \(e) {
          fp_geo_put(archive, block, list(date = date, http_status = e$code))
          stop(e)
        }, fp_browser_connection_failure = \(e) {
          cat("Local browser connection lost; bounded site retry.\n")
          structure(list(), class = "fp_geo_retryable_site")
        })
    }
    for (i in selected) {
      verified = collect(i)
      if (inherits(verified, "fp_geo_retryable_site")) {
        retry = c(retry, i)
      } else if (!is.null(verified)) done = c(done, sites$site_id[i])
    }
    # Finish all other sites first. One fresh capture per eligible site,
    # subject to both existing attempt caps and the same retailer pacing.
    if (length(retry)) cat("Retrying eligible sites:", length(retry), "\n")
    for (i in retry) {
      verified = collect(i)
      if (!is.null(verified) && !inherits(verified, "fp_geo_retryable_site"))
        done = c(done, sites$site_id[i])
    }
    rows = lapply(sites$site_id, \(id) fp_rc_get(archive,
      fp_geo_receipt_path(date, id)))
    ready = Filter(\(row) identical(row$status, "verified"), rows)
    groups = split(vapply(ready, \(row) row$site_id, ""),
      vapply(ready, \(row) row$warehouse_id, 1L))
    complete = length(ready) == nrow(sites)
    summary = list(date = date, planned = nrow(sites),
      collected = length(ready), warehouses = length(groups),
      incomplete = nrow(sites) - length(ready),
      warehouse_changes = sum(vapply(ready, \(row) row$warehouse_changed, T)),
      overlaps = groups[lengths(groups) > 1L], complete = complete)
    if (complete) fp_geo_put(archive,
      paste0(fp_geo_base, "/days/", date, "/summary.rds"), summary)
    success = if (is.null(only)) complete else only %in% done
    list(status = if (success) "complete" else "incomplete", summary = summary)
  })
}
