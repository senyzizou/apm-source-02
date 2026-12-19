# <=============================================================================
# <=============================================================================
# <=============================================================================

# PROJECT TITLE:  ALCOHOL PRICE MONITORING
# CODE AUTHOR:    SENADIN
# DATE STARTED:   261213

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 0) ESSENTIALS
# <-----------------------------------------------------------------------------

source("scripts/bootstrap.R")
root = normalizePath(".")
cfg = load_regional(root)
fp = fp_load_preparation(root)
mw = rp_mw_load(root)
source("tests/helpers_remote.R")

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 1) SYNTHETIC CLOUD COLLECTION, OVERLAP AND RESUME
# <-----------------------------------------------------------------------------

local({
  work = tempfile("test_geo_", tmpdir = root)
  stopifnot(dir.create(work, mode = "0700"))
  on.exit(unlink(work, recursive = T))
  remote = mock_remote(file.path(work, "dav"))
  seed = file.path(work, "seed")
  fp_vs_init(seed)
  stopifnot(put_day(seed, "2026-11-24", "synthetic-baseline") == "committed")
  fp_rm_publish_store(remote, seed)
  cfg$live_authorized = T
  cfg$terms_cleared = T
  auto = fp_dy_config(root, get = \(key) "")
  auto$enabled = T
  auto$authorization = list(valid_from = "2026-11-25",
    valid_until = "2026-12-02")
  sites = data.frame(site_id = c("test-north", "test-south"),
    warehouse_id = c(36L, 11L), historical_warehouse_id = c(36L, 11L),
    street = c("Synthetische Straße", "Testweg"), house_number = c("1", "2"),
    city = c("Testort Nord", "Testort Süd"), postal_code = c("00001", "00002"),
    latitude = c(52.123456, 51.123456), longitude = c(10.123456, 9.123456),
    gisd_score = c(.12345, .23456), gisd_quintile = c(1L, 2L),
    gisd_year = c(2023L, 2023L))
  stopifnot(identical(fp_geo_references(c(36L, 11L),
    jsonlite::toJSON(sites, digits = NA))$site_id, sites$site_id))
  incomplete = sites[names(sites) != "warehouse_id"]
  stopifnot(inherits(try(fp_geo_references(c(36L, 11L),
    jsonlite::toJSON(incomplete, digits = NA)), silent = T), "try-error"))
  fake = new.env(parent = emptyenv())
  fake$carts = 0L
  fake$products = 0L
  fake$change = F
  fake$blocked = F
  fake$start_failure = F
  fake$disconnects = 0L
  fake$blockers = list()
  fake$now = as.POSIXct("2026-11-25 09:15:00", tz = "UTC")
  browser = \(pace, directory) {
    if (fake$start_failure)
      fp_rg_local_setup("chrome_launch", stop("Synthetic local failure."))
    fake$carts = fake$carts + 1L
    cart = paste0("synthetic-", fake$carts)
    request = \(path, cart_id = NULL, payload = NULL) {
      if (fake$blocked) {
        stop(errorCondition("Synthetic HTTP block.", code = 429L,
          class = "fp_access_blocked"))
      }
      if (startsWith(path, fp_rg_area)) {
        return(list(status = 200L, body = "true"))
      }
      if (identical(path, fp_rg_cart)) {
        address = payload$actions[[1L]]$address
        wid = if (fake$change && !is.null(cart_id)) 55L else 42L
        cart_data = list(id = cart, shippingAddress = address,
          custom = list(fields = list(RecentlyUsedWarehouseId = wid)),
          lineItems = list())
        return(list(status = 200L, body = jsonlite::toJSON(cart_data,
          auto_unbox = T)))
      }
      stopifnot(cart_id == cart, grepl("/warehouse/42", path, fixed = T))
      fake$products = fake$products + 1L
      if (fake$disconnects > 0L) {
        fake$disconnects = fake$disconnects - 1L
        fp_rg_require_connection(\() F)
      }
      list(status = 200L, body = "{}")
    }
    list(request = request, close = \() invisible(NULL))
  }
  capture_run = \(root, fp, release, cfg, wid, date, store, out,
    transport, clock, sleep, run_id) {
    raw = file.path(out, "raw")
    url = paste0(fp_rg_origin, "/php-product-api/v1/category/warehouse/", wid)
    answer = transport(url, list(), list(warehouse_id = wid))
    stopifnot(answer$status == 200L, dir.create(raw))
    file = file.path(raw, "0001_category.json")
    writeBin(charToRaw(answer$body), file)
    if (identical(sleep, Sys.sleep) && length(fake$blockers)) {
      blocking = fake$blockers[[1L]]
      fake$blockers = fake$blockers[-1L]
      if (length(blocking))
        return(list(status = "blocked_collector", blocking = blocking))
    }
    list(status = put_day(store, date, run_id, wid = wid), raw_dir = raw,
      calls = data.frame(seq = 1L, sha256 = fp_vs_hash(file),
        at = format(clock(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
  }
  run = \(only = NULL) fp_geo_run(root, fp, mw, cfg, auto, sites, work,
    remote, only = only, clock = \() fake$now, browser = browser,
    capture_run = capture_run)
  first = run("test-north")
  stopifnot(first$status == "complete", !first$summary$complete,
    fake$products == 1L)
  second = run()
  stopifnot(second$status == "complete", fake$products == 2L,
    second$summary$warehouses == 1L, second$summary$warehouse_changes == 2L,
    setequal(second$summary$overlaps[["42"]], sites$site_id))
  stopifnot(run()$status == "complete", fake$products == 2L)
  stopifnot(fp_geo_restore_site(remote, "2026-11-25", "test-south",
    file.path(work, "checked"))$archive == "site")
  north = sites[1L, , drop = F]
  panel = fp_geo_panel(remote, "2026-11-25", north,
    file.path(work, "panel"))
  stopifnot(nrow(panel) > 0L, all(panel$site_id == "test-north"))
  altered = north
  altered$house_number = "3"
  stopifnot(inherits(try(fp_geo_panel(remote, "2026-11-25", altered,
    file.path(work, "wrong-site")), silent = T), "try-error"))
  prior = fp_rc_get(remote, fp_geo_receipt_path("2026-11-25", "test-north"))
  prior$site_id = NULL
  no_cloud_receipt = \(method, path, input = NULL, output = NULL) {
    if (path == fp_geo_receipt_path("2026-11-25", "test-north")) return(404L)
    remote(method, path, input, output)
  }
  stopifnot(identical(panel, fp_geo_panel(no_cloud_receipt, "2026-11-25",
    north, file.path(work, "local-panel"), local_receipt = prior)))
  prior_south = fp_rc_get(remote,
    fp_geo_receipt_path("2026-11-25", "test-south"))
  no_receipts = \(method, path, input = NULL, output = NULL) {
    if (startsWith(path, paste0(fp_geo_base, "/days/"))) return(404L)
    remote(method, path, input, output)
  }
  south = fp_geo_panel(no_receipts, "2026-11-25", sites[2L, , drop = F],
    file.path(work, "local-branch"), local_receipt = prior_south,
    local_site_transport = fp_geo_series(remote, "test-south"))
  stopifnot(all(south$site_id == "test-south"))
  prior$manifest_sha256 = paste(rep("0", 64L), collapse = "")
  stopifnot(inherits(try(fp_geo_panel(no_cloud_receipt, "2026-11-25", north,
    file.path(work, "bad-local"), local_receipt = prior), silent = T),
    "try-error"))

  fake$now = fake$now + 86400
  fake$change = T
  rejected = run("test-north")
  stopifnot(rejected$status == "incomplete",
    is.null(fp_rc_get(remote, fp_geo_receipt_path("2026-11-26", "test-north"))))
  dir = paste0(fp_rm_base, "/runs/2026-11-26/w42/a01/rejected.rds")
  reason = fp_rc_get(remote, dir)
  stopifnot(identical(reason$stage, "cart_recheck_warehouse"),
    identical(reason$expected_warehouse_id, 42L),
    identical(reason$actual_warehouse_id, 55L))
  fake$change = F
  stopifnot(run("test-north")$status == "complete")
  fake$blocked = T
  failed = tryCatch(run("test-south"), fp_access_blocked = identity)
  stopifnot(inherits(failed, "fp_access_blocked"))
  carts = fake$carts
  stopifnot(inherits(try(run(), silent = T), "try-error"),
    fake$carts == carts)
  # A local startup failure cannot consume retailer requests or invalidate
  # previously sealed sites. Only a confirmed free lock permits a resume.
  fake$now = fake$now + 86400
  fake$blocked = F
  stopifnot(run("test-north")$status == "complete")
  saved = fp_rc_get(remote,
    fp_geo_receipt_path("2026-11-27", "test-north"))
  fake$start_failure = T
  carts = fake$carts
  products = fake$products
  failure = tryCatch(run(), fp_browser_start_failure = identity)
  stopifnot(inherits(failure, "fp_browser_start_failure"),
    identical(failure$phase, "chrome_launch"),
    fp_dy_browser_resume(failure, remote),
    !fp_dy_browser_resume(failure, \(...) 207L),
    !fp_dy_browser_resume(failure, \(...) 503L),
    !fp_dy_browser_resume(failure, \(...) stop("Synthetic DAV failure.")),
    !fp_dy_browser_resume(simpleError("Unexpected error."), remote),
    fake$carts == carts, fake$products == products,
    identical(saved, fp_rc_get(remote,
      fp_geo_receipt_path("2026-11-27", "test-north"))),
    is.null(fp_rc_get(remote,
      fp_geo_receipt_path("2026-11-27", "test-south"))))
  blocked = tryCatch(fp_rg_local_setup("chrome_launch",
    stop(errorCondition("Synthetic HTTP block.", code = 429L,
      class = "fp_access_blocked"))), fp_access_blocked = identity)
  stopifnot(inherits(blocked, "fp_access_blocked"),
    !fp_dy_browser_resume(blocked, remote))
  fake$start_failure = F
  stopifnot(run()$status == "complete", fake$products == products + 1L,
    identical(saved, fp_rc_get(remote,
      fp_geo_receipt_path("2026-11-27", "test-north"))))
  local({
    old = options(chromote.timeout = 10)
    on.exit(options(old))
    stopifnot(fp_rg_start_timeout(getOption("chromote.timeout")) == 45,
      getOption("chromote.timeout") == 10)
    failure = tryCatch(fp_rg_start_timeout(stop("Synthetic failure.")),
      error = identity)
    stopifnot(inherits(failure, "error"),
      getOption("chromote.timeout") == 10)
    options(chromote.timeout = 60)
    stopifnot(fp_rg_start_timeout(getOption("chromote.timeout")) == 60)
  })
  cat("Local browser start recovery and lock safeguards passed.\n")

  # Reject inconsistent lists, preserve the rejected raw evidence, then
  # capture only the failed site again after the other site is complete.
  transient = "list_unstable_between_fetches"
  conflict = "sku_conflict_between_lists"
  other = "detail_missing_for_key"
  result = \(blocking, status = "blocked_collector", failed = NULL)
    list(status = status, blocking = blocking, failed = failed)
  stopifnot(fp_geo_retryable_validation(result(transient)),
    fp_geo_retryable_validation(result(conflict)),
    !fp_geo_retryable_validation(result(c(transient, other))),
    !fp_geo_retryable_validation(result(other)),
    !fp_geo_retryable_validation(result(transient, "blocked_privacy")),
    !fp_geo_retryable_validation(result(transient, failed = other)))
  fake$now = fake$now + 86400
  fake$blockers = list(transient, character())
  products = fake$products
  recovered = run()
  stopifnot(recovered$status == "complete", recovered$summary$collected == 2L,
    fake$products == products + 3L)
  north_attempts = paste0(fp_rm_base, "/runs/2026-11-28/w42/a01")
  rejection = fp_rc_get(remote, paste0(north_attempts, "/rejected.rds"))
  stopifnot(identical(rejection$status, "blocked_collector"),
    transient %in% rejection$checks,
    !is.null(fp_rc_get(remote, paste0(north_attempts, "/responses/0001.rds"))),
    length(fp_rm_children(remote, paste0(fp_geo_base,
      "/attempts/2026-11-28/test-south"))) == 1L)
  stopifnot(run()$status == "complete", fake$products == products + 3L,
    identical(rejection, fp_rc_get(remote,
      paste0(north_attempts, "/rejected.rds"))))

  # A persistent conflict remains incomplete; the attempt cap is binding.
  fake$now = fake$now + 86400
  fake$blockers = list(conflict, conflict)
  products = fake$products
  persistent = run("test-north")
  stopifnot(persistent$status == "incomplete",
    fake$products == products + 2L,
    is.null(fp_rc_get(remote,
      fp_geo_receipt_path("2026-11-29", "test-north"))))
  stopifnot(run("test-north")$status == "incomplete",
    fake$products == products + 2L)

  # A mixed validation error is not automatically retried.
  fake$now = fake$now + 86400
  fake$blockers = list(c(transient, other))
  products = fake$products
  stopifnot(run("test-north")$status == "incomplete",
    fake$products == products + 1L)
  cat("Bounded site retry for unstable list evidence passed.\n")
  # A local disconnect during collection is retryable without changing
  # warehouse caps, discarding receipts or replaying verified sites.
  stopifnot(fp_rg_require_connection(\() T),
    inherits(tryCatch(fp_rg_require_connection(\() F),
      fp_browser_connection_failure = identity),
      "fp_browser_connection_failure"))
  fake$now = fake$now + 86400
  fake$disconnects = 1L
  products = fake$products
  stopifnot(run()$status == "complete", fake$products == products + 3L)
  stopifnot(run()$status == "complete", fake$products == products + 3L)
  fake$now = fake$now + 86400
  fake$disconnects = 2L
  products = fake$products
  stopifnot(run("test-north")$status == "incomplete",
    fake$products == products + 2L)
  stopifnot(run("test-north")$status == "incomplete",
    fake$products == products + 2L)
  cat("Bounded local browser disconnect recovery passed.\n")
  cat("Geographic recovery, overlap, drift and access-block tests passed.\n")
})
