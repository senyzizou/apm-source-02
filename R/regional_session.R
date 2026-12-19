# <=============================================================================
# <=============================================================================
# <=============================================================================

# PROJECT TITLE:  ALCOHOL PRICE MONITORING
# CODE AUTHOR:    SENADIN
# DATE STARTED:   261209

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 1) PRIVATE SITE REGISTRY AND SHARED REQUEST PACING
# <-----------------------------------------------------------------------------

fp_rg_sites = \(ids, source = Sys.getenv("FP_REGIONAL_SITES")) {
  if (!nzchar(source)) stop("Regional address registry is unavailable.")
  sites = jsonlite::fromJSON(source)
  required = c("warehouse_id", "street", "house_number", "postal_code",
    "city", "latitude", "longitude")
  stopifnot(is.data.frame(sites), all(required %in% names(sites)),
    is.numeric(sites$warehouse_id), !anyDuplicated(sites$warehouse_id),
    setequal(sites$warehouse_id, ids))
  fields = sites[c("street", "house_number", "city", "postal_code")]
  stopifnot(all(vapply(fields, \(field) {
    is.character(field) && !anyNA(field) && all(nzchar(trimws(field)))
  }, logical(1))), all(grepl("^[0-9]{5}$", sites$postal_code)),
    is.numeric(sites$latitude), all(abs(sites$latitude) <= 90),
    is.numeric(sites$longitude), all(abs(sites$longitude) <= 180))
  sites[match(ids, sites$warehouse_id), required]
}

fp_rg_pacer = \(interval, clock = \() proc.time()[["elapsed"]],
  sleep = Sys.sleep) {
  stopifnot(is.finite(interval), interval >= 10.1)
  state = new.env(parent = emptyenv())
  state$last = clock()
  \(request) {
    gap = state$last + interval - clock()
    while (gap > 0) {
      sleep(gap)
      gap = state$last + interval - clock()
    }
    on.exit({ state$last = clock() })
    force(request)
  }
}

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 2) FRESH GUEST CART AND ADDRESS CONFIRMATION
# <-----------------------------------------------------------------------------

# Browser request filtering and the guest flow follow the site's address
# validator, originally started on 07.12.2026.
fp_rg_origin = "https://www.flaschenpost.de"
fp_rg_cart = "/webshop-cart-api/api/v3/cart"
fp_rg_area = "/webshop-checkout-api/api/v1/address/isInDeliveryArea/"

fp_rg_assert_browser = \() {
  packages = c("chromote", "later", "promises")
  stopifnot(all(vapply(packages, requireNamespace, logical(1), quietly = T)))
  chrome = chromote::find_chrome()
  stopifnot(length(chrome) == 1L, file.access(chrome, 1L) == 0L)
  invisible(chrome)
}

fp_rg_fail = \(stage, status = NA_integer_, actual = NA_integer_) {
  stop(errorCondition("Warehouse address verification failed.",
    stage = stage, http_status = status, actual_warehouse = actual,
    class = "fp_address_unconfirmed"))
}

fp_rg_warehouse = \(value) {
  if ((!is.numeric(value) && !is.character(value)) ||
      length(value) != 1L || is.na(value) ||
      !grepl("^[1-9][0-9]*$", as.character(value))) return(NA_integer_)
  suppressWarnings(as.integer(value))
}

fp_rg_local_setup = \(phase, operation) {
  stopifnot(phase %in% c("chrome_launch", "cdp_connection",
    "cdp_session", "cdp_configuration"))
  tryCatch(force(operation), error = \(err) {
    if (inherits(err, c("fp_access_blocked", "fp_address_unconfirmed",
      "fp_remote_error"))) stop(err)
    stop(errorCondition(paste("Local browser initialization failed:", phase),
      phase = phase, class = "fp_browser_start_failure"))
  })
}

# Confirm a local CDP disconnect rather than inferring it from HTTP errors.
fp_rg_require_connection = \(active) {
  connected = active()
  stopifnot(isTRUE(connected) || identical(connected, F))
  if (!connected) {
    stop(errorCondition("Local browser connection lost.",
      class = "fp_browser_connection_failure"))
  }
  invisible(T)
}

# Chromote 0.5.1 defaults to ten seconds for local Chrome readiness.
# Allow slower runners to start without changing retailer request budgets.
fp_rg_start_timeout = \(operation) {
  timeout = getOption("chromote.timeout", 10)
  stopifnot(is.numeric(timeout), length(timeout) == 1L,
    is.finite(timeout), timeout > 0)
  old = options(chromote.timeout = max(45, timeout))
  on.exit(options(old))
  force(operation)
}

# This creates a local CDP session only: no retailer navigation is issued.
fp_rg_local_browser = \(work) {
  fp_rg_start_timeout(fp_rg_local_browser_once(work))
}

fp_rg_local_browser_once = \(work) {
  fp_rg_assert_browser()
  profile = tempfile("guest_", tmpdir = work)
  stopifnot(dir.create(profile, mode = "0700"))
  args = c(chromote::default_chrome_args(), "--no-first-run",
    "--disable-background-networking", "--disable-component-update",
    "--disable-extensions", "--disable-sync",
    "--use-mock-keychain", "--password-store=basic",
    paste0("--user-data-dir=", profile))
  chrome = NULL
  browser = NULL
  close = \() {
    on.exit(unlink(profile, recursive = T))
    if (!is.null(browser) && isTRUE(browser$is_active())) {
      tryCatch(browser$close(wait = 2L), error = \(err) NULL)
    }
    if (!is.null(chrome) && isTRUE(chrome$is_alive())) {
      chrome$close(wait = 2L)
      stopifnot(!chrome$is_alive())
    }
  }
  ready = F
  on.exit(if (!ready) tryCatch(close(), error = \(err) {
    cat("Local browser startup cleanup unconfirmed.\n")
  }))
  chrome = fp_rg_local_setup("chrome_launch",
    chromote::Chrome$new(args = args))
  browser = fp_rg_local_setup("cdp_connection",
    chromote::Chromote$new(browser = chrome))
  page = fp_rg_local_setup("cdp_session",
    chromote::ChromoteSession$new(parent = browser))
  fp_rg_local_setup("cdp_configuration", {
    page$Network$enable()
    page$Network$setCacheDisabled(cacheDisabled = T)
    page$Fetch$enable(patterns = list(list(urlPattern = "*",
      requestStage = "Request")))
  })
  ready = T
  list(page = page, close = close, active = browser$is_active)
}

fp_rg_browser = \(pace, work) {
  local = fp_rg_local_browser(work)
  page = local$page
  close = local$close
  ready = F
  on.exit(if (!ready) tryCatch(close(), error = \(err) {
    cat("Browser cleanup unconfirmed.\n")
  }))
  state = new.env(parent = emptyenv())
  state$queue = list()
  state$active = NULL
  state$cart_ready = F
  state$boot = T
  state$count = 0L
  state$expected = NULL
  state$blocked = NULL
  state$failure = NULL
  state$seen = proc.time()[["elapsed"]]
  elapsed = \() proc.time()[["elapsed"]]
  page$Fetch$requestPaused(\(event) {
    req = event$request
    path = substring(req$url, nchar(fp_rg_origin) + 1L)
    target = !is.null(state$expected) &&
      identical(req$url, state$expected$url) &&
      identical(req$method, state$expected$method)
    boot = state$boot && identical(req$method, "GET") && (path %in%
      c("/", fp_rg_cart) || grepl("^/hashed/[^/]+[.]js$", path))
    state$seen = elapsed()
    if (startsWith(req$url, paste0(fp_rg_origin, "/")) &&
        (target || (boot && state$count < 8L)) &&
        !is.null(event$networkId) && is.null(state$blocked)) {
      state$count = state$count + as.integer(boot)
      state$queue[[length(state$queue) + 1L]] = list(
        fetch = event$requestId, network = event$networkId)
    } else {
      denied = page$Fetch$failRequest(requestId = event$requestId,
        errorReason = "BlockedByClient", wait_ = F)
      promises::then(denied, onRejected = \(err) NULL)
    }
    invisible(NULL)
  })
  page$Network$responseReceived(\(event) {
    if (!identical(event$requestId, state$active)) return(invisible(NULL))
    res = event$response
    if (res$status %in% c(401L, 403L, 429L)) state$blocked = res$status
    if (isTRUE(res$fromDiskCache) || isTRUE(res$fromServiceWorker)) {
      state$failure = "browser_cached_response"
    }
    if (state$boot && identical(res$url, paste0(fp_rg_origin, fp_rg_cart)) &&
        res$status %in% c(200L, 204L)) state$cart_ready = T
    invisible(NULL)
  })
  page$Network$responseReceivedExtraInfo(\(event) {
    if (identical(event$requestId, state$active) &&
        event$statusCode %in% c(401L, 403L, 429L)) {
      state$blocked = event$statusCode
    }
    invisible(NULL)
  })
  page$Network$requestWillBeSent(\(event) {
    if (identical(event$requestId, state$active) &&
        !is.null(event$redirectResponse)) state$failure = "browser_redirect"
    invisible(NULL)
  })
  finished = \(event) {
    if (identical(event$requestId, state$active)) state$active = NULL
    invisible(NULL)
  }
  page$Network$loadingFinished(finished)
  page$Network$loadingFailed(finished)
  check = \() {
    if (!is.null(state$blocked)) {
      stop(errorCondition("HTTP access blocked.", code = state$blocked,
        class = "fp_access_blocked"))
    }
    if (!is.null(state$failure) && state$failure != "browser_dispatch")
      fp_rg_fail(state$failure)
    fp_rg_require_connection(local$active)
    if (!is.null(state$failure)) fp_rg_fail(state$failure)
  }
  # Check the browser directly; do not infer a disconnect from a retailer
  # error string. Already observed access blocks always take precedence.
  cdp = \(operation) {
    check()
    tryCatch(force(operation), error = \(err) {
      check()
      stop(err)
    })
  }
  tick = \() {
    tryCatch(later::run_now(.07), error = \(err) {
      check()
      stop(err)
    })
    check()
    if (is.null(state$active) && length(state$queue)) {
      next_request = state$queue[[1L]]
      state$queue = state$queue[-1L]
      state$active = next_request$network
      released = pace(cdp(page$Fetch$continueRequest(
        requestId = next_request$fetch, wait_ = F)))
      promises::then(released, onRejected = \(err) {
        state$failure = "browser_dispatch"
        invisible(NULL)
      })
    }
    invisible(NULL)
  }
  navigation = cdp(page$Page$navigate(url = paste0(fp_rg_origin, "/"),
    wait_ = F, timeout_ = 135))
  promises::then(navigation, onRejected = \(err) NULL)
  idle = \() is.null(state$active) && !length(state$queue)
  startup_deadline = elapsed() + 135
  while (!(state$cart_ready && idle() && elapsed() - state$seen > 1) &&
      elapsed() < startup_deadline) tick()
  check()
  if (!state$cart_ready || !idle()) fp_rg_fail("browser_startup")
  state$boot = F
  ready = T

  request = \(path, cart_id = NULL, payload = NULL) {
    stopifnot(startsWith(path, "/"), !startsWith(path, "//"))
    method = if (is.null(payload)) "GET" else "POST"
    state$expected = list(url = paste0(fp_rg_origin, path), method = method)
    on.exit({ state$expected = NULL })
    headers = list(Accept = "application/json",
      "Content-Type" = "application/json")
    if (!is.null(cart_id)) headers[["cart-id"]] = cart_id
    options = list(method = method, headers = headers, redirect = "error")
    if (!is.null(payload)) {
      options$body = jsonlite::toJSON(payload, auto_unbox = T)
    }
    json = \(object) jsonlite::toJSON(object, auto_unbox = T)
    expression = paste0("(async () => { const r = await fetch(",
      json(path), ",", json(options),
      "); return {status:r.status, body:await r.text()}; })()")
    output = new.env(parent = emptyenv())
    output$done = F
    output$answer = NULL
    fetch = cdp(page$Runtime$evaluate(expression = expression,
      awaitPromise = T, returnByValue = T, wait_ = F, timeout_ = 70))
    promises::then(fetch, onFulfilled = \(result) {
      output$answer = result$result$value
      output$done = T
    }, onRejected = \(err) { output$done = T })
    deadline = elapsed() + 70
    while ((!output$done || !idle()) && elapsed() < deadline) tick()
    check()
    if (!idle()) fp_rg_fail("browser_request_timeout")
    if (length(output$answer$status) != 1L) {
      return(list(status = NA_integer_, body = ""))
    }
    output$answer
  }
  list(request = request, close = close)
}

fp_rg_open = \(site, pace, work, register, browser = fp_rg_browser,
  guard = F) {
  guest = browser(pace, work)
  ready = F
  on.exit(if (!ready) guest$close())
  decode = \(answer, step) {
    status = as.integer(answer$status)
    if (!isTRUE(status == 200L)) fp_rg_fail(paste0(step, "_http"), status)
    tryCatch(jsonlite::fromJSON(answer$body, simplifyVector = F),
      error = \(err) fp_rg_fail(paste0(step, "_payload"), status))
  }
  coords = paste(format(site$latitude, digits = 15, decimal.mark = "."),
    format(site$longitude, digits = 15, decimal.mark = "."), sep = ", ")
  area = paste0(fp_rg_area, site$postal_code, "/",
    utils::URLencode(coords, reserved = T))
  delivery = decode(guest$request(area), "delivery")
  if (identical(delivery, F)) fp_rg_fail("delivery_unavailable", 200L)
  if (!identical(delivery, T)) fp_rg_fail("delivery_payload", 200L)
  address = list(country = "DE", postalCode = site$postal_code,
    city = site$city, streetName = site$street,
    streetNumber = site$house_number)
  payload = list(actions = list(
    list(action = "setShippingAddress", address = address),
    list(action = "setShippingAddressCustomField",
      name = "GeoCoordinates", value = coords)))
  checked = decode(guest$request(fp_rg_cart, payload = payload), "cart")
  if (!is.list(checked)) fp_rg_fail("cart_payload", 200L)
  actual = fp_rg_warehouse(checked$custom$fields$RecentlyUsedWarehouseId)
  id = checked$id
  valid_id = is.character(id) && length(id) == 1L && nzchar(id)
  address_ok = all(vapply(names(address), \(key) {
    identical(checked$shippingAddress[[key]], address[[key]])
  }, logical(1)))
  wid = as.character(site$warehouse_id)
  if (!address_ok) fp_rg_fail("address_echo", 200L, actual)
  if (!isTRUE(valid_id) || length(checked$lineItems) || !register(id)) {
    fp_rg_fail("guest_session", 200L, actual)
  }
  if (!identical(as.character(actual), wid)) {
    fp_rg_fail("warehouse_id", 200L, actual)
  }
  ready = T
  verify = \() {
    cart = decode(guest$request(fp_rg_cart, id, payload), "cart_recheck")
    if (!is.list(cart) || !identical(cart$id, id) || length(cart$lineItems) ||
        !all(vapply(names(address), \(key) {
          identical(cart$shippingAddress[[key]], address[[key]])
        }, logical(1)))) fp_rg_fail("cart_recheck_session", 200L)
    observed = fp_rg_warehouse(cart$custom$fields$RecentlyUsedWarehouseId)
    if (!identical(observed, actual)) {
      fp_rg_fail("cart_recheck_warehouse", 200L, observed)
    }
    invisible(T)
  }
  tracking = new.env(parent = emptyenv())
  tracking$count = 0L
  request = \(url, query, collector) {
    base = paste0(fp_rg_origin, "/php-product-api/v1/")
    allowed = paste0(base, c("category", "products/prv", "products/pdp"),
      "/warehouse/", wid)
    stopifnot(url %in% allowed, identical(as.character(
      collector$warehouse_id), wid))
    tracking$count = tracking$count + 1L
    if (guard && tracking$count %% 25L == 0L) verify()
    req = do.call(httr2::req_url_query, c(list(httr2::request(url)), query))
    guest$request(substring(req$url, nchar(fp_rg_origin) + 1L), id)
  }
  attr(request, "close") = guest$close
  if (guard) attr(request, "verify") = verify
  request
}

fp_rg_site_factory = \(sites, cfg, work, browser = fp_rg_browser,
  clock = \() proc.time()[["elapsed"]], sleep = Sys.sleep) {
  pace = fp_rg_pacer(cfg$min_request_interval_seconds, clock, sleep)
  state = new.env(parent = emptyenv())
  state$ids = character()
  register = \(id) {
    if (id %in% state$ids) return(F)
    state$ids = c(state$ids, id)
    T
  }
  \(wid) {
    site = sites[sites$warehouse_id == wid, , drop = F]
    stopifnot(nrow(site) == 1L)
    fp_rg_open(site, pace, work, register, browser)
  }
}
