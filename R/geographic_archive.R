# <=============================================================================
# <=============================================================================
# <=============================================================================

# PROJECT TITLE:  ALCOHOL PRICE MONITORING
# CODE AUTHOR:    SENADIN
# DATE STARTED:   261213

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 1) IMMUTABLE SITE RECEIPTS AND SCOPED ARCHIVE SERIES
# <-----------------------------------------------------------------------------

fp_geo_base = paste0(fp_rm_base, "/geographic")

fp_geo_slug = \(site) {
  stopifnot(length(site) == 1L, !is.na(site), nchar(site) <= 64L,
    grepl("^[a-z0-9]+(-[a-z0-9]+)*$", site))
  site
}

fp_geo_date = \(date) {
  stopifnot(length(date) == 1L, !is.na(date),
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date), !is.na(as.Date(date)))
  date
}

fp_geo_receipt_path = \(date, site) {
  paste0(fp_geo_base, "/days/", fp_geo_date(date), "/", fp_geo_slug(site),
    ".rds")
}

fp_geo_put = \(transport, path, value) {
  fp_rm_mkcols(transport, path)
  fp_rc_put(transport, path, value)
}

fp_geo_series = \(transport, site) {
  force(transport)
  branch = paste0(fp_geo_base, "/series/", fp_geo_slug(site))
  \(method, path, input = NULL, output = NULL) {
    if (path == fp_rm_base) {
      if (method == "MKCOL") {
        fp_rm_mkcols(transport, paste0(branch, "/schema.json"))
        return(405L)
      }
    } else fp_rm_path(path)
    target = paste0(branch, substring(path, nchar(fp_rm_base) + 1L))
    transport(method, target, input = input, output = output)
  }
}

# Site branches retain a fixed, previously committed prefix of the main series.
fp_geo_seed = \(transport, branch, date, work) {
  path = paste0(fp_rm_base, "/seed.rds")
  seed = fp_rc_get(branch, path)
  if (!is.null(seed) && identical(seed$status, "complete")) return(invisible(T))
  plan_path = paste0(fp_rm_base, "/seed-plan.rds")
  plan = fp_rc_get(branch, plan_path)
  base = tempfile("seed-", tmpdir = work)
  on.exit(unlink(base, recursive = T))
  fp_rm_restore(transport, base)
  if (is.null(plan)) {
    history = fp_vs_history(base)
    prior = Filter(\(entry) entry$date < date, history)
    stopifnot(length(prior) > 0L)
    plan = list(commits = names(prior), supplements = names(
      fp_an_supplements(base)), date = date)
    fp_geo_put(branch, plan_path, plan)
  }
  stopifnot(plan$date <= date)
  fp_rm_put_immutable(branch, file.path(base, "schema.json"),
    paste0(fp_rm_base, "/schema.json"))
  for (id in plan$commits) fp_rm_publish_unit(branch, base, "commit", id)
  for (id in plan$supplements) {
    fp_rm_publish_unit(branch, base, "supplement", id)
  }
  fp_geo_put(branch, path, list(status = "complete"))
  invisible(T)
}

# Cache verified immutable reads within one job. Locks and listings stay live.
fp_geo_cache = \(transport, work) {
  force(transport)
  cache = new.env(parent = emptyenv())
  \(method, path, input = NULL, output = NULL) {
    immutable = !grepl("(^|/)writer_lock(/|$)", path)
    if (method == "GET" && immutable && !is.null(cache[[path]])) {
      stopifnot(file.copy(cache[[path]], output, overwrite = T))
      return(200L)
    }
    if (method == "PUT_NEW") cache[[path]] = NULL
    status = transport(method, path, input = input, output = output)
    if (method == "GET" && immutable && status == 200L) {
      file = tempfile("immutable-", tmpdir = work)
      stopifnot(file.copy(output, file))
      cache[[path]] = file
    }
    status
  }
}

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 2) VERIFIED RESTORE OF ONE GEOGRAPHIC OBSERVATION
# <-----------------------------------------------------------------------------

fp_geo_checkpoint = \(transport, store, date, id, actual) {
  commit = fp_vs_find_commit(store, date, actual)
  stopifnot(length(commit) == 1L)
  directory = fp_rm_unit_dir(store, "commit", commit)
  origin = jsonlite::read_json(file.path(directory, "origin_receipt.json"))
  pattern = sprintf("^run_w%d_%s_a[0-9]{2}$", actual, date)
  stopifnot(grepl(pattern, origin$run_id))
  attempt = sprintf("%s/runs/%s/w%d/%s", fp_rm_base, date, actual,
    sub("^.*_", "", origin$run_id))
  capture = fp_rc_read_checkpoint(transport, attempt)
  binding = fp_rc_get(transport, paste0(attempt, "/warehouse.rds"))
  start = fp_rc_get(transport, paste0(attempt, "/started.rds"))
  stopifnot(identical(binding$warehouse_id, actual),
    identical(binding$date, date), identical(capture$id, commit),
    identical(capture$marker, fp_rm_marker(store, "commit", commit)))
  fp_rc_verify(transport, attempt, capture)
  list(site_id = fp_geo_slug(id), date = date, warehouse_id = actual,
    commit = commit, manifest_sha256 = capture$marker$manifest_sha256,
    run_id = capture$run_id, started_at = format(start$time, tz = "UTC",
      usetz = T), collected_through = tail(as.character(capture$raw$at), 1L))
}

fp_geo_restore_site = \(transport, date, id, destination,
  local_receipt = NULL, local_site_transport = NULL) {
  receipt = fp_rc_get(transport, fp_geo_receipt_path(date, id))
  from_local = is.null(receipt) && !is.null(local_receipt)
  if (from_local) {
    receipt = local_receipt
    receipt$site_id = fp_geo_slug(receipt$site$site_id)
  }
  stopifnot(identical(receipt$status, "verified"),
    identical(receipt$site_id, id), identical(receipt$date, date),
    receipt$archive %in% c("main", "site"))
  source = transport
  if (receipt$archive == "site") {
    if (from_local) {
      stopifnot(is.function(local_site_transport))
      source = local_site_transport
    } else source = fp_geo_series(transport, id)
  }
  fp_rm_restore(source, destination)
  checkpoint = fp_geo_checkpoint(source, destination, date, id,
    receipt$warehouse_id)
  keys = names(checkpoint)
  if (from_local) keys = setdiff(keys, "started_at")
  stopifnot(identical(receipt[keys], checkpoint[keys]))
  receipt
}

fp_geo_panel = \(transport, date, site, destination, local_receipt = NULL,
  local_site_transport = NULL) {
  receipt = fp_geo_restore_site(transport, date, site$site_id, destination,
    local_receipt, local_site_transport)
  fp_geo_check_reference(receipt$site, site)
  table = fp_vs_restore(destination, date, date, receipt$warehouse_id)
  stopifnot(nrow(table) == receipt$product_count)
  table$site_id = receipt$site_id
  table
}

fp_geo_check_reference = \(stored, site) {
  fields = c("site_id", "street", "house_number", "postal_code", "city",
    "latitude", "longitude", "historical_warehouse_id")
  stopifnot(all(fields %in% names(stored)), all(fields %in% names(site)),
    isTRUE(all.equal(stored[fields], as.list(site)[fields],
      tolerance = 0, check.attributes = F)))
  invisible(T)
}
