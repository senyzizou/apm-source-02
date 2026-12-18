# One-time W45 recovery after a verified interrupted journal on 2026-12-18.
# Only the dated default-branch workflow may invoke this operation.
source("scripts/bootstrap.R")
root = normalizePath(".")
date = "2026-12-18"
old = "8d48d2e49721630f90f45608195e077c0ebba07f"
run_id = "50265080006"
diagnosis = "50305241318"

recover = \() {
  stopifnot(Sys.getenv("GITHUB_REF") == "refs/heads/main",
    Sys.getenv("GITHUB_EVENT_NAME") == "push",
    Sys.getenv("GITHUB_RUN_ATTEMPT") == "1",
    Sys.getenv("FP_W45_ONE_TIME_AUTHORIZED") == "true",
    Sys.getenv("FP_REGIONAL_ENABLED") == "true")
  cfg = load_regional(root)
  auto = fp_dy_config(root)
  mw = rp_mw_load(root)
  fp = fp_load_preparation(root)
  stopifnot(fp_preparation_verify(root)$ok,
    identical(fp_dy_today(auto), date), fp_dy_authorized(auto, date),
    auto$limits$max_attempts_per_warehouse_per_day == 2L,
    isTRUE(auto$verify_addresses),
    identical(as.integer(unlist(auto$warehouse_order)), rp_mw_ids(mw)))
  sites = fp_geo_references(as.integer(unlist(auto$warehouse_order)))
  stopifnot(nrow(sites) == 11L)
  site = sites[sites$historical_warehouse_id == 45L, , drop = F]
  stopifnot(nrow(site) == 1L)
  id = site$site_id
  remote = fp_rm_http()
  check = \() {
    rows = lapply(sites$site_id, \(s) fp_rc_get(remote,
      fp_geo_receipt_path(date, s)))
    ok = vapply(rows, \(x) identical(x$status, "verified"), T)
    stopifnot(sum(ok) == 10L, identical(sites$site_id[!ok], id),
      is.null(rows[[which(!ok)]]),
      is.null(fp_rc_get(remote, paste0(fp_geo_base, "/access/", date,
        ".rds"))))
    for (i in which(ok))
      fp_geo_check_reference(rows[[i]]$site, sites[i, , drop = F])
    claim = fp_rc_get(remote, paste0(fp_geo_base, "/claims/", date,
      "/", id, ".rds"))
    fp_geo_check_reference(claim$site, site)
    stopifnot(claim$warehouse_id == 45L,
      claim$archive %in% c("main", "site"))
    issued = grep("^a[0-9]{2}[.]rds$", fp_rm_children(remote,
      paste0(fp_geo_base, "/attempts/", date, "/", id)), value = T)
    stopifnot(setequal(issued, c("a01.rds", "a02.rds")))
    dest = if (identical(claim$archive, "site"))
      fp_geo_series(remote, id) else remote
    dir = sprintf("%s/runs/%s/w45", fp_rm_base, date)
    attempts = grep("^a[0-9]{2}$", fp_rm_children(dest, dir), value = T)
    stopifnot(setequal(attempts, c("a01", "a02")))
    for (i in 1:2) {
      at = sprintf("%s/a%02d", dir, i)
      a = fp_rc_get(dest, paste0(at, "/started.rds"))
      p = fp_rc_get(dest, paste0(at, "/warehouse.rds"))
      r = fp_rc_get(dest, paste0(at, "/rejected.rds"))
      stopifnot(identical(a$revision, old), a$date == date,
        a$warehouse_id == 45L, isTRUE(a$address_required),
        identical(p$date, date), p$warehouse_id == 45L,
        is.null(fp_rc_get(dest, paste0(at, "/access_block.rds"))),
        !any(grepl("^capture_[0-9a-f]{64}[.]rds$",
          fp_rm_children(dest, at))),
        setequal(fp_rm_children(dest, paste0(at, "/responses")),
          sprintf("%04d.rds", seq_len(c(91L, 62L)[i]))))
      if (i == 1L) {
        stopifnot(identical(r$status, "blocked_collector"),
          setequal(r$checks, c("blocked_collector",
            "list_unstable_between_fetches")))
      } else stopifnot(is.null(r))
    }
    list(dest = dest, path = paste0(dir, "/a02/rejected.rds"))
  }
  check()
  lock = remote("PROPFIND", fp_rm_lock_path)
  if (identical(lock, 207L)) {
    info = fp_rm_read_lock_info(remote)
    stopifnot(identical(info$runner_id, run_id),
      identical(info$acquired_utc, "2026-12-18T12:58:17Z"),
      identical(info, fp_rm_read_lock_info(remote)))
    # The workflow has independently verified the old run is terminal.
    tryCatch(remote("DELETE_LOCK", fp_rm_lock_path), error = \(e) NULL)
    stopifnot(identical(remote("PROPFIND", fp_rm_lock_path), 404L))
    cat("Confirmed inactive writer lock removed.\n")
  } else stopifnot(identical(lock, 404L))

  # The matching read-only diagnostic replay stopped at missing evidence.
  # Preserve both original journals and record that immutable rejection.
  fp_rm_with_lock(remote, \() {
    journal = check()
    fp_rc_put(journal$dest, journal$path, list(
      status = "interrupted_collection",
      checks = "interrupted_collection",
      diagnostic_run = diagnosis, capture_revision = old))
  })

  # Local configuration only, scoped to this site, today, and one attempt.
  auto$limits$max_attempts_per_warehouse_per_day = 3L
  work = tempfile("recovery_", tmpdir = root)
  stopifnot(dir.create(work, mode = "0700"))
  on.exit(unlink(work, recursive = T), add = T)
  result = fp_geo_run(root, fp, mw, cfg, auto, sites, work,
    remote, only = id)
  cat("Regional verified sites:", result$summary$collected, "of",
    result$summary$planned, "\n")
  cat("Regional collection status:", result$status, "\n")
  stopifnot(identical(result$status, "complete"),
    isTRUE(result$summary$complete), result$summary$collected == 11L,
    identical(fp_rc_get(remote, paste0(fp_geo_base, "/days/", date,
      "/summary.rds")), result$summary),
    identical(remote("PROPFIND", fp_rm_lock_path), 404L))
  cat("Daily summary verified on UKEbox; writer lock absent.\n")
}
tryCatch(suppressWarnings(suppressMessages(recover())),
  fp_remote_error = \(e) {
    cat("WebDAV diagnostic:", e$reason, e$method, e$http_status, "\n")
    quit(status = 1L)
  }, error = \(e) {
    cat("One-time recovery stopped; no further attempt is authorized.\n")
    quit(status = 1L)
  })
