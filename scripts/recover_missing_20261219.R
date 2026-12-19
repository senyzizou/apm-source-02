# Dated, user-authorized recovery of exactly one missing regional site.
# No private site identifiers or journal contents are written to job logs.
date = "2026-12-19"
revisions = c("97590ac23703ad9745cfcb4c22aa35b766279c82",
  "ec4217c5a4ea302876de2bdc7300bd05dd8ea112")
opts = commandArgs(trailingOnly = T)

authorized = \() {
  stopifnot(Sys.getenv("GITHUB_REF") == "refs/heads/main",
    Sys.getenv("GITHUB_EVENT_NAME") == "push",
    Sys.getenv("GITHUB_RUN_ATTEMPT") == "1",
    Sys.getenv("FP_ONE_MISSING_AUTHORIZED") == "true",
    Sys.getenv("FP_REGIONAL_ENABLED") == "true")
}
load_release = \(root) {
  source(file.path(root, "scripts/bootstrap.R"))
  cfg = load_regional(root)
  auto = fp_dy_config(root)
  mw = rp_mw_load(root)
  fp = fp_load_preparation(root)
  stopifnot(fp_preparation_verify(root)$ok,
    identical(fp_dy_today(auto), date), fp_dy_authorized(auto, date),
    auto$limits$max_attempts_per_warehouse_per_day == 2L,
    isTRUE(auto$verify_addresses))
  cfg$live_authorized = T
  cfg$terms_cleared = T
  list(cfg = cfg, auto = auto, mw = mw, fp = fp)
}
# The child runs the exact archived revision, without a retailer transport.
# Only its exit status is used; its local logs are destroyed with the workdir.
offline_child = \(input) {
  authorized()
  req = readRDS(input)
  root = normalizePath(req$checkout)
  setwd(root)
  sha = system2("git", c("rev-parse", "HEAD"), stdout = T)
  stopifnot(length(sha) == 1L, identical(sha, req$revision),
    sha %in% revisions,
    system2("git", c("diff", "--quiet", "HEAD", "--")) == 0L)
  Sys.setenv(GITHUB_SHA = sha)
  rel = load_release(root)
  remote = fp_rm_http()
  dest = if (identical(req$claim$archive, "site"))
    fp_geo_series(remote, req$site$site_id) else remote
  actual = req$claim$warehouse_id
  started = fp_rc_get(dest, paste0(req$attempt, "/started.rds"))
  stopifnot(identical(started$revision, sha),
    identical(started$date, date), identical(started$warehouse_id, actual),
    isTRUE(started$address_required),
    is.null(fp_rc_get(dest, paste0(req$attempt, "/access_block.rds"))))
  store = tempfile("offline-store-", tmpdir = req$work)
  on.exit(unlink(store, recursive = T))
  fp_rm_restore(dest, store)
  release = fp_geo_reassign(rel$mw, rel$cfg,
    req$site$historical_warehouse_id, actual)
  rel$auto$warehouse_order = list(actual)
  history = fp_vs_history(store)
  wids = unique(vapply(history, \(m) as.integer(m$warehouse_id), 1L))
  plan = fp_dy_release(release$mw, rel$auto, actual, date, date, wids)
  stopifnot(plan$ok)
  fp_dy_attempt(root, rel$fp, plan$mw, release$cfg, store, req$work,
    dest, req$attempt, date, actual, started)
  invisible(NULL)
}
retryable = \(rejection) {
  if (is.null(rejection)) return(F)
  if (identical(rejection$status, "interrupted_collection"))
    return(setequal(rejection$checks, "interrupted_collection"))
  allowed = c("blocked_collector", "list_unstable_between_fetches",
    "sku_conflict_between_lists")
  identical(rejection$status, "blocked_collector") &&
    length(setdiff(rejection$checks, "blocked_collector")) > 0L &&
    all(rejection$checks %in% allowed)
}
recover = \() {
  authorized()
  root = normalizePath(".")
  rel = load_release(root)
  sites = fp_geo_references(as.integer(unlist(rel$auto$warehouse_order)))
  stopifnot(nrow(sites) == 11L)
  remote = fp_rm_http()
  work = tempfile("missing-site-", tmpdir = root)
  stopifnot(dir.create(work, mode = "0700"))
  checkouts = new.env(parent = emptyenv())
  checkouts$paths = character()
  on.exit({
    for (path in checkouts$paths) {
      system2("git", c("-C", shQuote(root), "worktree", "remove",
        "--force", shQuote(path)), stdout = F, stderr = F)
    }
    unlink(work, recursive = T)
  }, add = T)
  # Never take over an unverified lock. Previous jobs are confirmed terminal.
  stopifnot(identical(remote("PROPFIND", fp_rm_lock_path), 404L))
  replay = \(site, claim, attempt, revision) {
    stopifnot(revision %in% revisions)
    checkout = file.path(work, paste0("revision-", revision))
    log = file.path(work, "private-replay.log")
    if (!dir.exists(checkout)) {
      rc = system2("git", c("-C", shQuote(root), "worktree", "add",
        "--detach", shQuote(checkout), revision), stdout = log, stderr = log)
      stopifnot(identical(rc, 0L))
      checkouts$paths = c(checkouts$paths, checkout)
    }
    input = tempfile("private-", tmpdir = work, fileext = ".rds")
    saveRDS(list(checkout = checkout, revision = revision, site = site,
      claim = claim, attempt = attempt, work = work), input)
    script = file.path(root, "scripts", "recover_missing_20261219.R")
    rc = system2("Rscript", c("--vanilla", shQuote(script),
      "--offline-child", shQuote(input)), stdout = log, stderr = log)
    unlink(c(input, log))
    stopifnot(identical(rc, 0L))
  }
  selected = fp_rm_with_lock(remote, \() {
    rows = lapply(sites$site_id, \(s) fp_rc_get(remote,
      fp_geo_receipt_path(date, s)))
    ok = vapply(rows, \(x) identical(x$status, "verified"), T)
    stopifnot(sum(ok) == 10L, is.null(rows[[which(!ok)]]),
      is.null(fp_rc_get(remote, paste0(fp_geo_base, "/access/", date,
        ".rds"))))
    for (i in which(ok))
      fp_geo_check_reference(rows[[i]]$site, sites[i, , drop = F])
    site = sites[!ok, , drop = F]
    id = site$site_id
    dir = paste0(fp_geo_base, "/attempts/", date, "/", id)
    files = fp_rm_children(remote, dir)
    issued = sort(grep("^a[0-9]{2}[.]rds$", files, value = T))
    stopifnot(length(issued) <= 2L,
      identical(issued, sprintf("a%02d.rds", seq_along(issued))),
      setequal(files, issued))
    claim = fp_rc_get(remote, paste0(fp_geo_base, "/claims/", date,
      "/", id, ".rds"))
    if (!is.null(claim)) {
      fp_geo_check_reference(claim$site, site)
      stopifnot(claim$archive %in% c("main", "site"),
        !is.na(fp_rg_warehouse(claim$warehouse_id)))
      dest = if (identical(claim$archive, "site"))
        fp_geo_series(remote, id) else remote
      actual = claim$warehouse_id
      dir = sprintf("%s/runs/%s/w%d", fp_rm_base, date, actual)
      attempts = sort(grep("^a[0-9]{2}$", fp_rm_children(dest, dir),
        value = T))
      stopifnot(length(attempts) <= length(issued),
        identical(attempts, sprintf("a%02d", seq_along(attempts))))
      # Reject any recorded access block or hard validation failure.
      for (name in attempts) {
        at = paste0(dir, "/", name)
        stopifnot(is.null(fp_rc_get(dest, paste0(at, "/access_block.rds"))))
        rejected = fp_rc_get(dest, paste0(at, "/rejected.rds"))
        stopifnot(is.null(rejected) || retryable(rejected))
      }
      store = tempfile("restore-", tmpdir = work)
      fp_rm_restore(dest, store)
      if (is.null(fp_vs_find_commit(store, date, actual))) {
        unlink(store, recursive = T)
        for (name in attempts) {
          at = paste0(dir, "/", name)
          started = fp_rc_get(dest, paste0(at, "/started.rds"))
          rejected = fp_rc_get(dest, paste0(at, "/rejected.rds"))
          if (!is.null(rejected)) next
          proof = fp_rc_get(dest, paste0(at, "/warehouse.rds"))
          if (is.null(proof)) {
            stopifnot(!length(fp_rm_children(dest,
              paste0(at, "/responses"))),
              is.null(fp_rc_read_checkpoint(dest, at)))
            next
          }
          stopifnot(!is.null(started),
            identical(started$date, date),
            identical(started$warehouse_id, actual),
            identical(proof$date, date),
            identical(proof$warehouse_id, actual))
          replay(site, claim, at, started$revision)
          fp_rm_restore(dest, store)
          if (!is.null(fp_vs_find_commit(store, date, actual))) break
          unlink(store, recursive = T)
          stopifnot(retryable(fp_rc_get(dest, paste0(at, "/rejected.rds"))))
        }
      }
      if (dir.exists(store)) {
        stopifnot(!is.null(fp_vs_find_commit(store, date, actual)))
        fp_geo_finish(remote, dest, store, site, date, claim,
          fp_geo_receipt_path(date, id), root)
      }
    }
    # The cap is precisely one further geographic attempt, never above three.
    list(id = id, cap = length(issued) + 1L)
  })
  rel$auto$limits$max_attempts_per_warehouse_per_day = selected$cap
  result = fp_geo_run(root, rel$fp, rel$mw, rel$cfg, rel$auto, sites, work,
    remote, only = selected$id)
  cat("Regional verified sites:", result$summary$collected, "of",
    result$summary$planned, "\n")
  cat("Regional collection status:", result$status, "\n")
  stopifnot(result$status == "complete", isTRUE(result$summary$complete),
    result$summary$collected == 11L,
    identical(fp_rc_get(remote, paste0(fp_geo_base, "/days/", date,
      "/summary.rds")), result$summary),
    identical(remote("PROPFIND", fp_rm_lock_path), 404L))
  cat("Daily summary verified on UKEbox; writer lock absent.\n")
}
tryCatch(suppressWarnings(suppressMessages({
  if (length(opts) == 2L && identical(opts[1L], "--offline-child")) {
    offline_child(opts[2L])
  } else {
    stopifnot(!length(opts))
    recover()
  }
})), error = \(e) {
  cat("One-time recovery stopped; no further attempt is authorized.\n")
  quit(status = 1L)
})
