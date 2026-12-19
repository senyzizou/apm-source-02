# <=============================================================================
# <=============================================================================
# <=============================================================================

# PROJECT TITLE:  ALCOHOL PRICE MONITORING
# CODE AUTHOR:    SENADIN
# DATE STARTED:   261102

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 0) ESSENTIALS
# <-----------------------------------------------------------------------------

args = commandArgs(trailingOnly = F)
script = sub("^--file=", "", args[grepl("^--file=", args)][1])
root = normalizePath(file.path(dirname(script), ".."), mustWork = T)
opts = commandArgs(trailingOnly = T)
mode = opts[1]
reassess = identical(mode, "--reassess")
only = NULL
site_only = NULL
if (reassess) {
  stopifnot(length(opts) == 5L,
    identical(Sys.getenv("FP_REASSESS_AUTHORIZED"), "true"),
    Sys.getenv("GITHUB_EVENT_NAME") == "workflow_dispatch",
    grepl("^[0-9a-f]{40}$", opts[4]), grepl("^[0-9]+$", opts[5]))
} else if (identical(mode, "--run") && length(opts) == 2L &&
    grepl("^W[1-9][0-9]*$", opts[2])) {
  only = as.integer(sub("^W", "", opts[2]))
  stopifnot(!is.na(only))
} else if (identical(mode, "--run") && length(opts) == 3L &&
    identical(opts[2L], "--site")) {
  site_only = opts[3L]
} else if (length(opts) != 1L || !mode %in% c("--plan", "--run")) {
  stop("Use --plan, --run or the manual reassessment workflow.", call. = F)
}
source(file.path(root, "scripts", "bootstrap.R"))
cfg = load_regional(root)
auto = fp_dy_config(root)
mw = rp_mw_load(root)
verified = fp_preparation_verify(root)
stopifnot(verified$ok, length(auto$warehouse_order) > 0L,
  identical(as.integer(unlist(auto$warehouse_order)), rp_mw_ids(mw)),
  is.null(only) || only %in% rp_mw_ids(mw))
fp = fp_load_preparation(root)
date = fp_dy_today(auto)
cat("Berlin date:", date, "\n")
if (identical(Sys.getenv("FP_REGIONAL_ENABLED"), "true")) {
  cat("Regional reference locations:", length(auto$warehouse_order), "\n")
} else {
  auto$warehouse_order = list(as.integer(mw$reference_warehouse_id))
  auto$verify_addresses = F
  cat("Cloud warehouse:", unlist(auto$warehouse_order), "\n")
}
stopifnot(is.null(only) || only %in% unlist(auto$warehouse_order))
if (!reassess && isTRUE(auto$verify_addresses) && !is.null(only)) {
  stop("Regional recovery must select --site <site-id>.", call. = F)
}
stopifnot(is.null(site_only) || isTRUE(auto$verify_addresses))
if (mode == "--plan") {
  cat("Status: offline plan verified\n")
  quit(status = 0L)
}
if (!reassess && !fp_dy_authorized(auto, date)) {
  stop("Daily live operation has no active authorization.", call. = F)
}
if (Sys.getenv("GITHUB_JOB") == "resume") {
  stopifnot(Sys.getenv("GITHUB_EVENT_NAME") == "schedule",
    identical(Sys.getenv("FP_RETRY_DATE"), date))
}

# <=============================================================================
# <=============================================================================
# <=============================================================================

# 1) RUN WITH PRIVATE WORKING FILES
# <-----------------------------------------------------------------------------

run = \() {
  parent = file.path(root, "data", "runtime")
  dir.create(parent, recursive = T, showWarnings = F, mode = "0700")
  work = tempfile("day_", tmpdir = parent)
  stopifnot(dir.create(work, mode = "0700"))
  on.exit(unlink(work, recursive = T), add = T)
  store = file.path(work, "versioned_store")
  if (reassess) {
    revision = Sys.getenv("GITHUB_SHA")
    git = c("-C", shQuote(root))
    head = system2("git", c(git, "rev-parse", "HEAD"), stdout = T)
    stopifnot(identical(head, revision),
      system2("git", c(git, "merge-base", "--is-ancestor",
        opts[4], head)) == 0L,
      system2("git", c(git, "diff", "--quiet", opts[4], "--", "preparation",
        "config/analysis_annotations_20261125.csv",
        "R/preparation_api.R")) == 0L,
      system2("git", c(git, "diff", "--quiet", "HEAD", "--",
        "R", "scripts", "config", "preparation")) == 0L)
    outcome = fp_dy_reassess(root, fp, mw, cfg, store, work, fp_rm_http(),
      opts[2], as.integer(mw$reference_warehouse_id), opts[3], opts[4],
      revision, as.integer(opts[5]), Sys.getenv("GITHUB_RUN_ID"))
    cat("Offline reassessment verified:", outcome$commit,
      "| SKUs:", outcome$skus, "| raw responses:", outcome$responses,
      "| manifest SHA-256:", outcome$manifest_sha256, "\n")
    return("complete")
  }
  if (isTRUE(auto$verify_addresses)) {
    ids = as.integer(unlist(auto$warehouse_order))
    sites = fp_geo_references(ids)
    # Do not open a retailer session until the archive is reachable.
    # Automatic orphan recovery is restricted to the canonical production
    # workflow, with read-only Actions metadata and verified lock ownership.
    probe = fp_rm_http(delays = numeric(), timeout = 20)
    fp_rm_wait_ready(probe)
    remote = fp_rm_http()
    if (nzchar(Sys.getenv("GH_TOKEN"))) {
      fp_rm_recover_known_lock(remote, fp_rm_github_owner_inactive)
      Sys.unsetenv("GH_TOKEN")
    }
    result = fp_geo_run(root, fp, mw, cfg, auto, sites, work,
      remote, only = site_only)
    cat("Regional verified sites:", result$summary$collected, "of",
      result$summary$planned, "\n")
    cat("Regional collection status:", result$status, "\n")
    return(result$status)
  }
  result = fp_dy_run_day(root, fp, mw, cfg, auto, store, work, fp_rm_http(),
    only = only)
  cat("Status:", result$status, "\n")
  if (!is.null(result$warehouses)) {
    print(result$warehouses, row.names = F)
  }
  if (identical(result$status, "complete")) {
    print(fp_dy_summary(store, result$date, root), row.names = F)
  }
  result$status
}
stage = new.env(parent = emptyenv())
diagnose = \(error) { stage$failed = fp_dy_failure_stage(sys.calls()) }
resume_if = \(eligible) {
  output = Sys.getenv("GITHUB_OUTPUT")
  if (nzchar(output) && Sys.getenv("GITHUB_JOB") == "w36" &&
      Sys.getenv("GITHUB_EVENT_NAME") == "schedule" &&
      isTRUE(auto$verify_addresses) && isTRUE(eligible))
    cat("retry_date=", date, "\n", sep = "", file = output, append = T)
}
outcome = tryCatch(withCallingHandlers(
  suppressMessages(suppressWarnings(run())), error = diagnose),
  fp_access_blocked = \(e) {
    fp_dy_report_codes(c("access_blocked", paste0("http_", e$code)))
    "incomplete"
  }, fp_capture_incomplete = \(e) {
    fp_dy_report_codes("interrupted_collection")
    "incomplete"
  }, fp_remote_error = \(e) {
    fp_dy_report_codes("runtime_failure")
    cat("WebDAV diagnostic:", e$reason, e$method, e$http_status, "\n")
    resume_if(fp_rm_resume_read_failure(e))
    "incomplete"
  }, fp_browser_start_failure = \(e) {
    fp_dy_report_codes("runtime_failure")
    cat("Local browser startup:", e$phase, "\n")
    resume_if(fp_dy_browser_resume(e, fp_rm_http()))
    "incomplete"
  }, error = \(e) {
    fp_dy_report_codes("runtime_failure")
    cat("Failure stage:", stage$failed, "\n")
    "incomplete"
  })
quit(status = if (outcome == "complete") 0L else 1L)
