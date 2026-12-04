#' @title Check which QAQC flags can run on a dataset
#' @export
#'
#' @description
#' A dry run of [apply_qaqc_flags()]. Checks the input data and, for every
#' selected flag and every site-parameter, whether the parameters, columns and
#' external inputs the flag needs are available. No flags are applied and
#' nothing is asked.
#'
#' The printed summary is kept short:
#' - flags that can't run anywhere because an input wasn't supplied are listed
#'   once;
#' - options that still need a decision are listed next;
#' - sites where every parameter meets every requirement are listed by name;
#' - only site-parameters that fail a requirement are shown, ordered by site.
#'   When every parameter at a site fails the same requirement they are
#'   collapsed into one row.
#'
#' A flag that does not apply to a parameter (for example `drift` on pH) is not
#' counted as a failure.
#'
#' @inheritParams apply_qaqc_flags
#'
#' @returns An object of class `qaqc_flag_requirements`, a list with:
#' - `detail`: a tibble with one row per site-parameter and flag (`site`,
#'   `parameter`, `flag`, `status`, `reason`, `scope`, `applied`, `decision`).
#'   `status` is `"pass"`, `"fail"`, `"warn"`, `"not_applicable"` or
#'   `"needs_decision"`.
#' - `global_failures`, `decisions_needed`, `warnings`, `passing_sites`,
#'   `failures` and `input_problems`: the pieces of the printed summary.
#'
#' @examples
#' # See vignette("applying_flags")
#' @seealso [apply_qaqc_flags()]
#' @seealso [flag_catalog()]

check_flag_requirements <- function(sensor_data,
                                    flags = "all",
                                    data_interval = "15 minutes",
                                    field_notes = NULL,
                                    malfunction_records = NULL,
                                    spec_table = NULL,
                                    threshold_table = NULL,
                                    level_shift_table = NULL,
                                    flag_options = NULL,
                                    decisions = NULL) {
  flag_keys <- .parse_flags(flags)
  std <- .standardize_sensor_data(sensor_data, data_interval, abort_on_problems = FALSE)
  inputs <- .prepare_inputs(field_notes, malfunction_records, spec_table,
                            threshold_table, level_shift_table)
  ctx <- .new_decision_context(flag_options, decisions, on_missing = "none")
  site_options <- .resolve_options(ctx, flag_keys, std$site_params)
  detail <- .check_requirements(std$site_params, flag_keys, inputs, site_options)
  detail <- .resolve_apply(ctx, detail)
  .summarise_requirements(detail, std$site_params, std$problems)
}

#' @export
print.qaqc_flag_requirements <- function(x, ...) {
  cli::cli_h2("Flag requirements: {x$n_sites} site{?s}, {x$n_site_parameters} site-parameter{?s}")

  if (length(x$input_problems) > 0) {
    cli::cli_text("")
    cli::cli_text("{.strong Input problems:}")
    for (p in x$input_problems) cli::cli_alert_danger(p)
  }

  if (nrow(x$global_failures) > 0) {
    cli::cli_text("")
    cli::cli_text("{.strong Can't run anywhere:}")
    gf <- x$global_failures
    pad <- max(nchar(gf$flag))
    for (i in seq_len(nrow(gf))) {
      line <- paste0(formatC(gf$flag[i], width = -pad), "  ", gf$reason[i])
      if (!is.na(gf$decision[i])) line <- paste0(line, "  [", gf$decision[i], "]")
      cli::cli_alert_danger(line)
    }
  }

  if (nrow(x$decisions_needed) > 0) {
    cli::cli_text("")
    cli::cli_text("{.strong Decisions needed:}")
    dn <- x$decisions_needed
    pad <- max(nchar(dn$flag))
    for (i in seq_len(nrow(dn))) {
      cli::cli_alert_info(paste0(formatC(dn$flag[i], width = -pad), "  ", dn$reason[i]))
    }
  }

  if (nrow(x$warnings) > 0) {
    cli::cli_text("")
    cli::cli_text("{.strong Warnings:}")
    w <- x$warnings
    for (i in seq_len(nrow(w))) {
      cli::cli_alert_warning(paste0(w$site[i], ": ", w$flag[i], " - ", w$reason[i]))
    }
  }

  cli::cli_text("")
  if (length(x$passing_sites) > 0) {
    cli::cli_text("{.strong Sites passing every requirement ({length(x$passing_sites)}):}")
    cli::cli_verbatim(paste0("  ", paste(x$passing_sites, collapse = ", ")))
  } else {
    cli::cli_text("{.strong No site passes every requirement.}")
  }

  if (nrow(x$failures) > 0) {
    n_fail_sites <- length(unique(x$failures$site))
    cli::cli_text("")
    cli::cli_text("{.strong Site-parameters failing a requirement ({n_fail_sites} site{?s}):}")
    tbl <- as.data.frame(x$failures)
    if (all(is.na(tbl$decision))) {
      tbl$decision <- NULL
    } else {
      tbl$decision[is.na(tbl$decision)] <- ""
    }
    cli::cli_verbatim(.format_table(tbl))
  }
  invisible(x)
}

# Left-aligned plain text table that never wraps
.format_table <- function(tbl, indent = "  ") {
  tbl[] <- lapply(tbl, function(col) ifelse(is.na(col), "", as.character(col)))
  widths <- vapply(names(tbl), function(n) max(nchar(c(n, tbl[[n]]))), numeric(1))
  fmt_row <- function(values) {
    paste0(indent, trimws(paste(stringr::str_pad(values, widths, side = "right"), collapse = "  "), which = "right"))
  }
  c(fmt_row(names(tbl)), vapply(seq_len(nrow(tbl)), function(i) fmt_row(unlist(tbl[i, ])), character(1)))
}

# ---- Requirement checks -----------------------------------------------------

# Does a site have field notes? Mirrors the site matching in add_field_notes().
.site_has_notes <- function(site, notes_sites) {
  pattern <- paste(unlist(stringr::str_split(site, " ")), collapse = "|")
  any(grepl(pattern, notes_sites, ignore.case = TRUE))
}

.check_requirements <- function(site_params, flags, inputs, site_options) {
  sp <- site_params[c("site", "parameter")]
  params_at <- split(sp$parameter, sp$site)
  has_param <- function(site, param) param %in% params_at[[site]]
  n <- nrow(sp)

  result <- function(flag, status, reason = NA_character_, scope = "site_parameter") {
    tibble::tibble(site = sp$site, parameter = sp$parameter, flag = flag,
                   status = rep_len(status, n), reason = rep_len(reason, n),
                   scope = rep_len(scope, n))
  }
  global_fail <- function(flag, reason) result(flag, "fail", reason, "global")

  notes_ok <- is.null(inputs$problems$field_notes)
  site_notes <- if (notes_ok) {
    vapply(sp$site, .site_has_notes, logical(1), notes_sites = inputs$notes_sites)
  } else {
    rep(FALSE, n)
  }

  checks <- list()
  for (flag in flags) {
    checks[[flag]] <- switch(
      flag,
      field_notes = {
        if (!notes_ok) {
          global_fail(flag, inputs$problems$field_notes)
        } else {
          r <- result(flag, "pass")
          r$status[!site_notes] <- "fail"
          r$reason[!site_notes] <- "no field notes for this site"
          r$scope[!site_notes] <- "site"
          r
        }
      },
      missing = result(flag, "pass"),
      `repeat` = result(flag, "pass"),
      depth_shift = {
        post <- site_options$depth_shift[sp$site]
        r <- result(flag, "pass")
        uses_notes <- post == "TRUE"
        if (!notes_ok) {
          r$status[uses_notes] <- "fail"
          r$reason[uses_notes] <- paste0(inputs$problems$field_notes, " (needed when post2024 = TRUE)")
          r$scope[uses_notes] <- "global"
        } else {
          no_notes <- uses_notes & !site_notes
          r$status[no_notes] <- "fail"
          r$reason[no_notes] <- "no field notes for this site (needed when post2024 = TRUE)"
          r$scope[no_notes] <- "site"
        }
        if (!is.null(inputs$problems$level_shift_table)) {
          r$status[!uses_notes] <- "fail"
          r$reason[!uses_notes] <- paste0(inputs$problems$level_shift_table, " (needed when post2024 = FALSE)")
          r$scope[!uses_notes] <- "global"
        }
        r
      },
      drift = {
        r <- result(flag, "pass")
        na <- !sp$parameter %in% .qaqc_drift_parameters
        r$status[na] <- "not_applicable"
        r
      },
      spec = {
        if (!is.null(inputs$problems$spec_table)) {
          global_fail(flag, inputs$problems$spec_table)
        } else {
          r <- result(flag, "pass")
          bad <- !sp$parameter %in% names(inputs$spec_table)
          r$status[bad] <- "fail"
          r$reason[bad] <- "parameter not in `spec_table`"
          r
        }
      },
      seasonal = {
        if (!is.null(inputs$problems$threshold_table)) {
          global_fail(flag, inputs$problems$threshold_table)
        } else {
          have <- paste(inputs$threshold_table$site, inputs$threshold_table$parameter, sep = "\r")
          r <- result(flag, "pass")
          bad <- !paste(sp$site, sp$parameter, sep = "\r") %in% have
          r$status[bad] <- "fail"
          r$reason[bad] <- "no thresholds in `threshold_table`"
          r
        }
      },
      frozen = {
        r <- result(flag, "pass", scope = "site")
        bad <- !vapply(sp$site, has_param, logical(1), param = "Temperature")
        r$status[bad] <- "fail"
        r$reason[bad] <- "no Temperature at this site"
        r
      },
      unsubmerged = {
        method <- site_options$unsubmerged[sp$site]
        r <- result(flag, "pass", scope = "site")
        undecided <- is.na(method)
        r$status[undecided] <- "needs_decision"
        r$reason[undecided] <- "choose a `method` (depth, depth_sc, sc)"
        r$scope[undecided] <- "global"
        for (i in which(!undecided)) {
          needs <- .qaqc_unsubmerged_needs[[method[i]]]
          absent <- needs[!vapply(needs, has_param, logical(1), site = sp$site[i])]
          if (length(absent) > 0) {
            r$status[i] <- "fail"
            r$reason[i] <- paste0("method '", method[i], "' needs ", paste(absent, collapse = " and "),
                                  "; not at this site")
          }
        }
        r
      },
      malfunction = {
        if (!is.null(inputs$problems$malfunction_records)) {
          global_fail(flag, inputs$problems$malfunction_records)
        } else {
          result(flag, "pass")
        }
      }
    )
  }

  # The intersensor check always runs; it only warns.
  r <- result("intersensor check", "pass", scope = "site")
  no_temp <- !vapply(sp$site, has_param, logical(1), param = "Temperature")
  no_depth <- !vapply(sp$site, has_param, logical(1), param = "Depth")
  r$status[no_temp | no_depth] <- "warn"
  r$reason[no_temp & !no_depth] <- "no Temperature at this site; only Depth is used"
  r$reason[!no_temp & no_depth] <- "no Depth at this site; only Temperature is used"
  r$reason[no_temp & no_depth] <- "no Temperature or Depth at this site; check is skipped"
  checks[["intersensor check"]] <- r

  dplyr::bind_rows(checks)
}

# ---- Summary ----------------------------------------------------------------

.summarise_requirements <- function(detail, site_params, input_problems = character()) {
  sites <- sort(unique(site_params$site))

  gf <- detail[detail$status == "fail" & detail$scope == "global", ]
  gf <- gf[!duplicated(gf[c("flag", "reason")]), c("flag", "reason", "decision")]

  dn <- detail[detail$status == "needs_decision", ]
  dn <- dn[!duplicated(dn[c("flag", "reason")]), c("flag", "reason")]

  w <- detail[detail$status == "warn", ]
  w <- w[!duplicated(w[c("site", "flag", "reason")]), c("site", "flag", "reason")]
  w <- w[order(w$site, w$flag), ]

  fails <- detail[detail$status == "fail" & detail$scope != "global", ]
  passing <- setdiff(sites, unique(fails$site))

  collapsed <- list()
  for (s in sort(unique(fails$site))) {
    fs <- fails[fails$site == s, ]
    for (f in unique(fs$flag)) {
      ff <- fs[fs$flag == f, ]
      n_applicable <- sum(detail$site == s & detail$flag == f & detail$status != "not_applicable")
      for (rsn in unique(ff$reason)) {
        fr <- ff[ff$reason == rsn, ]
        dec <- unique(fr$decision)
        dec <- if (length(dec) == 1) dec else NA_character_
        if (nrow(fr) == n_applicable && n_applicable > 1) {
          collapsed[[length(collapsed) + 1]] <- tibble::tibble(
            site = s, parameter = paste0("all parameters (", n_applicable, ")"),
            flag = f, reason = rsn, decision = dec)
        } else {
          collapsed[[length(collapsed) + 1]] <- tibble::tibble(
            site = s, parameter = fr$parameter, flag = f, reason = rsn, decision = fr$decision)
        }
      }
    }
  }
  failures <- dplyr::bind_rows(
    tibble::tibble(site = character(), parameter = character(), flag = character(),
                   reason = character(), decision = character()),
    collapsed)
  failures <- failures[order(failures$site, !startsWith(failures$parameter, "all parameters"),
                             failures$parameter, failures$flag), ]

  structure(
    list(
      detail = detail,
      n_sites = length(sites),
      n_site_parameters = nrow(site_params),
      input_problems = input_problems,
      global_failures = gf,
      decisions_needed = dn,
      warnings = w,
      passing_sites = passing,
      failures = failures
    ),
    class = "qaqc_flag_requirements"
  )
}
