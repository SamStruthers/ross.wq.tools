#' @title Get the decisions used by apply_qaqc_flags()
#' @export
#'
#' @description
#' Returns the decisions table attached to the output of [apply_qaqc_flags()]:
#' every option chosen and every flag skipped, with where each value came from.
#' The table has the same format as the `decisions` argument of
#' [apply_qaqc_flags()], so it can be saved with [readr::write_csv()] and used
#' to repeat the run.
#'
#' @param x The output of [apply_qaqc_flags()].
#'
#' @returns A tibble with the columns `flag`, `site`, `parameter`, `argument`,
#' `value` and `source`. `site` and `parameter` may be `"all"`. `source` is one
#' of `"flag_options"`, `"file"`, `"prompt"`, `"default"` or `"skip"` (skipped
#' because `on_missing = "skip"`).
#'
#' @seealso [apply_qaqc_flags()]
#' @seealso [flag_report()]

flag_decisions <- function(x) {
  out <- attr(x, "flag_decisions")
  if (is.null(out)) {
    cli::cli_abort("{.arg x} has no decisions attached. Is it the output of {.fn apply_qaqc_flags}?")
  }
  out
}

#' @title Get the flag report from apply_qaqc_flags()
#' @export
#'
#' @description
#' Returns the requirements report attached to the output of
#' [apply_qaqc_flags()]. Printing it gives the same short summary as
#' [check_flag_requirements()]; `$detail` holds one row per site-parameter and
#' flag, including whether the flag was applied.
#'
#' @param x The output of [apply_qaqc_flags()].
#'
#' @returns An object of class `qaqc_flag_requirements`.
#'
#' @seealso [apply_qaqc_flags()]
#' @seealso [flag_decisions()]

flag_report <- function(x) {
  out <- attr(x, "flag_report")
  if (is.null(out)) {
    cli::cli_abort("{.arg x} has no report attached. Is it the output of {.fn apply_qaqc_flags}?")
  }
  out
}

# ---- Internal helpers -------------------------------------------------------

.decision_columns <- c("flag", "site", "parameter", "argument", "value", "source")

.empty_decisions <- function() {
  tibble::tibble(flag = character(), site = character(), parameter = character(),
                 argument = character(), value = character(), source = character())
}

.new_decision <- function(flag, site, parameter, argument, value, source) {
  tibble::tibble(flag = flag, site = site, parameter = parameter,
                 argument = argument, value = as.character(value), source = source)
}

# Read a decisions tibble or CSV path into the standard format
.read_decisions <- function(decisions, flags_all = .qaqc_flag_keys) {
  if (is.null(decisions)) {
    return(.empty_decisions())
  }
  if (is.character(decisions) && length(decisions) == 1) {
    if (!file.exists(decisions)) {
      cli::cli_abort("Decisions file not found: {.file {decisions}}")
    }
    decisions <- readr::read_csv(decisions,
                                 col_types = readr::cols(.default = readr::col_character()),
                                 progress = FALSE)
  }
  if (!is.data.frame(decisions)) {
    cli::cli_abort("{.arg decisions} must be a data frame or the path to a decisions CSV.")
  }
  needed <- c("flag", "site", "parameter", "argument", "value")
  missing_cols <- setdiff(needed, names(decisions))
  if (length(missing_cols) > 0) {
    cli::cli_abort("{.arg decisions} is missing column{?s} {.field {missing_cols}}.")
  }
  out <- tibble::as_tibble(decisions)[needed]
  out[] <- lapply(out, as.character)
  out$site[is.na(out$site) | out$site == ""] <- "all"
  out$parameter[is.na(out$parameter) | out$parameter == ""] <- "all"
  out$source <- "file"

  unknown <- setdiff(unique(out$flag), flags_all)
  if (length(unknown) > 0) {
    cli::cli_abort("{.arg decisions} refers to unknown flag{?s} {.val {unknown}}.")
  }
  for (i in seq_len(nrow(out))) {
    .validate_decision_value(out$flag[i], out$argument[i], out$value[i], "decisions")
  }
  out
}

# Convert flag_options (a named list of named lists) into decision rows
.flag_options_to_decisions <- function(flag_options) {
  if (is.null(flag_options)) {
    return(.empty_decisions())
  }
  if (!is.list(flag_options) || is.null(names(flag_options)) || any(names(flag_options) == "")) {
    cli::cli_abort(c("{.arg flag_options} must be a named list of named lists.",
                     "i" = "For example: {.code list(unsubmerged = list(method = \"depth_sc\"))}"))
  }
  unknown <- setdiff(names(flag_options), .qaqc_flag_keys)
  if (length(unknown) > 0) {
    cli::cli_abort("{.arg flag_options} refers to unknown flag{?s} {.val {unknown}}.")
  }
  rows <- list()
  for (flag in names(flag_options)) {
    opts <- flag_options[[flag]]
    if (!is.list(opts) || is.null(names(opts)) || any(names(opts) == "")) {
      cli::cli_abort("{.code flag_options${flag}} must be a named list, e.g. {.code list(apply = FALSE)}.")
    }
    for (argument in names(opts)) {
      value <- opts[[argument]]
      if (length(value) != 1) {
        cli::cli_abort("{.code flag_options${flag}${argument}} must be a single value.")
      }
      value <- as.character(value)
      .validate_decision_value(flag, argument, value, "flag_options")
      rows[[length(rows) + 1]] <- .new_decision(flag, "all", "all", argument, value, "flag_options")
    }
  }
  dplyr::bind_rows(.empty_decisions(), rows)
}

.validate_decision_value <- function(flag, argument, value, where) {
  if (argument == "apply") {
    if (!value %in% c("TRUE", "FALSE")) {
      cli::cli_abort("In {.arg {where}}, {.code apply} for {.val {flag}} must be TRUE or FALSE, not {.val {value}}.")
    }
    return(invisible(TRUE))
  }
  spec <- .qaqc_flag_options[[flag]][[argument]]
  if (is.null(spec)) {
    valid <- c("apply", names(.qaqc_flag_options[[flag]]))
    cli::cli_abort("In {.arg {where}}, {.val {flag}} has no option {.val {argument}}. Valid: {.val {valid}}.")
  }
  if (!value %in% spec$choices) {
    cli::cli_abort("In {.arg {where}}, {.code {flag}: {argument}} must be one of {.val {spec$choices}}, not {.val {value}}.")
  }
  invisible(TRUE)
}

# Find the most specific matching decision. flag_options rows win over file rows.
.lookup_decision <- function(ctx, flag, site, parameter, argument) {
  for (tbl in list(ctx$flag_options, ctx$new, ctx$file)) {
    hit <- .match_decision(tbl, flag, site, parameter, argument)
    if (!is.null(hit)) {
      return(hit)
    }
  }
  NULL
}

.match_decision <- function(tbl, flag, site, parameter, argument) {
  if (is.null(tbl) || nrow(tbl) == 0) {
    return(NULL)
  }
  keep <- tbl$flag == flag & tbl$argument == argument &
    tbl$site %in% c(site, "all") & tbl$parameter %in% c(parameter, "all")
  hits <- tbl[keep, ]
  if (nrow(hits) == 0) {
    return(NULL)
  }
  score <- (hits$site != "all") * 2 + (hits$parameter != "all")
  hits[which.max(score), ]
}

.record_decision <- function(ctx, flag, site, parameter, argument, value, source) {
  ctx$new <- dplyr::bind_rows(ctx$new, .new_decision(flag, site, parameter, argument, value, source))
  invisible(ctx)
}

# Combine the decisions that were used into one table for saving
.final_decisions <- function(ctx) {
  keys <- c("flag", "site", "parameter", "argument")
  out <- dplyr::bind_rows(.empty_decisions(), ctx$flag_options, ctx$new, ctx$file)
  out <- out[!duplicated(out[keys]), ]
  out[order(out$flag, out$site != "all", out$site,
            out$parameter != "all", out$parameter, out$argument), ]
}

# Create the context used while resolving decisions
.new_decision_context <- function(flag_options, decisions, on_missing) {
  ctx <- new.env(parent = emptyenv())
  ctx$flag_options <- .flag_options_to_decisions(flag_options)
  ctx$file <- .read_decisions(decisions)
  ctx$new <- .empty_decisions()
  ctx$on_missing <- on_missing
  ctx$unresolved <- character()
  ctx
}

# What to do with a decision nobody has made: "prompt", "skip", "error" or
# "none" (record nothing; used by check_flag_requirements())
.missing_action <- function(ctx) {
  if (ctx$on_missing == "prompt" && !interactive()) {
    return("error")
  }
  ctx$on_missing
}

.prompt_menu <- function(choices, title) {
  selection <- utils::menu(choices, title = title)
  if (selection == 0) {
    cli::cli_abort("No selection made; stopping.")
  }
  selection
}
