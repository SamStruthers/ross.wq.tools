#' @title Apply a set of QAQC flags to water quality sensor data
#' @export
#'
#' @description
#' Runs the single site-parameter and site-level quality control flags in one
#' call. The function:
#'
#' 1. checks the input: every site-parameter must have `DT_round`, `site`,
#'    `parameter`, `units` and `mean`, with exactly one row per
#'    `data_interval`. If not, it stops and asks you to run the data through
#'    [tidy_api_data()] first;
#' 2. converts `DT_round` to UTC, adds `DT_join` and `flag`, joins field notes
#'    and runs [generate_summary_statistics()];
#' 3. checks what each selected flag needs at every site-parameter (see
#'    [check_flag_requirements()]);
#' 4. resolves every decision: options such as the `unsubmerged` method, and
#'    whether to proceed without a flag where it can't run. Values come from
#'    `flag_options`, then `decisions`, then a prompt (or `on_missing`);
#' 5. applies the flags in a fixed order:
#'    field_notes, missing, repeat, depth_shift, drift, spec, seasonal (per
#'    site-parameter); frozen, intersensor check, unsubmerged (per site);
#'    malfunction (per site-parameter). The intersensor check
#'    ([intersensor_check()]) always runs.
#'
#' The output goes straight into [network_check()]; see the *Applying QAQC
#' Flags* vignette.
#'
#' @param sensor_data A data frame, or a list of site-parameter data frames
#' (such as the output of [tidy_api_data()]), with the columns `DT_round`
#' (POSIXct), `site`, `parameter`, `units` and `mean`. API clean-up (removing
#' unwanted equipment, fixing site names) should be done beforehand.
#' @param flags Flags to apply, as a comma separated string such as
#' `"field_notes,missing,repeat"`, a character vector, or `"all"`. See
#' [flag_catalog()] for the keys. Order does not matter.
#' @param data_interval The expected time step of the data, e.g.
#' `"15 minutes"`. Used to check that every site-parameter is regular.
#' @param field_notes Field notes in the format produced by
#' [grab_mWater_sensor_notes()]. If `DT_join` or `last_site_visit` are missing
#' they are created from `DT_round`. Needed by `field_notes` and by
#' `depth_shift` with `post2024 = TRUE`.
#' @param malfunction_records Malfunction records in the format produced by
#' [grab_mWater_malfunction_notes()]. Needed by `malfunction`.
#' @param spec_table Sensor specification thresholds. One of:
#' - a data frame or tibble with the columns `parameter`, `min` and `max`
#'   (one row per parameter);
#' - the path to a CSV (`.csv`), Excel (`.xlsx`, `.xls`; first sheet) or
#'   parquet (`.parquet`) file with those columns;
#' - the path to a YAML file, or a named list, in the format of
#'   `inst/qaqc_files/sensor_spec_thresholds.yml`.
#'
#' `NULL` uses the YAML file shipped with the package.
#' @param threshold_table Seasonal thresholds from [make_threshold_table()],
#' needed by `seasonal`: a data frame or tibble, or the path to a CSV, Excel
#' (`.xlsx`, `.xls`; first sheet) or parquet file. Must have the columns
#' `site`, `parameter`, `season`, `t_mean01`, `t_mean99`,
#' `t_slope_behind_01` and `t_slope_behind_99`.
#' @param level_shift_table Table of sonde moves, only needed by `depth_shift`
#' with `post2024 = FALSE`. See [add_depth_shift_flag()].
#' @param flag_options A named list of options per flag, e.g.
#' `list(unsubmerged = list(method = "depth_sc"), seasonal = list(apply = FALSE))`.
#' These apply to every site and take priority over `decisions`.
#' @param decisions A decisions table or the path to a decisions CSV, such as
#' one saved by an earlier run (`save_decisions`). Columns: `flag`, `site`,
#' `parameter`, `argument`, `value`. `site` and `parameter` may be `"all"`; the
#' most specific matching row is used. Skipping a flag is
#' `argument = "apply", value = "FALSE"`.
#' @param save_decisions Optional path to write the decisions used in this run
#' as a CSV.
#' @param on_missing What to do when a decision has no value: `"prompt"` asks
#' (and behaves like `"error"` when R is not interactive), `"skip"` proceeds
#' without the flag and records that, and `"error"` stops and lists every
#' unresolved decision.
#' @param parallel `TRUE` to flag site-parameters in parallel with
#' \pkg{furrr}. Set a parallel plan first, for example
#' `future::plan(future::multisession, workers = 4)`; the function stops if
#' the current plan has only one worker. The per site-parameter flags
#' (field_notes to seasonal) run in parallel; the site-level flags and
#' malfunction run afterwards in the main session. Results are identical to
#' `parallel = FALSE`. Each worker needs a copy of the data, so memory use
#' grows with the number of workers. Call `future::plan(future::sequential)`
#' when you're done to close the workers. Default `FALSE`.
#'
#' @returns A named list of site-parameter data frames (`"site-parameter"`),
#' ordered by site, ready for [network_check()]. Flags are in the `flag`
#' column, sonde moves in `depth_change` and reported malfunctions in
#' `mal_flag`. The decisions and the requirements report are attached; get them
#' with [flag_decisions()] and [flag_report()].
#'
#' @examples
#' # See vignette("applying_flags")
#' @seealso [check_flag_requirements()]
#' @seealso [flag_catalog()]
#' @seealso [network_check()]

apply_qaqc_flags <- function(sensor_data,
                             flags = "all",
                             data_interval = "15 minutes",
                             field_notes = NULL,
                             malfunction_records = NULL,
                             spec_table = NULL,
                             threshold_table = NULL,
                             level_shift_table = NULL,
                             flag_options = NULL,
                             decisions = NULL,
                             save_decisions = NULL,
                             on_missing = c("prompt", "skip", "error"),
                             parallel = FALSE) {
  on_missing <- match.arg(on_missing)
  flag_keys <- .parse_flags(flags)
  # Fail fast if parallel = TRUE but no future plan is set
  .check_parallel_setup(parallel)
  # Read and validate flag_options and decisions before the slower input check
  ctx <- .new_decision_context(flag_options, decisions, on_missing)

  cli::cli_h2("Checking input")
  std <- .standardize_sensor_data(sensor_data, data_interval, abort_on_problems = TRUE)
  inputs <- .prepare_inputs(field_notes, malfunction_records, spec_table,
                            threshold_table, level_shift_table)

  # Show the requirements as they stand before asking anything
  site_options <- .resolve_options(ctx, flag_keys, std$site_params, action = "none")
  detail <- .check_requirements(std$site_params, flag_keys, inputs, site_options)
  print(.summarise_requirements(.resolve_apply(ctx, detail, action = "none"), std$site_params))

  # Resolve options (may prompt), then re-check with the chosen options and
  # resolve which flags can't run
  site_options <- .resolve_options(ctx, flag_keys, std$site_params)
  detail <- .check_requirements(std$site_params, flag_keys, inputs, site_options)
  detail <- .resolve_apply(ctx, detail)

  if (length(ctx$unresolved) > 0) {
    cli::cli_abort(c(
      "These decisions have no value:",
      stats::setNames(ctx$unresolved, rep("x", length(ctx$unresolved))),
      "i" = "Supply them with {.arg flag_options} or {.arg decisions}, or use {.code on_missing = \"skip\"}."
    ))
  }

  decisions_used <- .final_decisions(ctx)
  if (!is.null(save_decisions)) {
    readr::write_csv(decisions_used, save_decisions, na = "")
    cli::cli_alert_success("Decisions saved to {.file {save_decisions}}")
  }

  cli::cli_h2("Applying flags")
  flagged <- .run_flags(std$data, std$site_params, detail, inputs, site_options, parallel = parallel)

  report <- .summarise_requirements(detail, std$site_params)
  attr(flagged, "flag_decisions") <- decisions_used
  attr(flagged, "flag_report") <- report
  cli::cli_alert_success("Flagged {length(flagged)} site-parameter{?s}.")
  flagged
}

# ---- Input checks -----------------------------------------------------------

.standardize_sensor_data <- function(sensor_data, data_interval, abort_on_problems = TRUE) {
  if (is.data.frame(sensor_data)) {
    df <- sensor_data
  } else if (is.list(sensor_data)) {
    df <- dplyr::bind_rows(sensor_data)
  } else {
    cli::cli_abort("{.arg sensor_data} must be a data frame or a list of data frames.")
  }
  df <- tibble::as_tibble(df)

  needed <- c("DT_round", "site", "parameter", "units", "mean")
  missing_cols <- setdiff(needed, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c("{.arg sensor_data} is missing column{?s} {.field {missing_cols}}.",
                     "i" = "Needed: {.field {needed}}. See {.fn tidy_api_data}."))
  }
  if (!inherits(df$DT_round, "POSIXct")) {
    cli::cli_abort("{.field DT_round} must be a date-time (POSIXct) column.")
  }

  interval_secs <- suppressWarnings(as.numeric(lubridate::duration(data_interval)))
  if (length(interval_secs) != 1 || is.na(interval_secs) || interval_secs <= 0) {
    cli::cli_abort("{.arg data_interval} must be a time step such as {.val 15 minutes}.")
  }

  tz <- attr(df$DT_round, "tzone")
  if (is.null(tz) || identical(tz, "")) tz <- "the session time zone"
  if (!identical(tz, "UTC")) {
    df$DT_round <- lubridate::with_tz(df$DT_round, "UTC")
    cli::cli_alert_info("Converted {.field DT_round} from {tz} to UTC.")
  }

  df <- df[!is.na(df$site) & !is.na(df$parameter), ]
  df <- df[order(df$site, df$parameter, df$DT_round), ]
  df$DT_join <- as.character(df$DT_round)
  df$flag <- if ("flag" %in% names(df)) as.character(df$flag) else NA_character_

  # Check each site-parameter is regular
  groups <- split(seq_len(nrow(df)), list(df$site, df$parameter), drop = TRUE, sep = "\r")
  problems <- character()
  for (g in names(groups)) {
    t <- as.numeric(df$DT_round[groups[[g]]])
    dups <- sum(duplicated(t))
    steps <- diff(unique(t))
    off <- sum(steps != interval_secs)
    if (dups > 0 || off > 0) {
      label <- sub("\r", "-", g, fixed = TRUE)
      bits <- character()
      if (dups > 0) {
        first_dup <- format(df$DT_round[groups[[g]]][duplicated(t)][1], "%Y-%m-%d %H:%M:%S UTC")
        bits <- c(bits, paste0(dups, " duplicated timestamp", if (dups > 1) "s", " (first at ", first_dup, ")"))
      }
      if (off > 0) {
        typical <- stats::median(steps)
        if (!is.na(typical) && typical != interval_secs) {
          bits <- c(bits, paste0("data look like ", typical / 60, " minute data"))
        } else {
          bits <- c(bits, paste0(off, " gap", if (off > 1) "s", " or irregular step", if (off > 1) "s"))
        }
      }
      problems <- c(problems, paste0(label, ": ", paste(bits, collapse = "; ")))
    }
  }

  n_groups <- length(groups)
  if (length(problems) > 0) {
    if (abort_on_problems) {
      shown <- utils::head(problems, 20)
      more <- length(problems) - length(shown)
      cli::cli_abort(c(
        "Site-parameters not at a regular time step of {data_interval} ({length(problems)} of {n_groups}):",
        stats::setNames(shown, rep(" ", length(shown))),
        if (more > 0) c(" " = paste0("... and ", more, " more")),
        "i" = "Run these through {.code tidy_api_data(summarize_interval = \"{data_interval}\")}, or remove the duplicate rows, then try again.",
        "i" = "If your data use a different time step, set {.arg data_interval} to match."
      ), call = NULL)
    }
  } else {
    cli::cli_alert_success("{n_groups} site-parameter{?s}, all at a regular time step of {data_interval}.")
  }

  site_params <- unique(df[c("site", "parameter")])
  site_params <- site_params[order(site_params$site, site_params$parameter), ]
  data <- split(df, list(df$site, df$parameter), drop = TRUE, sep = "-")
  data <- data[paste(site_params$site, site_params$parameter, sep = "-")]

  list(data = data, site_params = site_params, problems = problems)
}

# Read and check the external inputs. Problems are recorded rather than raised
# so the requirements check can report them per flag.
.prepare_inputs <- function(field_notes, malfunction_records, spec_table,
                            threshold_table, level_shift_table) {
  problems <- list()
  missing_cols <- function(df, name) {
    setdiff(.qaqc_required_columns[[name]], names(df))
  }
  col_problem <- function(name, cols) {
    paste0("`", name, "` is missing column", if (length(cols) > 1) "s", " ", paste(cols, collapse = ", "))
  }

  # Field notes
  notes_sites <- character()
  if (is.null(field_notes)) {
    problems$field_notes <- "no `field_notes` supplied"
  } else if (!is.data.frame(field_notes)) {
    problems$field_notes <- "`field_notes` is not a data frame"
  } else {
    field_notes <- tibble::as_tibble(field_notes)
    for (col in c("DT_round", "last_site_visit")) {
      if (col %in% names(field_notes) && inherits(field_notes[[col]], "POSIXct")) {
        field_notes[[col]] <- lubridate::with_tz(field_notes[[col]], "UTC")
      }
    }
    if ("DT_round" %in% names(field_notes)) {
      if (!"DT_join" %in% names(field_notes)) field_notes$DT_join <- as.character(field_notes$DT_round)
      if (!"last_site_visit" %in% names(field_notes)) field_notes$last_site_visit <- field_notes$DT_round
    }
    cols <- missing_cols(field_notes, "field_notes")
    if (length(cols) > 0) {
      problems$field_notes <- col_problem("field_notes", cols)
    } else {
      notes_sites <- unique(field_notes$site)
    }
  }

  # Malfunction records
  if (is.null(malfunction_records)) {
    problems$malfunction_records <- "no `malfunction_records` supplied"
  } else if (!is.data.frame(malfunction_records)) {
    problems$malfunction_records <- "`malfunction_records` is not a data frame"
  } else {
    cols <- missing_cols(malfunction_records, "malfunction_records")
    if (length(cols) > 0) problems$malfunction_records <- col_problem("malfunction_records", cols)
  }

  # Spec table: a YAML file or list (parameter -> min/max), or a table with
  # `parameter`, `min` and `max` (data frame, CSV, Excel or parquet), which is
  # converted to the list format add_spec_flag() uses
  if (is.null(spec_table)) {
    spec_table <- system.file("qaqc_files", "sensor_spec_thresholds.yml", package = "ross.wq.tools")
  }
  spec <- .read_table_input(spec_table, "spec_table", allow_yaml = TRUE)
  if (!is.null(spec$problem)) {
    problems$spec_table <- spec$problem
    spec_table <- list()
  } else if (is.data.frame(spec$value)) {
    cols <- missing_cols(spec$value, "spec_table")
    if (length(cols) > 0) {
      problems$spec_table <- col_problem("spec_table", cols)
      spec_table <- list()
    } else {
      spec_table <- .spec_table_to_list(spec$value)
    }
  } else {
    spec_table <- spec$value
  }

  # Threshold table: data frame, CSV, Excel or parquet
  if (is.null(threshold_table)) {
    problems$threshold_table <- "no `threshold_table` supplied"
  } else {
    thr <- .read_table_input(threshold_table, "threshold_table")
    if (!is.null(thr$problem)) {
      problems$threshold_table <- thr$problem
      threshold_table <- NULL
    } else {
      threshold_table <- thr$value
      cols <- missing_cols(threshold_table, "threshold_table")
      if (length(cols) > 0) problems$threshold_table <- col_problem("threshold_table", cols)
    }
  }

  # Level shift table (only used with post2024 = FALSE)
  if (is.null(level_shift_table)) {
    problems$level_shift_table <- "no `level_shift_table` supplied"
  } else if (!is.data.frame(level_shift_table)) {
    problems$level_shift_table <- "`level_shift_table` is not a data frame"
  } else {
    cols <- missing_cols(level_shift_table, "level_shift_table")
    if (length(cols) > 0) problems$level_shift_table <- col_problem("level_shift_table", cols)
  }

  list(field_notes = field_notes, notes_sites = notes_sites,
       malfunction_records = malfunction_records, spec_table = spec_table,
       threshold_table = threshold_table, level_shift_table = level_shift_table,
       problems = problems)
}

# Read a table given as a data frame or a path to a CSV, Excel (.xlsx/.xls) or
# parquet file. With `allow_yaml = TRUE` (spec table), a list or a YAML file is
# also accepted and returned as a list. Returns list(value, problem).
.read_table_input <- function(x, name, allow_yaml = FALSE) {
  formats <- if (allow_yaml) "a data frame, a list, or the path to a CSV, Excel, parquet or YAML file"
             else "a data frame or the path to a CSV, Excel or parquet file"
  fail <- function(msg) list(value = NULL, problem = msg)

  if (is.data.frame(x)) return(list(value = tibble::as_tibble(x), problem = NULL))
  if (allow_yaml && is.list(x)) return(list(value = x, problem = NULL))
  if (!is.character(x) || length(x) != 1) return(fail(paste0("`", name, "` must be ", formats)))
  if (!file.exists(x)) return(fail(paste0("`", name, "` file not found")))

  ext <- tolower(tools::file_ext(x))
  value <- tryCatch(
    switch(ext,
           csv = readr::read_csv(x, show_col_types = FALSE, progress = FALSE),
           xlsx = , xls = readxl::read_excel(x),
           parquet = arrow::read_parquet(x),
           yml = , yaml = if (allow_yaml) yaml::read_yaml(x) else NULL,
           NULL),
    error = function(e) structure(conditionMessage(e), class = "read_error")
  )
  if (inherits(value, "read_error")) {
    return(fail(paste0("couldn't read `", name, "`: ", value)))
  }
  if (is.null(value)) {
    return(fail(paste0("`", name, "` must be ", formats, " (got a .", ext, " file)")))
  }
  if (is.data.frame(value)) value <- tibble::as_tibble(value)
  list(value = value, problem = NULL)
}

# Convert a spec table with `parameter`, `min`, `max` columns to the list
# format used by add_spec_flag(): list(<parameter> = list(min = , max = ))
.spec_table_to_list <- function(tbl) {
  tbl <- tbl[!is.na(tbl$parameter), ]
  stats::setNames(
    lapply(seq_len(nrow(tbl)), function(i) list(min = tbl$min[[i]], max = tbl$max[[i]])),
    tbl$parameter
  )
}

# ---- Decisions --------------------------------------------------------------

# Resolve per-site option values. Returns a list of named character vectors.
.resolve_options <- function(ctx, flags, site_params, action = .missing_action(ctx)) {
  sites <- sort(unique(site_params$site))
  out <- list()

  if ("depth_shift" %in% flags) {
    post <- stats::setNames(rep(NA_character_, length(sites)), sites)
    for (s in sites) {
      hit <- .lookup_decision(ctx, "depth_shift", s, "all", "post2024")
      if (!is.null(hit)) post[s] <- hit$value
    }
    if (anyNA(post)) {
      default <- .qaqc_flag_options$depth_shift$post2024$default
      .record_decision(ctx, "depth_shift", "all", "all", "post2024", default, "default")
      post[is.na(post)] <- default
    }
    out$depth_shift <- post
  }

  if ("unsubmerged" %in% flags) {
    method <- stats::setNames(rep(NA_character_, length(sites)), sites)
    skipped <- stats::setNames(rep(FALSE, length(sites)), sites)
    for (s in sites) {
      hit <- .lookup_decision(ctx, "unsubmerged", s, "all", "method")
      if (!is.null(hit)) method[s] <- hit$value
      skip <- .lookup_decision(ctx, "unsubmerged", s, "all", "apply")
      skipped[s] <- !is.null(skip) && skip$value == "FALSE"
    }
    todo <- sites[is.na(method) & !skipped]
    if (length(todo) > 0) {
      method[todo] <- .decide_unsubmerged_method(ctx, todo, sites, site_params, action)
    }
    out$unsubmerged <- method
  }
  out
}

.decide_unsubmerged_method <- function(ctx, todo, sites, site_params, action) {
  scope_site <- if (length(todo) == length(sites)) "all" else todo
  if (action == "none") {
    return(rep(NA_character_, length(todo)))
  }
  if (action == "error") {
    ctx$unresolved <- c(ctx$unresolved, paste0("unsubmerged: choose a `method` for ",
                                               if (identical(scope_site, "all")) "all sites" else paste(todo, collapse = ", ")))
    return(rep(NA_character_, length(todo)))
  }
  if (action == "skip") {
    for (s in scope_site) .record_decision(ctx, "unsubmerged", s, "all", "apply", "FALSE", "skip")
    return(rep(NA_character_, length(todo)))
  }

  # Prompt
  has <- function(site, param) any(site_params$site == site & site_params$parameter == param)
  avail <- data.frame(
    site = todo,
    Depth = vapply(todo, has, logical(1), param = "Depth"),
    `Specific Conductivity` = vapply(todo, has, logical(1), param = "Specific Conductivity"),
    check.names = FALSE
  )
  works <- function(m) {
    needs <- .qaqc_unsubmerged_needs[[m]]
    apply(avail[needs], 1, all)
  }
  methods <- c("depth", "depth_sc", "sc")
  n_ok <- vapply(methods, function(m) sum(works(m)), numeric(1))
  recommended <- if (n_ok[["depth_sc"]] == length(todo)) "depth_sc" else methods[which.max(n_ok)]
  labels <- vapply(methods, function(m) {
    note <- if (n_ok[[m]] == length(todo)) {
      paste0("available at all ", length(todo), " site", if (length(todo) > 1) "s")
    } else {
      paste0("unavailable at ", length(todo) - n_ok[[m]], " of ", length(todo), " sites")
    }
    paste0(m, "  (", note, if (m == recommended) "; recommended", ")")
  }, character(1))

  cli::cli_h2("unsubmerged: method")
  shown <- avail
  shown$Depth <- ifelse(shown$Depth, "yes", "no")
  shown$`Specific Conductivity` <- ifelse(shown$`Specific Conductivity`, "yes", "no")
  cli::cli_verbatim(.format_table(shown))
  choice <- .prompt_menu(c(labels, "Choose per site", "Skip `unsubmerged`"),
                         title = "Which method should `unsubmerged` use?")

  if (choice <= 3) {
    m <- methods[choice]
    for (s in scope_site) .record_decision(ctx, "unsubmerged", s, "all", "method", m, "prompt")
    return(rep(m, length(todo)))
  }
  if (choice == 5) {
    for (s in scope_site) .record_decision(ctx, "unsubmerged", s, "all", "apply", "FALSE", "prompt")
    return(rep(NA_character_, length(todo)))
  }
  chosen <- character(length(todo))
  for (i in seq_along(todo)) {
    s <- todo[i]
    pick <- .prompt_menu(c(methods, "Skip `unsubmerged` at this site"),
                         title = paste0("Method for ", s, " (Depth: ", shown$Depth[i],
                                        ", Specific Conductivity: ", shown$`Specific Conductivity`[i], ")"))
    if (pick <= 3) {
      chosen[i] <- methods[pick]
      .record_decision(ctx, "unsubmerged", s, "all", "method", methods[pick], "prompt")
    } else {
      chosen[i] <- NA_character_
      .record_decision(ctx, "unsubmerged", s, "all", "apply", "FALSE", "prompt")
    }
  }
  chosen
}

# Decide whether each flag is applied at each site-parameter. Adds the columns
# `applied` and `decision` to the requirements detail.
.resolve_apply <- function(ctx, detail, action = .missing_action(ctx)) {
  detail$applied <- FALSE
  detail$decision <- NA_character_
  pending <- logical(nrow(detail))

  for (i in seq_len(nrow(detail))) {
    status <- detail$status[i]
    if (status == "not_applicable" || detail$flag[i] == "intersensor check") {
      detail$applied[i] <- status != "not_applicable"
      next
    }
    hit <- .lookup_decision(ctx, detail$flag[i], detail$site[i], detail$parameter[i], "apply")
    if (!is.null(hit) && hit$value == "FALSE") {
      detail$decision[i] <- paste0("skip (", hit$source, ")")
    } else if (status %in% c("pass", "warn")) {
      detail$applied[i] <- TRUE
    } else if (status == "fail") {
      if (!is.null(hit)) detail$decision[i] <- "apply = TRUE, but the requirement is not met"
      pending[i] <- is.null(hit)
    }
  }

  if (action == "none" || !any(pending)) {
    return(detail)
  }

  for (flag in unique(detail$flag[pending])) {
    rows <- which(pending & detail$flag == flag)
    fails <- detail[rows, ]
    if (action == "error") {
      where <- if (all(fails$scope == "global")) "can't run" else
        paste0("can't run at ", length(rows), " site-parameter", if (length(rows) > 1) "s")
      ctx$unresolved <- c(ctx$unresolved, paste0(flag, ": ", where, " (",
                                                 paste(unique(fails$reason), collapse = "; "), ")"))
      next
    }
    source <- action
    if (action == "prompt") {
      .describe_failures(flag, fails, detail)
      choice <- .prompt_menu(
        c(paste0("Proceed without `", flag, "` for ",
                 if (all(fails$scope == "global")) "all site-parameters" else
                   paste0("these ", length(rows), " site-parameter", if (length(rows) > 1) "s")),
          paste0("Stop so I can ", .fix_hint(flag))),
        title = paste0("How should `", flag, "` be handled?"))
      if (choice == 2) {
        hint <- .fix_hint(flag)
        cli::cli_abort("Stopped so you can {hint} for {.val {flag}}.", call = NULL)
      }
      source <- "prompt"
    }
    .record_skips(ctx, flag, fails, detail, source)
    detail$decision[rows] <- paste0("skip (", source, ")")
  }
  detail
}

.fix_hint <- function(flag) {
  switch(flag,
         field_notes = "supply `field_notes`",
         depth_shift = "supply field notes or a `level_shift_table`",
         spec = "add the parameters to `spec_table`",
         seasonal = "add thresholds (see the Creating Thresholds vignette)",
         frozen = "add Temperature data",
         unsubmerged = "add data or choose a different method",
         malfunction = "supply `malfunction_records`",
         "fix this")
}

.describe_failures <- function(flag, fails, detail) {
  cli::cli_h2(flag)
  if (all(fails$scope == "global")) {
    cli::cli_text("{.code {flag}} can't run: {unique(fails$reason)}.")
    return(invisible())
  }
  cli::cli_text("{.code {flag}} can't run at {nrow(fails)} site-parameter{?s}:")
  lines <- character()
  for (rsn in unique(fails$reason)) {
    fr <- fails[fails$reason == rsn, ]
    for (s in sort(unique(fr$site))) {
      n_app <- sum(detail$site == s & detail$flag == flag & detail$status != "not_applicable")
      params <- fr$parameter[fr$site == s]
      what <- if (length(params) == n_app && n_app > 1) paste0("all ", n_app, " parameters") else paste(params, collapse = ", ")
      lines <- c(lines, paste0(s, ": ", what, " - ", rsn))
    }
  }
  cli::cli_verbatim(paste0("  ", lines))
  invisible()
}

# Record "proceed without" decisions as compactly as possible
.record_skips <- function(ctx, flag, fails, detail, source) {
  if (all(fails$scope == "global")) {
    .record_decision(ctx, flag, "all", "all", "apply", "FALSE", source)
    return(invisible())
  }
  for (s in sort(unique(fails$site))) {
    params <- fails$parameter[fails$site == s]
    n_app <- sum(detail$site == s & detail$flag == flag & detail$status != "not_applicable")
    if (length(params) == n_app) {
      .record_decision(ctx, flag, s, "all", "apply", "FALSE", source)
    } else {
      for (p in params) .record_decision(ctx, flag, s, p, "apply", "FALSE", source)
    }
  }
  invisible()
}

# ---- Running the flags -----------------------------------------------------

.run_flags <- function(data, site_params, detail, inputs, site_options, parallel = FALSE) {
  applied <- detail[detail$applied, c("site", "parameter", "flag")]
  sites <- sort(unique(site_params$site))
  keys <- paste(site_params$site, site_params$parameter, sep = "-")
  tasks <- lapply(seq_len(nrow(site_params)), function(i) {
    list(site = site_params$site[i], parameter = site_params$parameter[i], df = data[[keys[i]]])
  })
  names(tasks) <- keys

  # Stage 1: single site-parameter flags. These are independent, so this is
  # the part that runs on parallel workers.
  if (parallel) {
    n_workers <- future::nbrOfWorkers()
    cli::cli_alert_info("Flagging {length(tasks)} site-parameter{?s} on {n_workers} parallel worker{?s}")
    stage1 <- furrr::future_map(
      tasks, .flag_site_param,
      applied = applied, inputs = inputs, site_options = site_options,
      .options = .qaqc_furrr_options()
    )
  } else {
    stage1 <- list()
    for (s in sites) {
      s_keys <- keys[site_params$site == s]
      cli::cli_alert_info(paste0("Flagging ", s, " (", length(s_keys), " parameter",
                                 if (length(s_keys) > 1) "s", ")"))
      for (k in s_keys) {
        stage1[[k]] <- .flag_site_param(tasks[[k]], applied, inputs, site_options)
      }
    }
  }

  # Stage 2 (site-level flags) and stage 3 (malfunction) are quick and run
  # sequentially
  out <- list()
  for (s in sites) {
    s_keys <- keys[site_params$site == s]
    site_df <- .flag_site(dplyr::bind_rows(stage1[s_keys]), s, applied, site_options)
    for (k in s_keys) {
      p <- tasks[[k]]$parameter
      df <- site_df[site_df$parameter == p, ]
      df <- df[order(df$DT_round), ]
      if (.is_applied(applied, "malfunction", s, p)) {
        df <- tibble::as_tibble(add_malfunction_flag(df = df, malfunction_records = inputs$malfunction_records))
      }
      out[[k]] <- df
    }
  }
  out
}

.is_applied <- function(applied, flag, site, parameter = NULL) {
  hit <- applied$flag == flag & applied$site == site
  if (!is.null(parameter)) hit <- hit & applied$parameter == parameter
  any(hit)
}

# Field notes, summary statistics and the single site-parameter flags for one
# site-parameter. `task` is list(site, parameter, df).
.flag_site_param <- function(task, applied, inputs, site_options) {
  s <- task$site
  p <- task$parameter
  df <- task$df
  post2024 <- if (!is.null(site_options$depth_shift)) as.logical(site_options$depth_shift[[s]]) else TRUE

  needs_notes <- .is_applied(applied, "field_notes", s, p) ||
    (.is_applied(applied, "depth_shift", s, p) && isTRUE(post2024))
  if (needs_notes) {
    joined <- add_field_notes(df = df, notes = inputs$field_notes)
    if (is.null(joined)) {
      cli::cli_abort("Joining field notes failed for {s}-{p}.")
    }
    joined <- joined[order(joined$DT_round), ]
    if (anyDuplicated(joined$DT_round) > 0) {
      cli::cli_warn("Field notes for {s} have more than one visit at the same time; keeping the first.")
      joined <- joined[!duplicated(joined$DT_round), ]
    }
    df <- joined
  }

  df <- generate_summary_statistics(df)
  df$flag <- as.character(df$flag)

  if (.is_applied(applied, "field_notes", s, p)) df <- add_field_flag(df = df)
  if (.is_applied(applied, "missing", s, p)) df <- add_na_flag(df = df)
  if (.is_applied(applied, "repeat", s, p)) df <- add_repeat_flag(df = df)
  if (.is_applied(applied, "depth_shift", s, p)) {
    df <- add_depth_shift_flag(df = df, level_shift_table = inputs$level_shift_table, post2024 = post2024)
  }
  if (.is_applied(applied, "drift", s, p)) df <- add_drift_flag(df = df)
  if (.is_applied(applied, "spec", s, p)) df <- add_spec_flag(df = df, spec_table = inputs$spec_table)
  if (.is_applied(applied, "seasonal", s, p)) df <- add_seasonal_flag(df = df, threshold_table = inputs$threshold_table)
  tibble::as_tibble(df)
}

# Site-level flags for one site: frozen, intersensor check, unsubmerged
.flag_site <- function(site_df, s, applied, site_options) {
  temp_cols <- c("Temperature_front1", "Temperature_back1", "Depth_front1", "Depth_back1", "intersensored")
  if (.is_applied(applied, "frozen", s)) site_df <- add_frozen_flag(site_df)
  site_df <- intersensor_check(site_df)
  site_df <- site_df[setdiff(names(site_df), temp_cols)]
  if (.is_applied(applied, "unsubmerged", s)) {
    site_df <- add_unsubmerged_flag(site_df, method = site_options$unsubmerged[[s]])
  }
  site_df <- tibble::as_tibble(site_df)
  # Tidy separators left behind when intersensor_check() removes a flag
  site_df$flag <- gsub(";{2,}", ";", site_df$flag)
  site_df$flag <- gsub("^;|;$", "", site_df$flag)
  site_df$flag[!is.na(site_df$flag) & site_df$flag == ""] <- NA_character_
  site_df
}

# ---- Parallel set-up --------------------------------------------------------

# Check that furrr/future are installed and that the user has set a parallel
# future plan before any work starts.
.check_parallel_setup <- function(parallel) {
  if (!is.logical(parallel) || length(parallel) != 1 || is.na(parallel)) {
    cli::cli_abort("{.arg parallel} must be {.code TRUE} or {.code FALSE}.", call = NULL)
  }
  if (!parallel) return(invisible(FALSE))

  missing_pkgs <- c("furrr", "future")[!vapply(c("furrr", "future"), requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_pkgs) > 0) {
    cli::cli_abort(c(
      "{.code parallel = TRUE} needs {.pkg {missing_pkgs}}.",
      "i" = "Install with {.fn install.packages}."
    ), call = NULL)
  }
  if (future::nbrOfWorkers() < 2) {
    cli::cli_abort(c(
      "{.code parallel = TRUE}, but no parallel {.pkg future} plan is set (the current plan has 1 worker).",
      "i" = "Set one up before calling {.fn apply_qaqc_flags}, for example:",
      " " = "{.code future::plan(future::multisession, workers = 4)}",
      "i" = "Or use {.code parallel = FALSE}."
    ), call = NULL)
  }
  invisible(TRUE)
}

# furrr options for the workers. Some flag functions call dplyr, tidyr,
# stringr, lubridate and purrr functions without `pkg::` (review item B7), so
# those packages are attached on each worker, along with this package when it
# is installed. Random numbers aren't used, so no seed is set.
.qaqc_furrr_options <- function() {
  pkgs <- c("dplyr", "tidyr", "stringr", "lubridate", "purrr", "data.table")
  if (isNamespaceLoaded("ross.wq.tools") && nzchar(system.file(package = "ross.wq.tools"))) {
    pkgs <- c(pkgs, "ross.wq.tools")
  }
  furrr::furrr_options(packages = pkgs, seed = FALSE)
}
