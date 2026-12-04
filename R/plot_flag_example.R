#' Plot an example of a QAQC flag
#'
#' Internal helper for the *Flag Examples* article. Plots `mean` over time for
#' the chosen sites and parameters, colouring the points that carry the
#' highlighted flag. Styling follows the ROSSyndicate style snippets
#' (`theme_bw()`, bold centred Roboto title, ROSS palette):
#' https://github.com/rossyndicate/ROSSyndicate_best_practices/tree/main/style_snippets
#'
#' @param flagged_data Output of [apply_qaqc_flags()] (a named list of
#'   site-parameter data frames), or a single data frame with `DT_round`,
#'   `site`, `parameter` and `mean` columns plus at least one flag column.
#' @param sites Character vector of sites. Facet columns follow this order.
#' @param parameters Character vector of parameters. Facet rows follow this
#'   order.
#' @param start_dt,end_dt Start and end of the window. POSIXct, or character
#'   such as `"2025-07-01"` or `"2025-07-01 06:00"`, read in `tz`.
#' @param flag Flag text to highlight, exactly as it appears in the data (for
#'   example `"slope violation"`). A vector highlights any of them. Matched
#'   against each `;`-separated entry in `flag`, `auto_flag`, `mal_flag` and
#'   `depth_change`.
#' @param title Plot title. Defaults to the flag text.
#' @param subtitle Plot subtitle. Defaults to the date range.
#' @param tz Time zone for reading `start_dt`/`end_dt` and for the x axis.
#' @param font_family Font family. `NULL` (default) uses Roboto when
#'   installed, otherwise the ggplot default. Roboto renders with the `ragg`
#'   devices (`ggsave()` or `knitr` chunk option `dev = "ragg_png"`); use `""`
#'   for devices that can't find system fonts, such as `pdf()`.
#'
#' @returns A ggplot object.
#' @noRd
plot_flag_example <- function(flagged_data, sites, parameters, start_dt, end_dt,
                              flag, title = NULL, subtitle = NULL, tz = "UTC",
                              font_family = NULL) {

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    cli::cli_abort("{.pkg ggplot2} is needed for {.fn plot_flag_example}.")
  }

  # ---- Inputs ----
  df <- if (is.data.frame(flagged_data)) flagged_data else dplyr::bind_rows(flagged_data)

  needed <- c("DT_round", "site", "parameter", "mean")
  missing_cols <- setdiff(needed, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_abort("{.arg flagged_data} is missing column{?s} {.field {missing_cols}}.")
  }

  flag_cols <- intersect(c("flag", "auto_flag", "mal_flag", "depth_change"), names(df))
  if (length(flag_cols) == 0) {
    cli::cli_abort("{.arg flagged_data} has no flag column ({.field flag}, {.field auto_flag}, {.field mal_flag} or {.field depth_change}).")
  }

  parse_dt <- function(x, arg) {
    if (inherits(x, "POSIXct")) return(lubridate::with_tz(x, "UTC"))
    out <- suppressWarnings(lubridate::parse_date_time(
      x, orders = c("Ymd HMS", "Ymd HM", "Ymd H", "Ymd"), tz = tz))
    if (is.na(out)) cli::cli_abort("Can't read {.arg {arg}} ({.val {x}}) as a date-time.")
    lubridate::with_tz(out, "UTC")
  }
  start_utc <- parse_dt(start_dt, "start_dt")
  end_utc <- parse_dt(end_dt, "end_dt")
  if (end_utc <= start_utc) cli::cli_abort("{.arg end_dt} must be after {.arg start_dt}.")

  # ---- Subset ----
  plot_df <- df %>%
    dplyr::filter(site %in% sites, parameter %in% parameters,
                  DT_round >= start_utc, DT_round <= end_utc)

  if (nrow(plot_df) == 0) {
    cli::cli_abort("No data for {.val {sites}} / {.val {parameters}} between {start_dt} and {end_dt}.")
  }
  absent <- setdiff(paste(rep(sites, each = length(parameters)), parameters, sep = "-"),
                    unique(paste(plot_df$site, plot_df$parameter, sep = "-")))
  if (length(absent) > 0) {
    cli::cli_warn("No data in this window for {.val {absent}}.")
  }

  # Split each flag column into entries and test for an exact match
  has_entry <- function(x, targets) {
    vapply(strsplit(as.character(x), ";", fixed = TRUE),
           function(entries) any(trimws(entries) %in% targets), logical(1))
  }
  highlighted <- Reduce(`|`, lapply(flag_cols, function(col) has_entry(plot_df[[col]], flag)))
  other_flag <- Reduce(`|`, lapply(flag_cols, function(col) {
    !is.na(plot_df[[col]]) & trimws(as.character(plot_df[[col]])) != ""
  }))

  if (!any(highlighted)) {
    cli::cli_warn("None of the plotted points carry {.val {flag}}.")
  }

  flag_label <- paste(flag, collapse = " / ")
  status_levels <- c(flag_label, "Other flag", "No flag")
  unit_lookup <- if ("units" %in% names(plot_df)) {
    plot_df %>%
      dplyr::filter(!is.na(units)) %>%
      dplyr::distinct(parameter, units) %>%
      dplyr::group_by(parameter) %>%
      dplyr::summarise(units = dplyr::first(units), .groups = "drop")
  } else {
    tibble::tibble(parameter = character(), units = character())
  }
  param_labels <- vapply(parameters, function(p) {
    u <- unit_lookup$units[unit_lookup$parameter == p]
    if (length(u) == 1 && !identical(u, p)) paste0(p, " (", u, ")") else p
  }, character(1))

  plot_df <- plot_df %>%
    dplyr::mutate(
      status = factor(dplyr::case_when(highlighted ~ flag_label,
                                       other_flag ~ "Other flag",
                                       TRUE ~ "No flag"),
                      levels = status_levels),
      site = factor(site, levels = sites),
      parameter = factor(parameter, levels = parameters, labels = param_labels),
      DT_plot = lubridate::with_tz(DT_round, tz)
    ) %>%
    dplyr::arrange(status != flag_label)  # draw highlighted points on top

  # ---- Style (ROSSyndicate style snippets) ----
  ross_colours <- stats::setNames(c("#E70870", "#9E9E9E", "#002EA3"), status_levels)
  font <- if (!is.null(font_family)) {
    font_family
  } else if (requireNamespace("systemfonts", quietly = TRUE) &&
             "Roboto" %in% systemfonts::system_fonts()$family) {
    "Roboto"
  } else {
    ""
  }

  if (is.null(title)) title <- flag_label
  if (is.null(subtitle)) {
    subtitle <- paste(format(lubridate::with_tz(start_utc, tz), "%Y-%m-%d %H:%M"), "to",
                      format(lubridate::with_tz(end_utc, tz), "%Y-%m-%d %H:%M"), tz)
  }

  ggplot2::ggplot(plot_df, ggplot2::aes(x = DT_plot, y = mean)) +
    ggplot2::geom_line(ggplot2::aes(group = interaction(site, parameter)),
                       colour = "grey80", linewidth = 0.3, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(colour = status), size = 0.9, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = ross_colours, drop = FALSE, name = NULL) +
    ggplot2::scale_x_datetime(breaks = scales::breaks_pretty(n = if (length(sites) > 1) 3 else 6)) +
    ggplot2::facet_grid(parameter ~ site, scales = "free_y", switch = "y") +
    ggplot2::labs(title = title, subtitle = subtitle, x = paste0("Date (", tz, ")"), y = NULL) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 3))) +
    ggplot2::theme_bw(base_family = font) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = 0.5),
      legend.position = "bottom",
      strip.placement = "outside",
      strip.background = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold")
    )
}
