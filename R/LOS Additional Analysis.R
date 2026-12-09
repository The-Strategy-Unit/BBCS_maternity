# LOS ADDITIONAL ANALYSIS -------------------------------------------------
# Called by R/Run analysis.R. All LOS preparation and charts live here.
# lo_s is supplied in full days (including zero); each row is one pregnancy.
# Group by birth provider, not resident ICB. Pool all supplied years.

build_los_additional_analysis <- function(data) {
  source("R/disclosure.R", local = TRUE)
  stopifnot(all(c("birth_provider", "lo_s") %in% names(data)))
  if (!is.numeric(data$lo_s)) stop("lo_s must contain numeric full days.")

  trusts <- c(RNA = "The Dudley Group", RXK = "Sandwell and West Birmingham",
    RBK = "Walsall Healthcare", RL4 = "The Royal Wolverhampton",
    RRK = "University Hospitals Birmingham", RQ3 = "Birmingham Women's and Children's")
  groups <- c(as.list(stats::setNames(names(trusts), names(trusts))),
    list(QUA = c("RNA", "RXK", "RBK", "RL4"), QHL = c("RRK", "RQ3"),
      BBCS = names(trusts)))
  labels <- c(trusts, QUA = "Black Country ICB",
    QHL = "Birmingham and Solihull ICB", BBCS = "BBCS - all six trusts")
  provider <- toupper(trimws(as.character(data$birth_provider)))
  # Accept ODS trust codes and their site codes, consistently grouped by trust.
  provider <- substr(provider, 1, 3)
  in_scope <- provider %in% names(trusts)
  valid <- is.finite(data$lo_s) & data$lo_s >= 0 & data$lo_s == floor(data$lo_s)
  if (!any(in_scope))
    stop("No rows match the six BBCS birth-provider codes.")

  # Use the full observed range, shared across organisations.
  days <- seq.int(0, max(c(0, data$lo_s[in_scope & valid])))
  charts <- lapply(names(groups), function(code) {
    selected <- provider %in% groups[[code]]
    values <- data$lo_s[valid & selected]
    # Aggregate the original rows independently at each level, then apply the
    # report's existing disclosure rules. Do not sum rounded trust counts.
    raw_counts <- tabulate(match(values, days), nbins = length(days))
    counts <- dc_count(raw_counts)
    total <- dc_count(sum(selected))
    missing <- dc_count(sum(selected & is.na(data$lo_s)))
    invalid <- dc_count(sum(selected & !is.na(data$lo_s) & !valid))
    chart <- plotly::plot_ly(x = days, y = counts, type = "bar", width = NULL,
      marker = list(color = "#005EB8", line = list(width = 0)),
      text = scales::comma(counts, accuracy = 1), textposition = "outside",
      textfont = list(size = 12), textangle = -90, cliponaxis = FALSE,
      hovertemplate = "Full days: %{x}<br>Pregnancies: %{y:,d}<extra></extra>",
      height = 320) |>
      plotly::layout(bargap = 0, showlegend = FALSE,
        xaxis = list(title = "LOS (full days)", type = "linear",
          range = c(-0.5, max(days) + 0.5), tickmode = "array",
          tickvals = days, ticktext = as.character(days), tickangle = -90),
        yaxis = list(title = "Pregnancies", range = c(0, max(5, counts) * 1.35),
          tickformat = ",d"),
        margin = list(l = 55, r = 15, t = 25, b = 55),
        font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    if (!length(values)) chart <- plotly::layout(chart, annotations = list(list(
      text = "No recorded valid LOS", x = 0.5, y = 0.5,
      xref = "paper", yref = "paper", showarrow = FALSE)))
    histogram <- htmltools::div(class = "demo-sankey-panel",
      htmltools::tags$h5(labels[[code]]),
      htmltools::p(class = "chart-total", paste0("Total pregnancies: ",
        scales::comma(total, accuracy = 1))),
      chart,
      htmltools::p(class = "los-null-note", paste0("NULL LOS: ",
        scales::comma(missing, accuracy = 1), " pregnancies",
        if (invalid > 0) paste0(" | Other invalid LOS: ",
          scales::comma(invalid, accuracy = 1), " pregnancies") else "")))

    # Protect cumulative counts and the valid-LOS denominator before calculating
    # the empirical CDF, retaining the full range of valid stays.
    denominator <- dc_count(length(values))
    cumulative <- dc_count(cumsum(raw_counts))
    proportion <- if (denominator > 0) cumulative / denominator else rep(NA_real_, length(days))
    median_day <- NA_real_
    if (length(values)) {
      observed_days <- sort(unique(values))
      cumulative_all <- dc_count(cumsum(tabulate(match(values, observed_days),
        nbins = length(observed_days))))
      median_day <- observed_days[which(cumulative_all >= denominator / 2)[1]]
    }
    cdf_chart <- plotly::plot_ly(
      x = c(-0.5, days), y = c(if (denominator > 0) 0 else NA_real_, proportion),
      type = "scatter", mode = "lines", line = list(color = "#005EB8", shape = "hv", width = 2),
      customdata = c("", paste0("At or below ", days, " days: ",
        scales::comma(cumulative, accuracy = 1), " / ",
        scales::comma(denominator, accuracy = 1), " pregnancies with valid LOS")),
      hovertemplate = "%{customdata}<br>Cumulative percentage: %{y:.1%}<extra></extra>",
      height = 320) |>
      plotly::layout(showlegend = FALSE,
        xaxis = list(title = "LOS (full days)", type = "linear",
          range = c(-0.5, max(days) + 0.5), tickmode = "array", tickvals = days,
          ticktext = as.character(days), tickangle = -90),
        yaxis = list(title = "Cumulative pregnancies (%)", range = c(0, 1.02),
          tickvals = seq(0, 1, 0.25), tickformat = ".0%"),
        shapes = c(list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
          y0 = 0.5, y1 = 0.5, line = list(color = "#777777", dash = "dot", width = 1))),
          if (is.finite(median_day)) list(list(type = "line",
            x0 = median_day, x1 = median_day, yref = "paper", y0 = 0, y1 = 1,
            line = list(color = "#777777", dash = "dash", width = 1.5))) else list()),
        annotations = list(list(x = 0, y = 1.12, xref = "paper", yref = "paper",
          xanchor = "left", showarrow = FALSE,
          text = if (is.finite(median_day)) paste0("Median guide: ", median_day,
            " days") else "No recorded valid LOS")),
        margin = list(l = 65, r = 15, t = 40, b = 55),
        font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    cdf_panel <- histogram
    cdf_panel$children[[3]] <- cdf_chart

    # Summary estimates use the same protected cumulative distribution as the
    # CDF. Never pass individual pregnancy records or raw counts to Plotly.
    summary <- c(q1 = NA_real_, median = NA_real_, q3 = NA_real_, mean = NA_real_,
      lower = NA_real_, upper = NA_real_, p90 = NA_real_)
    if (length(values)) {
      weights <- diff(c(0, cumulative_all))
      percentile <- function(p) observed_days[which(cumulative_all >= p * denominator)[1]]
      quartiles <- vapply(c(0.25, 0.5, 0.75), percentile, numeric(1))
      spread <- quartiles[3] - quartiles[1]
      inside <- observed_days[weights > 0 & observed_days >= quartiles[1] - 1.5 * spread &
        observed_days <= quartiles[3] + 1.5 * spread]
      summary <- c(q1 = quartiles[1], median = quartiles[2], q3 = quartiles[3],
        mean = sum(observed_days * weights) / denominator,
        lower = min(inside), upper = max(inside), p90 = percentile(0.9))
    }

    # Share the same bands and controlled counts between sections 6.4 and 6.5.
    band_labels <- c(as.character(0:6), "7-13", "14-20", "21-27", "28+")
    bands <- ifelse(values <= 6, as.character(values),
      ifelse(values <= 13, "7-13", ifelse(values <= 20, "14-20",
        ifelse(values <= 27, "21-27", "28+"))))
    band_counts <- dc_count(tabulate(match(bands, band_labels), nbins = length(band_labels)))
    # As in the demographic percentage charts, normalise protected cells.
    band_total <- sum(band_counts)
    shares <- if (band_total > 0) band_counts / band_total else rep(NA_real_, length(band_labels))
    band_chart <- plotly::plot_ly(x = band_labels, y = shares, type = "bar",
      marker = list(color = "#005EB8", line = list(width = 0)),
      text = if (band_total > 0) scales::percent(shares, accuracy = 0.1) else rep("", length(band_labels)),
      textposition = "outside", textangle = -90, textfont = list(size = 12), cliponaxis = FALSE,
      customdata = paste0("Pregnancies: ", scales::comma(band_counts, accuracy = 1),
        "<br>Displayed valid-LOS base: ", scales::comma(band_total, accuracy = 1)),
      hovertemplate = "LOS: %{x} days<br>%{y:.1%}<br>%{customdata}<extra></extra>",
      height = 350) |>
      plotly::layout(showlegend = FALSE, bargap = 0.15,
        xaxis = list(title = "LOS band (days)", type = "category", categoryorder = "array",
          categoryarray = band_labels, tickmode = "array", tickvals = band_labels, tickangle = -90),
        yaxis = list(title = "Pregnancies with valid LOS (%)", range = c(0, 1.08),
          tickvals = seq(0, 1, 0.25), tickformat = ".0%"),
        margin = list(l = 65, r = 15, t = 25, b = 75),
        font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    if (!length(values)) band_chart <- plotly::layout(band_chart, annotations = list(list(
      text = "No recorded valid LOS", x = 0.5, y = 0.5,
      xref = "paper", yref = "paper", showarrow = FALSE)))
    band_panel <- histogram
    band_panel$children[[3]] <- band_chart

    weekly_labels <- band_labels
    weekly_counts <- band_counts
    # Equal-width category slots need a mapping for numeric LOS guide positions.
    # Interpolate within each band; the last band extends to the observed maximum.
    guide_position <- function(value) stats::approx(
      x = c(0, 6.5, 13.5, 20.5, 27.5, max(28.5, max(days) + 0.5)),
      y = c(0, 6.5, 7.5, 8.5, 9.5, 10.5), xout = value, rule = 2)$y
    weekly_shapes <- list()
    guide_colours <- c(Mean = "#D55E00", Median = "#333333")
    if (length(values)) {
      guide_values <- c(Mean = unname(summary["mean"]), Median = unname(summary["median"]))
      for (i in seq_along(guide_values)) {
        position <- guide_position(guide_values[i])
        weekly_shapes[[i]] <- list(type = "line", xref = "x", x0 = position, x1 = position,
          yref = "paper", y0 = 0, y1 = 1,
          line = list(color = unname(guide_colours[i]), dash = if (i == 1) "dash" else "dot", width = 1.5))
      }
    }
    weekly_chart <- plotly::plot_ly(x = seq_along(weekly_labels) - 1, y = weekly_counts, type = "bar",
      marker = list(color = "#005EB8", line = list(width = 0)),
      text = paste0(if (band_total > 0) scales::percent(shares, accuracy = 0.1) else "n/a",
        "<br>", scales::comma(weekly_counts, accuracy = 1)), textposition = "outside",
      textangle = 0, textfont = list(size = 12), cliponaxis = FALSE,
      customdata = weekly_labels,
      hovertemplate = "LOS: %{customdata} days<br>Pregnancies: %{y:,d}<extra></extra>",
      height = 280) |>
      plotly::layout(showlegend = FALSE, bargap = 0.15,
        uniformtext = list(minsize = 12, mode = "show"),
        xaxis = list(title = "LOS band (days)", type = "linear", range = c(-0.5, 10.5),
          tickmode = "array", tickvals = seq_along(weekly_labels) - 1,
          ticktext = weekly_labels, tickangle = -90),
        yaxis = list(title = "Pregnancies", range = c(0, max(5, weekly_counts) * 1.35),
          tickformat = ",d"),
        shapes = weekly_shapes,
        margin = list(l = 55, r = 10, t = 15, b = 65),
        font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    if (!length(values)) weekly_chart <- plotly::layout(weekly_chart, annotations = list(list(
      text = "No recorded valid LOS", x = 0.5, y = 0.5,
      xref = "paper", yref = "paper", showarrow = FALSE)))
    format_days <- function(value) if (is.finite(value))
      paste0(formatC(value, format = "f", digits = 1), " days") else "n/a"
    weekly_panel <- htmltools::div(class = "demo-sankey-panel los-count-panel",
      htmltools::tags$h5(labels[[code]]),
      htmltools::p(class = "chart-total los-count-summary",
        paste0("Total pregnancies: ", scales::comma(total, accuracy = 1), ", "),
        htmltools::span(.noWS = "outside", style = paste0("color: ", guide_colours[["Mean"]], ";"),
          paste0("Mean: ", format_days(summary["mean"]))), ", ",
        htmltools::span(.noWS = "outside", style = paste0("color: ", guide_colours[["Median"]], ";"),
          paste0("Median: ", format_days(summary["median"]))),
        paste0(", NULL LOS: ", scales::comma(missing, accuracy = 1)),
        if (invalid > 0) paste0(", Other invalid LOS: ",
          scales::comma(invalid, accuracy = 1)) else ""),
      weekly_chart)
    list(histogram = histogram, cdf = cdf_panel, bands = band_panel, weekly_counts = weekly_panel,
      summary = summary, total = total, missing = missing, invalid = invalid)
  })
  names(charts) <- names(groups)
  box_summary <- do.call(rbind, lapply(charts, `[[`, "summary"))
  box_limit <- max(c(10, box_summary[, c("upper", "mean")]), na.rm = TRUE) * 1.1
  box_plot <- function(codes) {
    stats <- box_summary[codes, , drop = FALSE]
    rows <- seq_along(codes)
    fmt <- function(x) ifelse(is.finite(x), formatC(x, format = "f", digits = 1), "n/a")
    notes <- lapply(rows, function(i) list(x = 1.02, y = i, xref = "paper", yref = "y",
      xanchor = "left", align = "left", showarrow = FALSE,
      text = if (is.finite(stats[i, "median"])) paste0(
        "Median: ", fmt(stats[i, "median"]), " days | Mean: ", fmt(stats[i, "mean"]), " days",
        "<br>Box (25th-75th): ", fmt(stats[i, "q1"]), "-", fmt(stats[i, "q3"]),
        " days | IQR: ", fmt(stats[i, "q3"] - stats[i, "q1"]), " days",
        "<br>Whiskers: ", fmt(stats[i, "lower"]), "-", fmt(stats[i, "upper"]), " days",
        "<br>90th percentile: ", fmt(stats[i, "p90"]), " days (not plotted)") else "No recorded valid LOS"))
    plot_key <- list(x = 0, y = 1.12, xref = "paper", yref = "paper",
      xanchor = "left", yanchor = "bottom", align = "left", showarrow = FALSE,
      text = paste0("Box: 25th-75th percentiles (middle 50%) | Line inside box: median | Diamond: mean",
        "<br>Whiskers: outermost stays within 1.5 &times; IQR of the box; individual outliers are not shown."))
    row_labels <- vapply(codes, function(code) paste0(
      gsub("\n", "<br>", stringr::str_wrap(labels[[code]], width = 29), fixed = TRUE),
      "<br>Total: ", scales::comma(charts[[code]]$total, accuracy = 1),
      " | NULL: ", scales::comma(charts[[code]]$missing, accuracy = 1),
      if (charts[[code]]$invalid > 0) paste0(" | Invalid: ",
        scales::comma(charts[[code]]$invalid, accuracy = 1)) else ""), character(1))
    plotly::plot_ly(type = "box", orientation = "h", y = rows,
      q1 = unname(stats[, "q1"]), median = unname(stats[, "median"]),
      q3 = unname(stats[, "q3"]), lowerfence = unname(stats[, "lower"]),
      upperfence = unname(stats[, "upper"]), boxpoints = FALSE,
      line = list(color = "#005EB8"), fillcolor = "rgba(0,94,184,0.18)",
      name = "Median and IQR", showlegend = FALSE,
      height = 170 + 100 * length(codes)) |>
      plotly::add_trace(type = "scatter", mode = "markers", inherit = FALSE,
        x = unname(stats[, "mean"]), y = rows, name = "Mean",
        marker = list(symbol = "diamond", size = 9, color = "#333333"),
        text = unname(labels[codes]),
        hovertemplate = "%{text}<br>Mean LOS: %{x:.1f} days<extra></extra>") |>
      plotly::layout(
        xaxis = list(title = "LOS (days)", range = c(-0.25, box_limit), zeroline = FALSE),
        yaxis = list(title = "", range = c(length(codes) + 0.6, 0.4),
          tickmode = "array", tickvals = rows, ticktext = row_labels, zeroline = FALSE),
        annotations = c(list(plot_key), notes), margin = list(l = 265, r = 370, t = 90, b = 65),
        legend = list(orientation = "h", x = 0, y = -0.12),
        font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
  }
  list(version = "los-v8",
    charts = stats::setNames(lapply(charts, `[[`, "histogram"), names(groups)),
    cdf_charts = stats::setNames(lapply(charts, `[[`, "cdf"), names(groups)),
    band_charts = stats::setNames(lapply(charts, `[[`, "bands"), names(groups)),
    weekly_count_charts = stats::setNames(lapply(charts, `[[`, "weekly_counts"), names(groups)),
    box_plots = list(Trusts = box_plot(names(trusts)),
      ICBs_BBCS = box_plot(c("QUA", "QHL", "BBCS"))))
}

los_chart_grid <- function(charts, codes, columns = 2L) {
  htmltools::div(class = "demo-sankey-grid los-grid",
    style = sprintf("grid-template-columns: repeat(%d, minmax(0, 1fr));", columns),
    unname(charts[codes]))
}

run_los_additional_analysis <- function(refresh_data = FALSE) {
  source("R/disclosure.R", local = TRUE)
  if (refresh_data || !exists("maternity_beddays", envir = .GlobalEnv, inherits = FALSE)) {
    if (!exists("get_su_lakemart_parquet_file") || !exists("az_container"))
      stop("Run the usual Azure setup before loading maternity_beddays.")
    files <- AzureStor::list_adls_files(az_container, folder, recursive = TRUE)
    maternity_beddays <- get_su_lakemart_parquet_file(
      "maternity_beddays.parquet/part", files, az_container) |> janitor::clean_names()
    assign("maternity_beddays", maternity_beddays, envir = .GlobalEnv)
  }
  result <- build_los_additional_analysis(get("maternity_beddays", envir = .GlobalEnv))
  save_report_rds(result, ".los_additional_analysis.rds")
  invisible(result)
}
