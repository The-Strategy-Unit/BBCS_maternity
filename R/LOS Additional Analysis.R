# LOS ADDITIONAL ANALYSIS -------------------------------------------------
# Called by R/Run analysis.R. All LOS preparation and charts live here.
# lo_s is supplied in full days (including zero); each row is one pregnancy.
# Group by birth provider, not resident ICB. Sections 6.1-6.5 pool all supplied
# years; section 6.6 also reports the three financial years in birth_yr.

build_los_additional_analysis <- function(data) {
  source("R/disclosure.R", local = TRUE)
  stopifnot(all(c("birth_provider", "lo_s", "birth_yr") %in% names(data)))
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
  list(version = "los-v10",
    charts = stats::setNames(lapply(charts, `[[`, "histogram"), names(groups)),
    cdf_charts = stats::setNames(lapply(charts, `[[`, "cdf"), names(groups)),
    band_charts = stats::setNames(lapply(charts, `[[`, "bands"), names(groups)),
    weekly_count_charts = stats::setNames(lapply(charts, `[[`, "weekly_counts"), names(groups)),
    box_plots = list(Trusts = box_plot(names(trusts)),
      ICBs_BBCS = box_plot(c("QUA", "QHL", "BBCS"))),
    recording = build_los_recording_analysis(data, groups, labels))
}

build_los_recording_analysis <- function(data, groups, labels) {
  source("R/disclosure.R", local = TRUE)
  source("R/report_colours.R", local = TRUE)
  stopifnot(all(c("birth_provider", "lo_s", "birth_yr") %in% names(data)))
  provider <- substr(toupper(trimws(as.character(data$birth_provider))), 1, 3)
  fy <- trimws(as.character(data$birth_yr))
  in_scope <- provider %in% groups[["BBCS"]]
  years <- sort(unique(fy[in_scope]))
  valid <- is.finite(data$lo_s) & data$lo_s >= 0 & data$lo_s == floor(data$lo_s)
  category <- rep("Other invalid LOS", nrow(data))
  category[is.na(data$lo_s)] <- "NULL LOS"
  category[valid & data$lo_s == 0] <- "0 days"
  category[valid & data$lo_s == 1] <- "1 day"
  category[valid & data$lo_s >= 2 & data$lo_s <= 6] <- "2-6 days"
  category[valid & data$lo_s >= 7] <- "7+ days"
  bands <- c("0 days", "1 day", "2-6 days", "7+ days", "NULL LOS")
  if (any(in_scope & category == "Other invalid LOS")) bands <- c(bands, "Other invalid LOS")
  colours <- c("0 days" = "#A6CEE3", "1 day" = "#005EB8", "2-6 days" = "#003087",
    "7+ days" = "#6F2C91", "NULL LOS" = "#959595", "Other invalid LOS" = "#ED8B00")
  aggregate_group <- function(code, year = NULL) {
    selected <- provider %in% groups[[code]]
    if (!is.null(year)) selected <- selected & fy %in% year
    # Aggregate pregnancy records independently at trust, ICB and cluster level.
    # NULL and other invalid LOS remain in the all-pregnancy denominator.
    counts <- dc_count(tabulate(match(category[selected], bands), nbins = length(bands)))
    total <- dc_count(sum(selected))
    data.frame(Code = code, FY = if (is.null(year)) "Pooled" else year,
      Band = bands, N = counts, Total = total, Share = dc_divide(counts, total))
  }
  pooled <- do.call(rbind, lapply(names(groups), aggregate_group))
  annual <- do.call(rbind, lapply(names(groups), function(code)
    do.call(rbind, lapply(years, function(year) aggregate_group(code, year)))))
  scope_note <- paste0("Pooled bars include all supplied years. Annual views use the birth financial year for ",
    paste(years, collapse = ", "), ".")
  percent <- function(x) ifelse(is.finite(x), scales::percent(x, accuracy = 0.1), "N/A")
  key <- function() htmltools::div(class = "demo-ribbon-key los-recording-key",
    lapply(bands, function(band) htmltools::span(class = "demo-ribbon-key-item",
      htmltools::span(class = "demo-ribbon-swatch", style = paste0("background:", colours[[band]], ";")), band)))
  composition_table <- function(d, codes) htmltools::tags$table(class = "los-recording-table los-pooled-values",
    htmltools::tags$caption("Pregnancies (%) by LOS (days)"),
    htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Organisation"),
      lapply(sub(" days?$", "", sub(" LOS$", "", bands)), htmltools::tags$th))),
    htmltools::tags$tbody(lapply(codes, function(code) {
      row <- d[d$Code == code, ]; row <- row[match(bands, row$Band), ]
      htmltools::tags$tr(htmltools::tags$th(scope = "row", labels[[code]]),
        lapply(percent(row$Share), htmltools::tags$td))
    })))
  pooled_chart <- function(codes) {
    totals <- vapply(codes, function(code) pooled$Total[pooled$Code == code][1], numeric(1))
    tick_labels <- paste0(unname(labels[codes]), "<br>Total pregnancies: ",
      scales::comma(totals, accuracy = 1))
    d <- pooled[pooled$Code %in% codes, ]
    # Do not renormalise the independently protected category counts: all
    # percentages, including NULL, use the same protected pregnancy total.
    stack_max <- max(c(1, tapply(d$Share, d$Code, sum)), na.rm = TRUE)
    chart <- plotly::plot_ly(height = if (length(codes) == 6L) 430 else 270)
    for (band in bands) {
      part <- d[d$Band == band, ]; part <- part[match(codes, part$Code), ]
      chart <- plotly::add_bars(chart, x = part$Share, y = seq_along(codes),
        orientation = "h", name = band,
        marker = list(color = colours[[band]], line = list(color = "white", width = 1)),
        textposition = "none", cliponaxis = FALSE,
        customdata = part$N,
        hovertemplate = paste0(band, ": %{x:.1%}<br>Pregnancies: %{customdata:,d}<extra></extra>"))
    }
    # Use the demographic stacked bars' staggered leaders, keeping every
    # nonzero segment labelled even when it is too narrow to contain text.
    annotations <- unlist(lapply(seq_along(codes), function(i) {
      shares <- d$Share[d$Code == codes[i]]
      notes <- stacked_share_annotations(rep(codes[i], length(shares)), shares, outside = TRUE)
      shown <- shares[is.finite(shares) & shares > 0]
      lapply(seq_along(notes), function(j) {
        notes[[j]]$y <- i
        notes[[j]]$ay <- sign(notes[[j]]$ay) * 20
        notes[[j]]$text <- if (shown[j] < 0.001) "&lt;0.1%" else percent(shown[j])
        notes[[j]]
      })
    }), recursive = FALSE)
    chart <- chart |> plotly::layout(barmode = "stack", bargap = 0.7, showlegend = FALSE,
      annotations = annotations, meta = list(stacked_share_labels = TRUE),
      xaxis = list(title = "Pregnancies (%)", range = c(0, ceiling(stack_max * 20) / 20),
        tickformat = ".0%", dtick = 0.2),
      yaxis = list(title = "", tickmode = "array", tickvals = seq_along(codes),
        ticktext = tick_labels, range = c(length(codes) + 0.6, 0.4)),
      margin = list(l = 285, r = 25, t = 12, b = 55),
      font = list(family = "Arial", size = 14)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    htmltools::div(class = "demo-sankey-panel los-recording-panel",
      htmltools::tags$h5(if (length(codes) == 6L) "Trusts - pooled LOS composition" else "ICBs and cluster - pooled LOS composition"),
      key(), htmltools::div(class = "los-pooled-pair",
        htmltools::div(class = "los-pair-chart", chart),
        htmltools::div(class = "los-pair-table", composition_table(d, codes))),
      if (any(totals == 0)) htmltools::p(class = "chart-grid-note", "N/A: no pregnancies recorded for the organisation."))
  }
  # All small multiples use the same axis and keep gaps for absent FY data.
  trend_limit <- max(c(0.5, annual$Share), na.rm = TRUE)
  trend_limit <- min(1, ceiling((trend_limit + 0.025) * 10) / 10)
  if (any(annual$Share > 1, na.rm = TRUE)) trend_limit <- max(annual$Share, na.rm = TRUE) * 1.05
  trend_card <- function(code) {
    chart <- plotly::plot_ly(height = 150)
    for (band in bands) {
      part <- annual[annual$Code == code & annual$Band == band, ]; part <- part[match(years, part$FY), ]
      chart <- plotly::add_trace(chart, x = years, y = part$Share, type = "scatter",
        mode = "lines+markers", name = band, connectgaps = FALSE,
        line = list(color = colours[[band]], width = if (band == "NULL LOS") 3 else 2,
          dash = if (band == "NULL LOS") "dash" else "solid"),
        marker = list(color = colours[[band]], size = 6,
          symbol = if (band == "NULL LOS") "square" else "circle"),
        hovertemplate = paste0(band, ": %{y:.1%}<extra></extra>"))
    }
    chart <- chart |> plotly::layout(showlegend = FALSE,
      xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = years,
        range = c(-0.2, length(years) - 0.8)),
      yaxis = list(title = "Pregnancies (%)", range = c(0, trend_limit), tickformat = ".0%", dtick = 0.2),
      margin = list(l = 58, r = 12, t = 8, b = 28), font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    totals <- annual[annual$Code == code & annual$Band == "NULL LOS", ]
    totals <- totals[match(years, totals$FY), ]
    values_table <- htmltools::tags$table(class = "los-recording-table los-trend-values",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("LOS"), lapply(years, htmltools::tags$th))),
      htmltools::tags$tbody(lapply(bands, function(band) {
        part <- annual[annual$Code == code & annual$Band == band, ]; part <- part[match(years, part$FY), ]
        htmltools::tags$tr(class = if (band == "NULL LOS") "los-null-row" else "",
          htmltools::tags$th(scope = "row", htmltools::span(class = "demo-ribbon-swatch",
            style = paste0("background:", colours[[band]], ";")), band),
          lapply(percent(part$Share), htmltools::tags$td))
      })))
    htmltools::div(class = "demo-sankey-panel los-trend-card", htmltools::tags$h5(labels[[code]]),
      htmltools::p(class = "los-trend-total", paste0("All pregnancies - ",
        paste(paste0(totals$FY, ": ", scales::comma(totals$Total, accuracy = 1)), collapse = ", "))),
      htmltools::div(class = "los-trend-pair",
        htmltools::div(class = "los-pair-chart", chart),
        htmltools::div(class = "los-pair-table", values_table)))
  }
  trusts <- groups[["BBCS"]]
  trend_grid <- function(codes) htmltools::div(class = "los-recording-panel", key(),
    htmltools::div(class = "demo-sankey-grid los-trend-grid",
      style = "grid-template-columns: repeat(2, minmax(0, 1fr));", lapply(codes, trend_card)))
  null_shares <- annual$Share[annual$Band == "NULL LOS"]
  heat_max <- max(0.05, ceiling(max(c(0, null_shares), na.rm = TRUE) * 20) / 20)
  heat_palette <- grDevices::colorRamp(c("#EFF6FC", "#005EB8"))
  heat_cell <- function(value) {
    if (!is.finite(value)) return(htmltools::tags$td(class = "los-heat-na", "N/A"))
    rgb <- as.numeric(heat_palette(value / heat_max)) / 255
    linear <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
    luminance <- sum(linear * c(0.2126, 0.7152, 0.0722))
    background <- grDevices::rgb(rgb[1], rgb[2], rgb[3])
    foreground <- if (luminance > 0.179) "#000000" else "#FFFFFF"
    htmltools::tags$td(style = paste0("background:", background, ";color:", foreground, ";"), percent(value))
  }
  null_table <- htmltools::tags$table(class = "los-recording-table los-null-table los-null-heatmap",
    htmltools::tags$caption("NULL LOS pregnancies / all pregnancies in the organisation and financial year (%)"),
    htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Organisation"), lapply(years, htmltools::tags$th))),
    htmltools::tags$tbody(lapply(names(groups), function(code) {
      part <- annual[annual$Code == code & annual$Band == "NULL LOS", ]; part <- part[match(years, part$FY), ]
      htmltools::tags$tr(class = if (code %in% c("QUA", "BBCS")) "los-group-start" else "",
        htmltools::tags$th(scope = "row", labels[[code]]), lapply(part$Share, heat_cell))
    })))
  list(years = years, bands = bands, pooled_data = pooled, annual_data = annual,
    scope_note = scope_note,
    pooled_panels = list(Trusts = pooled_chart(trusts), ICBs_BBCS = pooled_chart(c("QUA", "QHL", "BBCS"))),
    trend_panels = list(Trusts = trend_grid(trusts), ICBs_BBCS = trend_grid(c("QUA", "QHL", "BBCS"))),
    null_table = htmltools::div(class = "los-recording-panel", null_table,
      htmltools::div(class = "los-heat-key", htmltools::span("0.0%"),
        htmltools::span(class = "los-heat-gradient", `aria-hidden` = "true"), htmltools::span(percent(heat_max)),
        htmltools::span("Darker blue = higher % NULL LOS; one scale across all cells.")),
      if (any(!is.finite(null_shares))) htmltools::p(class = "chart-grid-note", "N/A means no pregnancies recorded for that organisation and financial year.")))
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
