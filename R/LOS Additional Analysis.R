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

  # Display the first eleven full-day values; totals still include all LOS values.
  days <- 0:10
  charts <- lapply(names(groups), function(code) {
    selected <- provider %in% groups[[code]]
    values <- data$lo_s[valid & selected]
    # Aggregate the original rows independently at each level, then apply the
    # report's existing disclosure rules. Do not sum rounded trust counts.
    counts <- dc_count(tabulate(match(values, days), nbins = length(days)))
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
    # the empirical CDF. Include stays over 10 days in the denominator.
    denominator <- dc_count(length(values))
    cumulative <- dc_count(vapply(days, function(day) sum(values <= day), numeric(1)))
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
          range = c(-0.5, 10), tickmode = "array", tickvals = days,
          ticktext = as.character(days), tickangle = -90),
        yaxis = list(title = "Cumulative pregnancies (%)", range = c(0, 1.02),
          tickvals = seq(0, 1, 0.25), tickformat = ".0%"),
        shapes = c(list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
          y0 = 0.5, y1 = 0.5, line = list(color = "#777777", dash = "dot", width = 1))),
          if (is.finite(median_day) && median_day <= 10) list(list(type = "line",
            x0 = median_day, x1 = median_day, yref = "paper", y0 = 0, y1 = 1,
            line = list(color = "#777777", dash = "dash", width = 1.5))) else list()),
        annotations = list(list(x = 0, y = 1.12, xref = "paper", yref = "paper",
          xanchor = "left", showarrow = FALSE,
          text = if (is.finite(median_day)) paste0("Median guide: ", median_day,
            " days", if (median_day > 10) " (beyond displayed range)" else "") else "No recorded valid LOS")),
        margin = list(l = 65, r = 15, t = 40, b = 55),
        font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    cdf_panel <- histogram
    cdf_panel$children[[3]] <- cdf_chart
    list(histogram = histogram, cdf = cdf_panel)
  })
  list(version = "los-v3",
    charts = stats::setNames(lapply(charts, `[[`, "histogram"), names(groups)),
    cdf_charts = stats::setNames(lapply(charts, `[[`, "cdf"), names(groups)))
}

los_chart_grid <- function(charts, codes) {
  htmltools::div(class = "demo-sankey-grid los-grid",
    style = "grid-template-columns: repeat(2, minmax(0, 1fr));",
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
