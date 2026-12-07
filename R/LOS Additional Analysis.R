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

  days <- seq.int(0, max(c(0, data$lo_s[in_scope & valid])))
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
      marker = list(color = "#006747", line = list(width = 0)),
      text = scales::comma(counts, accuracy = 1), textposition = "outside",
      textfont = list(size = 12), cliponaxis = FALSE,
      hovertemplate = "Full days: %{x}<br>Pregnancies: %{y:,d}<extra></extra>",
      height = 320) |>
      plotly::layout(bargap = 0, showlegend = FALSE,
        xaxis = list(title = "LOS (full days)", type = "linear",
          range = c(-0.5, max(days) + 0.5), tickmode = "array",
          tickvals = days, ticktext = as.character(days)),
        yaxis = list(title = "Pregnancies", range = c(0, max(5, counts) * 1.2),
          tickformat = ",d"),
        margin = list(l = 55, r = 15, t = 25, b = 55),
        font = list(family = "Arial", size = 13)) |>
      plotly::config(displayModeBar = FALSE, responsive = TRUE)
    if (!length(values)) chart <- plotly::layout(chart, annotations = list(list(
      text = "No recorded valid LOS", x = 0.5, y = 0.5,
      xref = "paper", yref = "paper", showarrow = FALSE)))
    htmltools::div(class = "demo-sankey-panel",
      htmltools::tags$h5(labels[[code]]),
      htmltools::p(class = "chart-total", paste0("Total pregnancies: ",
        scales::comma(total, accuracy = 1))),
      chart,
      htmltools::p(class = "los-null-note", paste0("NULL LOS: ",
        scales::comma(missing, accuracy = 1), " pregnancies",
        if (invalid > 0) paste0(" | Other invalid LOS: ",
          scales::comma(invalid, accuracy = 1), " pregnancies") else "")))
  })
  list(version = "los-v2", charts = stats::setNames(charts, names(groups)))
}

los_chart_grid <- function(charts, codes) {
  htmltools::div(class = "demo-sankey-grid los-grid",
    style = "grid-template-columns: repeat(3, minmax(0, 1fr));",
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
