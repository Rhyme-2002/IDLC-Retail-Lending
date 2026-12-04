suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(plotly)
  library(DT)
})

PORTFOLIO_PATH <- "data/portfolio_monthly.csv"
DATA_FILE <- PORTFOLIO_PATH

REQUIRED_COLS <- c("month", "loan_account_number", "product", "region",
                   "disbursement_date", "disbursed_amount_bdt",
                   "outstanding_bdt", "days_past_due", "status")

# DPD buckets used in the delinquency analysis (standard industry buckets)
DPD_BREAKS <- c(-Inf, 0, 29, 59, 89, Inf)
DPD_LABELS <- c("Current (0)", "1-29 DPD", "30-59 DPD", "60-89 DPD", "90+ DPD (default)")

# -----------------------------------------------------------------------------
# 2. Load, validate and clean the portfolio file
# -----------------------------------------------------------------------------
load_portfolio <- function(path) {
  raw <- readr::read_csv(
    path,
    col_types = readr::cols(loan_account_number = readr::col_character(),
                            month = readr::col_character(),
                            .default = readr::col_guess()),
    show_col_types = FALSE, progress = FALSE
  )
  
  missing_cols <- setdiff(REQUIRED_COLS, names(raw))
  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }
  
  raw <- raw %>%
    mutate(
      month = trimws(month),
      product = trimws(product),
      region = trimws(region),
      status = trimws(status),
      disbursement_date = as.Date(disbursement_date),
      disbursed_amount_bdt = as.numeric(disbursed_amount_bdt),
      outstanding_bdt = as.numeric(outstanding_bdt),
      days_past_due = as.numeric(days_past_due)
    )
  
  checks <- tibble::tribble(
    ~check, ~rows,
    "Month not in YYYY-MM format", sum(!grepl("^\\d{4}-\\d{2}$", raw$month)),
    "Missing values in any required column", sum(!complete.cases(raw[, REQUIRED_COLS])),
    "Negative outstanding or DPD", sum(raw$outstanding_bdt < 0 | raw$days_past_due < 0, na.rm = TRUE),
    "Status not Active/Closed", sum(!raw$status %in% c("Active", "Closed")),
    "Closed rows with balance > 0", sum(raw$status == "Closed" & raw$outstanding_bdt > 0, na.rm = TRUE),
    "Disbursed after the snapshot month", sum(format(raw$disbursement_date, "%Y-%m") > raw$month, na.rm = TRUE)
  )
  
  exact_dup_flag <- duplicated(raw)
  key_dup_flag <- duplicated(raw[, c("month", "loan_account_number")])
  conflicting_flag <- key_dup_flag & !exact_dup_flag
  
  dup_summary <- raw[exact_dup_flag | conflicting_flag, ] %>%
    mutate(type = ifelse(exact_dup_flag[exact_dup_flag | conflicting_flag],
                         "Exact duplicate row", "Conflicting account-month record")) %>%
    count(month, region, type, name = "extra_rows")
  
  rows_by_mr <- raw %>% count(month, region, name = "rows_raw")
  dup_summary <- dup_summary %>%
    left_join(rows_by_mr, by = c("month", "region")) %>%
    mutate(share_of_rows = extra_rows / rows_raw)
  
  checks <- bind_rows(
    checks,
    tibble::tibble(check = c("Exact duplicate rows", "Conflicting account-month duplicates"),
                   rows = c(sum(exact_dup_flag), sum(conflicting_flag)))
  )
  
  clean <- raw[!key_dup_flag, ]
  
  add_fields <- function(d) {
    d %>% mutate(
      disb_month = format(disbursement_date, "%Y-%m"),
      is_new     = disb_month == month,
      is_active  = status == "Active",
      dpd30      = is_active & days_past_due >= 30,
      dpd90      = is_active & days_past_due >= 90,
      dpd_bucket = cut(days_past_due, DPD_BREAKS, labels = DPD_LABELS)
    )
  }
  
  list(
    raw = add_fields(raw),
    clean = add_fields(clean),
    checks = checks,
    dup_summary = dup_summary,
    months = sort(unique(raw$month)),
    products = sort(unique(raw$product)),
    regions = sort(unique(raw$region)),
    path = path,
    loaded_at = Sys.time()
  )
}

# -----------------------------------------------------------------------------
# Aggregation and formatting helpers
# -----------------------------------------------------------------------------
monthly_kpis <- function(d, group = NULL) {
  d %>%
    group_by(across(all_of(c("month", group)))) %>%
    summarise(
      accounts       = sum(is_active),
      outstanding    = sum(outstanding_bdt),
      new_accounts   = sum(is_new),
      new_lending    = sum(disbursed_amount_bdt[is_new]),
      n30            = sum(dpd30),
      n90            = sum(dpd90),
      os30           = sum(outstanding_bdt[dpd30]),
      closed         = sum(status == "Closed"),
      .groups = "drop"
    ) %>%
    mutate(
      dpd30_rate = ifelse(accounts > 0, n30 / accounts, NA_real_),
      dpd90_rate = ifelse(accounts > 0, n90 / accounts, NA_real_),
      os30_share = ifelse(outstanding > 0, os30 / outstanding, NA_real_)
    )
}

month_label <- function(m) format(as.Date(paste0(m, "-01")), "%b %Y")

fmt_cr <- function(x, digits = 2) {
  paste0("BDT ", formatC(x / 1e7, format = "f", digits = digits, big.mark = ","), " crore")
}
fmt_cr_short <- function(x) paste0("BDT ", formatC(x / 1e7, format = "f", digits = 1, big.mark = ","), " Cr")
fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")
fmt_pct <- function(x, digits = 1) paste0(formatC(100 * x, format = "f", digits = digits), "%")
fmt_pp  <- function(x) paste0(ifelse(x >= 0, "+", ""), formatC(100 * x, format = "f", digits = 2), " pp")
pct_change <- function(new, old) ifelse(is.na(old) | old == 0, NA_real_, new / old - 1)

delta_text <- function(new, old, type = c("pct", "pp")) {
  type <- match.arg(type)
  if (is.na(old)) return("No previous month in data")
  if (type == "pp") return(paste0(fmt_pp(new - old), " vs previous month"))
  ch <- pct_change(new, old)
  if (is.na(ch)) return("n/a vs previous month")
  paste0(ifelse(ch >= 0, "+", ""), formatC(100 * ch, format = "f", digits = 1), "% vs previous month")
}

# Metrics available in the Explorer tab
EX_METRICS <- tibble::tribble(
  ~key,          ~label,                          ~scale, ~is_pct, ~unit,
  "accounts",    "Active accounts",               1,      FALSE,   "Accounts",
  "outstanding", "Total outstanding",             1e7,    FALSE,   "BDT crore",
  "new_accounts","New accounts opened",           1,      FALSE,   "Accounts",
  "new_lending", "New lending",                   1e7,    FALSE,   "BDT crore",
  "n30",         "Loans 30+ DPD (count)",         1,      FALSE,   "Loans",
  "n90",         "Loans 90+ DPD (count)",         1,      FALSE,   "Loans",
  "dpd30_rate",  "30+ DPD rate",                  1,      TRUE,    "Share of active accounts",
  "dpd90_rate",  "90+ DPD (default) rate",        1,      TRUE,    "Share of active accounts",
  "os30_share",  "30+ DPD share of outstanding",  1,      TRUE,    "Share of outstanding"
)

# -----------------------------------------------------------------------------
#  Summary points (up to 6 sentences, all numbers computed)
#  Returns a character vector: one element per bullet
# -----------------------------------------------------------------------------
build_commentary <- function(m, sel_month, by_region, by_product, dup_note) {
  m <- m %>% arrange(month)
  cur <- m %>% filter(month == sel_month)
  if (nrow(cur) == 0 || cur$accounts == 0 && cur$outstanding == 0) {
    return("There are no accounts on book for this selection in the chosen month.")
  }
  idx  <- which(m$month == sel_month)
  prev <- if (idx > 1) m[idx - 1, ] else NULL
  lab  <- month_label(sel_month)
  plab <- if (!is.null(prev)) month_label(prev$month) else NULL
  s <- character(0)
  
  if (is.null(prev)) {
    s <- c(s, sprintf("Total outstanding balance was %s across %s active accounts in %s; this is the first month in the data, so no month-on-month comparison is available.",
                      fmt_cr(cur$outstanding), fmt_int(cur$accounts), lab))
  } else {
    ch <- pct_change(cur$outstanding, prev$outstanding)
    dir <- ifelse(cur$outstanding >= prev$outstanding, "up", "down")
    s <- c(s, sprintf("Total outstanding balance was %s in %s, %s %s (%s) from %s, with %s active accounts on book.",
                      fmt_cr(cur$outstanding), lab, dir,
                      paste0(formatC(abs(100 * ch), format = "f", digits = 1), "%"),
                      fmt_cr(abs(cur$outstanding - prev$outstanding)), plab,
                      fmt_int(cur$accounts)))
  }
  
  if (!is.null(prev)) {
    ch <- pct_change(cur$new_lending, prev$new_lending)
    ch_txt <- if (is.na(ch)) "" else sprintf(" (%s%s)", ifelse(ch >= 0, "+", ""),
                                             paste0(formatC(100 * ch, format = "f", digits = 1), "%"))
    s <- c(s, sprintf("%s new accounts were opened with %s of new lending%s, compared with %s accounts and %s in %s.",
                      fmt_int(cur$new_accounts), fmt_cr(cur$new_lending), ch_txt,
                      fmt_int(prev$new_accounts), fmt_cr(prev$new_lending), plab))
  } else {
    s <- c(s, sprintf("%s new accounts were opened with %s of new lending.",
                      fmt_int(cur$new_accounts), fmt_cr(cur$new_lending)))
  }
  
  win <- m[max(1, idx - 11):idx, ]
  ctx <- ""
  if (nrow(win) >= 3 && !is.na(cur$dpd30_rate)) {
    if (cur$dpd30_rate >= max(win$dpd30_rate, na.rm = TRUE)) {
      ctx <- sprintf(", the highest level in the last %d months", nrow(win))
    } else if (cur$dpd30_rate <= min(win$dpd30_rate, na.rm = TRUE)) {
      ctx <- sprintf(", the lowest level in the last %d months", nrow(win))
    }
  }
  if (!is.null(prev) && !is.na(prev$dpd30_rate)) {
    verb <- if (abs(cur$dpd30_rate - prev$dpd30_rate) < 0.0005) "was stable" else
      ifelse(cur$dpd30_rate > prev$dpd30_rate, "rose", "fell")
    s <- c(s, sprintf("The 30+ DPD rate %s from %s to %s compared with last month%s; the 90+ DPD (default) rate was %s (%s).",
                      verb, fmt_pct(prev$dpd30_rate, 2), fmt_pct(cur$dpd30_rate, 2), ctx,
                      fmt_pct(cur$dpd90_rate, 2), fmt_pp(cur$dpd90_rate - prev$dpd90_rate)))
  } else {
    s <- c(s, sprintf("The 30+ DPD rate was %s and the 90+ DPD (default) rate was %s%s.",
                      fmt_pct(cur$dpd30_rate, 2), fmt_pct(cur$dpd90_rate, 2), ctx))
  }
  
  r <- by_region %>% filter(month == sel_month, accounts > 0)
  p <- by_product %>% filter(month == sel_month, accounts > 0)
  parts <- character(0)
  if (nrow(r) > 1) {
    top <- r[which.max(r$dpd30_rate), ]
    parts <- c(parts, sprintf("%s has the highest regional 30+ DPD rate (%s)", top$region, fmt_pct(top$dpd30_rate, 1)))
  }
  if (nrow(p) > 1) {
    top <- p[which.max(p$dpd30_rate), ]
    parts <- c(parts, sprintf("%s is the weakest product (%s)", top$product, fmt_pct(top$dpd30_rate, 1)))
  }
  if (length(parts) > 0) {
    s <- c(s, paste0("Within the current selection, ", paste(parts, collapse = " and "), "."))
  }
  
  if (nzchar(dup_note)) s <- c(s, dup_note)
  
  head(s, 6)   # one sentence per bullet
}

# -----------------------------------------------------------------------------
#  Chart helper
# -----------------------------------------------------------------------------
PALETTE <- c("#0f4c5c", "#e36414", "#2a9d8f", "#6a4c93", "#9a031e", "#8d99ae", "#e9c46a", "#4cc9f0")

style_plot <- function(p, ytitle = NULL, yfmt = NULL, sel_month_lab = NULL) {
  p %>% layout(
    margin = list(l = 60, r = 20, t = 30, b = 50),
    legend = list(orientation = "h", y = -0.2),
    xaxis = list(title = ""),
    yaxis = list(title = ytitle, tickformat = yfmt, rangemode = "tozero", gridcolor = "#e6ecee", zeroline = FALSE),
    hovermode = "x unified",
    font = list(family = "Arial", size = 12)
  ) %>% config(displaylogo = FALSE)
}

# Register click events so charts can drive the filters
clickable <- function(p) event_register(p, "plotly_click")

# -----------------------------------------------------------------------------
#  User interface
# -----------------------------------------------------------------------------
kpi_definitions <- tibble::tribble(
  ~KPI, ~Definition, ~`Why it matters`,
  "Active accounts on book", "Count of rows with status = Active at month end (closed accounts have left the book).", "Size of the customer base being serviced; denominator for delinquency rates.",
  "Total outstanding (BDT)", "Sum of outstanding_bdt at month end (closed accounts are 0).", "Exposure at risk and the base that earns interest income.",
  "New accounts", "Accounts whose disbursement month equals the snapshot month.", "Shows sales momentum and whether lending appetite is changing.",
  "New lending (BDT)", "Sum of disbursed_amount_bdt for new accounts (for credit cards this is the new credit limit).", "Volume of new business; together with balances shows growth vs. run-off.",
  "30+ DPD rate", "Active accounts with days_past_due >= 30 divided by active accounts.", "Early-warning indicator: loans one month late often roll into default.",
  "90+ DPD (default) rate", "Active accounts with days_past_due >= 90 divided by active accounts.", "IDLC's default definition; drives provisions and credit losses."
)

ui <- page_sidebar(
  title = div(strong("IDLC Retail Lending - Portfolio Dashboard"),
              span(style = "font-size:0.8em; color:#6c757d; margin-left:12px;", textOutput("data_stamp", inline = TRUE))),
  theme = bs_theme(version = 5, bootswatch = "flatly", base_font = "Arial",
                   primary = "#0f4c5c", secondary = "#8d99ae", success = "#2a9d8f",
                   danger = "#c1121f", warning = "#e9c46a", info = "#4cc9f0",
                   bg = "#f6f9fa", fg = "#1d2b33"),
  fillable = FALSE,
  sidebar = sidebar(
    width = 300,
    uiOutput("month_ui"),
    div(class = "d-flex gap-1 mb-2",
        actionButton("prev_month", "\u25C0 Prev", class = "btn-sm btn-outline-primary flex-fill"),
        actionButton("play", "\u25B6 Play", class = "btn-sm btn-primary flex-fill"),
        actionButton("next_month", "Next \u25B6", class = "btn-sm btn-outline-primary flex-fill")),
    hr(),
    uiOutput("product_ui"),
    uiOutput("region_ui"),
    actionButton("reset_filters", "Reset product / region filters", class = "btn-sm btn-outline-secondary w-100"),
    hr(),
    checkboxInput("dq_fix", "Remove duplicate rows (recommended)", value = TRUE),
    tooltip(span(icon("circle-info"), "What does this do?"),
            "When ticked, repeated account-month rows are counted once. Untick to see the raw file as loaded."),
    hr(),
    downloadButton("dl_kpis", "Download monthly KPIs (CSV)", class = "btn-sm btn-outline-primary w-100 mb-2"),
    helpText(tags$b("Tips: "), "click a point on any trend chart to jump to that month; click a bar in the Products or Regions tabs to filter to it (click again to clear); use Play to animate through the months; drag the slider under the Explorer chart to zoom.")
  ),
  
  tags$head(tags$style(HTML("
    .card { border: 0; border-radius: 14px; box-shadow: 0 2px 10px rgba(15,76,92,.08); }
    .card-header { background: transparent; font-weight: 600; color: #0f4c5c; border-bottom: 1px solid #e6ecee; }
    .bslib-sidebar-layout > .sidebar, .sidebar {
      background: linear-gradient(180deg, #e3f1f1 0%, #f1f7f6 55%, #fdf3e7 100%) !important;
      border-right: 1px solid #d3e4e4; }
    .sidebar .form-label, .sidebar .control-label { color: #0f4c5c; font-weight: 600; }
    .sidebar .form-check-input:checked { background-color: #2a9d8f; border-color: #2a9d8f; }
    .navbar, header.navbar, .bslib-page-sidebar > header, .bslib-page-title {
      background: linear-gradient(120deg, #0b3a46 0%, #0f4c5c 45%, #2a9d8f 100%) !important;
      border-bottom: 3px solid #e36414; }
    .navbar *, .bslib-page-sidebar > header *, .bslib-page-title * { color: #ffffff !important; }
    .nav-tabs .nav-link.active { color: #0f4c5c; border-bottom: 3px solid #e36414; font-weight: 600; }
    .btn-primary { background: #0f4c5c; border-color: #0f4c5c; }
    .btn-primary:hover { background: #e36414; border-color: #e36414; }
  "))),
  uiOutput("dq_banner"),
  
  layout_column_wrap(
    width = 1 / 3, fill = FALSE,
    uiOutput("kpi_accounts"), uiOutput("kpi_outstanding"), uiOutput("kpi_new"),
    uiOutput("kpi_newamt"), uiOutput("kpi_dpd30"), uiOutput("kpi_dpd90")
  ),
  
  card(
    card_header(icon("list-check"), " Summary"),
    div(style = "font-size:1.02em; line-height:1.55;", uiOutput("commentary"))
  ),
  
  navset_card_tab(
    id = "tabs",
    nav_panel("Portfolio trends",
              layout_column_wrap(width = 1 / 2,
                                 card(card_header("Total outstanding (BDT crore)"), plotlyOutput("p_outstanding", height = 300)),
                                 card(card_header("Active accounts on book"), plotlyOutput("p_accounts", height = 300)),
                                 card(card_header("New accounts opened"), plotlyOutput("p_new", height = 300)),
                                 card(card_header("New lending (BDT crore)"), plotlyOutput("p_newamt", height = 300)))),
    nav_panel("Products",
              layout_column_wrap(width = 1 / 2,
                                 card(card_header("Outstanding by product - selected month (click a bar to filter)"), plotlyOutput("p_prod_os", height = 300)),
                                 card(card_header("30+ / 90+ DPD rate by product - selected month (click a bar to filter)"), plotlyOutput("p_prod_dpd", height = 300))),
              card(card_header("30+ DPD rate trend by product"), plotlyOutput("p_prod_trend", height = 320))),
    nav_panel("Regions",
              layout_column_wrap(width = 1 / 2,
                                 card(card_header("Outstanding by region - selected month (click a bar to filter)"), plotlyOutput("p_reg_os", height = 300)),
                                 card(card_header("30+ / 90+ DPD rate by region - selected month (click a bar to filter)"), plotlyOutput("p_reg_dpd", height = 300))),
              layout_column_wrap(width = 1 / 2,
                                 card(card_header("Number of 30+ DPD loans by region"), plotlyOutput("p_reg_count", height = 320)),
                                 card(card_header("30+ DPD rate trend by region"), plotlyOutput("p_reg_trend", height = 320)))),
    nav_panel("Delinquency",
              layout_column_wrap(width = 1 / 2,
                                 card(card_header("30+ and 90+ DPD rate (share of active accounts)"), plotlyOutput("p_dpd_rates", height = 320)),
                                 card(card_header("Share of outstanding balance that is 30+ DPD"), plotlyOutput("p_os30", height = 320))),
              card(card_header("DPD bucket mix of active accounts",
                               radioButtons("bucket_mode", NULL, choices = c("Share" = "share", "Count" = "count"),
                                            selected = "share", inline = TRUE)),
                   plotlyOutput("p_buckets", height = 340))),
    nav_panel("Explorer",
              card(card_header("Build your own chart"),
                   layout_column_wrap(width = 1 / 4, fill = FALSE,
                                      selectInput("ex_metric", "Metric", choices = setNames(EX_METRICS$key, EX_METRICS$label), selected = "outstanding"),
                                      selectInput("ex_group", "Split by", choices = c("Nothing (total)" = "none", "Product" = "product", "Region" = "region"), selected = "none"),
                                      selectInput("ex_type", "Chart type", choices = c("Line" = "line", "Grouped bars" = "bar", "Stacked bars" = "stack"), selected = "line"),
                                      div(style = "padding-top:32px;", downloadButton("dl_explorer", "Download chart data", class = "btn-sm btn-outline-primary"))),
                   plotlyOutput("p_explorer", height = 420)),
              card(card_header("Chart data"), DTOutput("t_explorer"))),
    nav_panel("Accounts",
              card(card_header("Accounts in the selected month (search, sort, filter; click a row to see its history)"),
                   downloadButton("dl_accounts", "Download these accounts (CSV)", class = "btn-sm btn-outline-primary mb-2"),
                   DTOutput("t_accts")),
              card(card_header(uiOutput("acct_title", inline = TRUE)),
                   layout_column_wrap(width = 1 / 2,
                                      plotlyOutput("p_acct_dpd", height = 280),
                                      plotlyOutput("p_acct_os", height = 280)))),
    nav_panel("Data quality",
              card(card_header("Validation checks on the loaded file"), DTOutput("t_checks", height = "auto")),
              card(card_header("Duplicate rows by month and region"), DTOutput("t_dups", height = "auto")),
              card(card_header("Investigation of the regional spike: raw file vs. de-duplicated"),
                   uiOutput("dq_explain"),
                   layout_column_wrap(width = 1 / 2,
                                      plotlyOutput("p_dq_count", height = 300),
                                      plotlyOutput("p_dq_rate", height = 300)))),
    nav_panel("KPI definitions",
              card(DTOutput("t_defs", height = "auto")),
              helpText("Rates are count-based (accounts), so a few large loans do not dominate them. The balance-weighted 30+ share is shown in the Delinquency tab."))
  )
)

# -----------------------------------------------------------------------------
#  Server logic
# -----------------------------------------------------------------------------
server <- function(input, output, session) {
  
  pf <- reactiveFileReader(10000, session, DATA_FILE, load_portfolio)
  
  output$data_stamp <- renderText({
    d <- pf()
    sprintf("Data: %s to %s (%d months, %s rows) | loaded %s",
            month_label(min(d$months)), month_label(max(d$months)), length(d$months),
            fmt_int(nrow(d$raw)), format(d$loaded_at, "%d %b %Y %H:%M"))
  })
  
  # --- filters built from the data (never hard-coded) -------------------------
  output$month_ui <- renderUI({
    d <- pf()
    ch <- setNames(rev(d$months), month_label(rev(d$months)))
    selectInput("month", "Reporting month", choices = ch, selected = max(d$months))
  })
  output$product_ui <- renderUI({
    d <- pf()
    checkboxGroupInput("product", "Product", choices = d$products, selected = d$products)
  })
  output$region_ui <- renderUI({
    d <- pf()
    checkboxGroupInput("region", "Region", choices = d$regions, selected = d$regions)
  })
  
  sel_month <- reactive({
    d <- pf()
    if (is.null(input$month) || !input$month %in% d$months) max(d$months) else input$month
  })
  
  set_month <- function(m) updateSelectInput(session, "month", selected = m)
  
  # --- month navigation: prev / next / play -----------------------------------
  observeEvent(input$prev_month, {
    d <- pf(); i <- match(sel_month(), d$months)
    if (i > 1) set_month(d$months[i - 1])
  })
  observeEvent(input$next_month, {
    d <- pf(); i <- match(sel_month(), d$months)
    if (i < length(d$months)) set_month(d$months[i + 1])
  })
  
  playing <- reactiveVal(FALSE)
  observeEvent(input$play, {
    if (!playing()) {
      d <- isolate(pf())
      if (isolate(sel_month()) == max(d$months)) set_month(d$months[1])  # restart from the beginning
    }
    playing(!playing())
    updateActionButton(session, "play", label = if (playing()) "\u23F8 Pause" else "\u25B6 Play")
  })
  observe({
    req(playing())
    invalidateLater(1500, session)
    isolate({
      d <- pf(); i <- match(sel_month(), d$months)
      if (i >= length(d$months)) {
        playing(FALSE)
        updateActionButton(session, "play", label = "\u25B6 Play")
      } else {
        set_month(d$months[i + 1])
      }
    })
  })
  
  # --- reset filters --------------------------------------------------------------
  observeEvent(input$reset_filters, {
    d <- pf()
    updateCheckboxGroupInput(session, "product", selected = d$products)
    updateCheckboxGroupInput(session, "region", selected = d$regions)
  })
  
  # --- click-to-filter / click-to-jump ----------------------------------------------
  # Click a point on any trend chart -> jump to that reporting month
  observeEvent(event_data("plotly_click", source = "trend"), {
    ev <- event_data("plotly_click", source = "trend")
    req(ev)
    d <- pf()
    m <- d$months[match(as.character(ev$x[1]), month_label(d$months))]
    if (!is.na(m)) set_month(m)
  })
  # Click a bar in the region charts -> filter to that region (click again to clear)
  observeEvent(event_data("plotly_click", source = "reg"), {
    ev <- event_data("plotly_click", source = "reg")
    req(ev)
    d <- pf(); r <- as.character(ev$x[1])
    req(r %in% d$regions)
    if (identical(sort(input$region), r)) updateCheckboxGroupInput(session, "region", selected = d$regions)
    else updateCheckboxGroupInput(session, "region", selected = r)
  })
  # Click a bar in the product charts -> filter to that product
  observeEvent(event_data("plotly_click", source = "prod"), {
    ev <- event_data("plotly_click", source = "prod")
    req(ev)
    d <- pf(); p <- as.character(ev$x[1])
    req(p %in% d$products)
    if (identical(sort(input$product), p)) updateCheckboxGroupInput(session, "product", selected = d$products)
    else updateCheckboxGroupInput(session, "product", selected = p)
  })
  
  # --- data ---------------------------------------------------------------------------
  base_data <- reactive({
    d <- pf()
    if (isTRUE(input$dq_fix)) d$clean else d$raw
  })
  
  filtered <- reactive({
    req(input$product, input$region)
    base_data() %>%
      filter(product %in% input$product, region %in% input$region, month <= sel_month())
  })
  
  m_total   <- reactive(monthly_kpis(filtered()))
  m_region  <- reactive(monthly_kpis(filtered(), "region"))
  m_product <- reactive(monthly_kpis(filtered(), "product"))
  
  dups_in_view <- reactive({
    d <- pf()
    req(input$product, input$region)
    d$raw %>%
      filter(product %in% input$product, region %in% input$region) %>%
      filter(duplicated(across(c(month, loan_account_number)))) %>%
      count(month, region, name = "extra_rows")
  })
  
  # --- data-quality banner ----------------------------------------------------
  output$dq_banner <- renderUI({
    d <- pf()
    if (nrow(d$dup_summary) == 0) {
      return(div(class = "alert alert-success", icon("check"),
                 " Data-quality checks passed: no duplicate account-month records found."))
    }
    items <- d$dup_summary %>%
      mutate(txt = sprintf("%s, %s: %s extra rows (%s of that month's rows for the region)",
                           region, month_label(month), fmt_int(extra_rows), fmt_pct(share_of_rows, 0)))
    status_txt <- if (isTRUE(input$dq_fix))
      "These rows are currently removed, so every figure counts each account once per month."
    else
      "WARNING: the fix is switched OFF - figures below include the duplicated rows and overstate counts."
    div(class = if (isTRUE(input$dq_fix)) "alert alert-warning" else "alert alert-danger",
        icon("triangle-exclamation"),
        strong(" Data-quality warning: duplicate account-month records detected. "),
        paste(items$txt, collapse = "; "), ". ", status_txt,
        " See the 'Data quality' tab for the investigation.")
  })
  
  # --- KPI cards ----------------------------------------------------------------
  cur_prev <- reactive({
    m <- m_total() %>% arrange(month)
    i <- which(m$month == sel_month())
    list(cur = if (length(i)) m[i, ] else NULL,
         prev = if (length(i) && i > 1) m[i - 1, ] else NULL)
  })
  
  kpi_box <- function(title, value, delta, icon_name, good_when_up = TRUE, raw_delta = NA) {
    col <- "primary"
    if (!is.na(raw_delta) && raw_delta != 0) {
      up <- raw_delta > 0
      col <- if (up == good_when_up) "success" else "danger"
    }
    value_box(title = title, value = span(value, style = "font-size:1.7rem;"), p(delta, style = "font-size:0.85em; margin:0;"),
              showcase = icon(icon_name), theme = col, height = "120px")
  }
  
  kpi_val <- function(field) {
    cp <- cur_prev()
    list(cur = if (is.null(cp$cur)) NA else cp$cur[[field]],
         prev = if (is.null(cp$prev)) NA else cp$prev[[field]])
  }
  
  output$kpi_accounts <- renderUI({
    v <- kpi_val("accounts")
    kpi_box("Active accounts on book", fmt_int(v$cur), delta_text(v$cur, v$prev), "users", TRUE, NA)
  })
  output$kpi_outstanding <- renderUI({
    v <- kpi_val("outstanding")
    kpi_box("Total outstanding", fmt_cr_short(v$cur), delta_text(v$cur, v$prev), "sack-dollar", TRUE, NA)
  })
  output$kpi_new <- renderUI({
    v <- kpi_val("new_accounts")
    kpi_box("New accounts opened", fmt_int(v$cur), delta_text(v$cur, v$prev), "user-plus", TRUE, NA)
  })
  output$kpi_newamt <- renderUI({
    v <- kpi_val("new_lending")
    kpi_box("New lending", fmt_cr_short(v$cur), delta_text(v$cur, v$prev), "hand-holding-dollar", TRUE, NA)
  })
  output$kpi_dpd30 <- renderUI({
    v <- kpi_val("dpd30_rate")
    kpi_box("30+ DPD rate", fmt_pct(v$cur, 2), delta_text(v$cur, v$prev, "pp"), "clock",
            FALSE, v$cur - v$prev)
  })
  output$kpi_dpd90 <- renderUI({
    v <- kpi_val("dpd90_rate")
    kpi_box("90+ DPD (default) rate", fmt_pct(v$cur, 2), delta_text(v$cur, v$prev, "pp"), "circle-exclamation",
            FALSE, v$cur - v$prev)
  })
  
  # --- summary (bullet list) --------------------------------------------------------
  output$commentary <- renderUI({
    note <- ""
    dv <- dups_in_view() %>% filter(month == sel_month())
    if (nrow(dv) > 0) {
      raw_n30 <- pf()$raw %>% filter(month == sel_month(), region %in% dv$region,
                                     product %in% input$product) %>% summarise(n = sum(dpd30)) %>% pull(n)
      cln_n30 <- pf()$clean %>% filter(month == sel_month(), region %in% dv$region,
                                       product %in% input$product) %>% summarise(n = sum(dpd30)) %>% pull(n)
      note <- sprintf("Data-quality note: %s duplicate rows for %s in %s %s; counted twice they would show %s loans 30+ DPD instead of %s.",
                      fmt_int(sum(dv$extra_rows)), paste(dv$region, collapse = ", "), month_label(sel_month()),
                      if (isTRUE(input$dq_fix)) "were removed" else "are INCLUDED in the figures above",
                      fmt_int(raw_n30), fmt_int(cln_n30))
    }
    pts <- build_commentary(m_total(), sel_month(), m_region(), m_product(), note)
    tags$ul(style = "margin:0; padding-left:1.2rem;",
            lapply(pts, function(x) tags$li(style = "margin-bottom:4px;", x)))
  })
  
  # --- label helper, honours the "months shown" window ----------------------------
  with_labels <- function(df) {
    df <- df %>% arrange(month)
    if (!is.null(input$window) && input$window != "all") {
      keep <- tail(sort(unique(df$month)), as.integer(input$window))
      df <- df %>% filter(month %in% keep)
    }
    df %>% mutate(month_label_f = factor(month_label(month), levels = unique(month_label(month))))
  }
  
  # --- trend charts (click a point to jump to that month) ----------------------------
  trend_line <- function(df, y, ytitle, yfmt = NULL, name = "", scale = 1, hover_fmt = ",.0f") {
    plot_ly(df, x = ~month_label_f, y = as.formula(paste0("~", y, "/", scale)), type = "scatter",
            mode = "lines+markers", name = name, source = "trend",
            line = list(color = PALETTE[1], width = 2.5),
            marker = list(color = PALETTE[1], size = 8),
            hovertemplate = paste0("%{x}<br>", ytitle, ": %{y:", hover_fmt, "}<extra></extra>")) %>%
      style_plot(ytitle, yfmt) %>% clickable()
  }
  
  output$p_outstanding <- renderPlotly(trend_line(with_labels(m_total()), "outstanding", "BDT crore", scale = 1e7, hover_fmt = ",.2f"))
  output$p_accounts    <- renderPlotly(trend_line(with_labels(m_total()), "accounts", "Accounts"))
  output$p_new <- renderPlotly({
    plot_ly(with_labels(m_total()), x = ~month_label_f, y = ~new_accounts, type = "bar", source = "trend",
            marker = list(color = PALETTE[2]),
            hovertemplate = "%{x}<br>New accounts: %{y:,}<extra></extra>") %>%
      style_plot("Accounts") %>% clickable()
  })
  output$p_newamt <- renderPlotly({
    plot_ly(with_labels(m_total()), x = ~month_label_f, y = ~new_lending / 1e7, type = "bar", source = "trend",
            marker = list(color = PALETTE[3]),
            hovertemplate = "%{x}<br>New lending: BDT %{y:,.2f} crore<extra></extra>") %>%
      style_plot("BDT crore") %>% clickable()
  })
  
  # --- product charts ----------------------------------------------------------
  output$p_prod_os <- renderPlotly({
    df <- m_product() %>% filter(month == sel_month())
    plot_ly(df, x = ~product, y = ~outstanding / 1e7, type = "bar", color = ~product, colors = PALETTE[1:3],
            source = "prod",
            hovertemplate = "%{x}<br>Outstanding: BDT %{y:,.2f} crore<extra></extra>") %>%
      style_plot("BDT crore") %>% layout(showlegend = FALSE) %>% clickable()
  })
  output$p_prod_dpd <- renderPlotly({
    df <- m_product() %>% filter(month == sel_month())
    plot_ly(df, x = ~product, y = ~dpd30_rate, type = "bar", name = "30+ DPD", source = "prod",
            marker = list(color = PALETTE[2]),
            hovertemplate = "%{x}<br>30+ DPD: %{y:.2%}<extra></extra>") %>%
      add_trace(y = ~dpd90_rate, name = "90+ DPD", marker = list(color = PALETTE[5]),
                hovertemplate = "%{x}<br>90+ DPD: %{y:.2%}<extra></extra>") %>%
      style_plot("Share of active accounts", ".1%") %>% layout(barmode = "group", hovermode = "closest") %>% clickable()
  })
  output$p_prod_trend <- renderPlotly({
    df <- with_labels(m_product())
    plot_ly(df, x = ~month_label_f, y = ~dpd30_rate, color = ~product, colors = PALETTE[1:3],
            type = "scatter", mode = "lines+markers", source = "trend",
            hovertemplate = "%{fullData.name}: %{y:.2%}<extra></extra>") %>%
      style_plot("30+ DPD rate", ".1%") %>% clickable()
  })
  
  # --- region charts -------------------------------------------------------------
  output$p_reg_os <- renderPlotly({
    df <- m_region() %>% filter(month == sel_month()) %>% arrange(desc(outstanding))
    df$region <- factor(df$region, levels = df$region)
    plot_ly(df, x = ~region, y = ~outstanding / 1e7, type = "bar", source = "reg",
            marker = list(color = PALETTE[1]),
            hovertemplate = "%{x}<br>Outstanding: BDT %{y:,.2f} crore<extra></extra>") %>%
      style_plot("BDT crore") %>% clickable()
  })
  output$p_reg_dpd <- renderPlotly({
    df <- m_region() %>% filter(month == sel_month()) %>% arrange(desc(dpd30_rate))
    df$region <- factor(df$region, levels = df$region)
    plot_ly(df, x = ~region, y = ~dpd30_rate, type = "bar", name = "30+ DPD", source = "reg",
            marker = list(color = PALETTE[2]),
            hovertemplate = "%{x}<br>30+ DPD: %{y:.2%}<extra></extra>") %>%
      add_trace(y = ~dpd90_rate, name = "90+ DPD", marker = list(color = PALETTE[5]),
                hovertemplate = "%{x}<br>90+ DPD: %{y:.2%}<extra></extra>") %>%
      style_plot("Share of active accounts", ".1%") %>% layout(barmode = "group", hovermode = "closest") %>% clickable()
  })
  output$p_reg_count <- renderPlotly({
    df <- with_labels(m_region())
    plot_ly(df, x = ~month_label_f, y = ~n30, color = ~region, colors = PALETTE[seq_along(unique(df$region))],
            type = "scatter", mode = "lines+markers", source = "trend",
            hovertemplate = "%{fullData.name}: %{y:,} loans<extra></extra>") %>%
      style_plot("Loans 30+ DPD") %>% clickable()
  })
  output$p_reg_trend <- renderPlotly({
    df <- with_labels(m_region())
    plot_ly(df, x = ~month_label_f, y = ~dpd30_rate, color = ~region, colors = PALETTE[seq_along(unique(df$region))],
            type = "scatter", mode = "lines+markers", source = "trend",
            hovertemplate = "%{fullData.name}: %{y:.2%}<extra></extra>") %>%
      style_plot("30+ DPD rate", ".1%") %>% clickable()
  })
  
  # --- delinquency charts --------------------------------------------------------
  output$p_dpd_rates <- renderPlotly({
    df <- with_labels(m_total())
    plot_ly(df, x = ~month_label_f, y = ~dpd30_rate, type = "scatter", mode = "lines+markers", name = "30+ DPD",
            source = "trend",
            line = list(color = PALETTE[2], width = 2.5), marker = list(color = PALETTE[2]),
            hovertemplate = "30+ DPD: %{y:.2%}<extra></extra>") %>%
      add_trace(y = ~dpd90_rate, name = "90+ DPD (default)", line = list(color = PALETTE[5], width = 2.5),
                marker = list(color = PALETTE[5]), hovertemplate = "90+ DPD: %{y:.2%}<extra></extra>") %>%
      style_plot("Share of active accounts", ".1%") %>% clickable()
  })
  output$p_os30 <- renderPlotly({
    df <- with_labels(m_total())
    plot_ly(df, x = ~month_label_f, y = ~os30_share, type = "scatter", mode = "lines+markers",
            source = "trend",
            line = list(color = PALETTE[4], width = 2.5), marker = list(color = PALETTE[4]),
            hovertemplate = "%{x}<br>30+ DPD balance share: %{y:.2%}<extra></extra>") %>%
      style_plot("Share of outstanding", ".1%") %>% clickable()
  })
  output$p_buckets <- renderPlotly({
    as_share <- !identical(input$bucket_mode, "count")
    df <- filtered() %>% filter(is_active) %>% count(month, dpd_bucket) %>%
      group_by(month) %>% mutate(share = n / sum(n)) %>% ungroup() %>%
      filter(dpd_bucket != "Current (0)") %>% with_labels()
    df$val <- if (as_share) df$share else df$n
    plot_ly(df, x = ~month_label_f, y = ~val, color = ~dpd_bucket, type = "bar", source = "trend",
            colors = c("#e9c46a", "#f4a261", "#e76f51", "#9a031e"),
            hovertemplate = if (as_share) "%{fullData.name}: %{y:.2%}<extra></extra>" else "%{fullData.name}: %{y:,} accounts<extra></extra>") %>%
      style_plot(if (as_share) "Share of active accounts (current accounts not shown)" else "Number of accounts (current accounts not shown)",
                 if (as_share) ".1%" else ",d") %>%
      layout(barmode = "stack") %>% clickable()
  })
  
  # --- Explorer ------------------------------------------------------------------------
  ex_data <- reactive({
    mm <- EX_METRICS %>% filter(key == input$ex_metric)
    g <- switch(input$ex_group, none = NULL, product = "product", region = "region")
    df <- monthly_kpis(filtered(), g)
    df$grp <- if (is.null(g)) "All" else df[[g]]
    df$val <- df[[mm$key]] / mm$scale
    list(df = with_labels(df), mm = mm)
  })
  
  output$p_explorer <- renderPlotly({
    e <- ex_data(); df <- e$df; mm <- e$mm
    hov <- paste0("%{fullData.name}: %{y:", if (mm$is_pct) ".2%" else ",.2f", "}<extra></extra>")
    p <- if (identical(input$ex_type, "line")) {
      plot_ly(df, x = ~month_label_f, y = ~val, color = ~grp, colors = PALETTE, type = "scatter",
              mode = "lines+markers", source = "trend", hovertemplate = hov)
    } else {
      plot_ly(df, x = ~month_label_f, y = ~val, color = ~grp, colors = PALETTE, type = "bar",
              source = "trend", hovertemplate = hov)
    }
    p %>% style_plot(mm$unit, if (mm$is_pct) ".1%" else NULL) %>%
      layout(barmode = if (identical(input$ex_type, "stack")) "stack" else "group",
             title = list(text = mm$label, font = list(size = 14)),
             margin = list(l = 60, r = 20, t = 40, b = 80),
             xaxis = list(rangeslider = list(visible = TRUE, thickness = 0.07))) %>%
      clickable()
  })
  
  ex_table <- reactive({
    e <- ex_data()
    e$df %>% transmute(Month = month_label(month), Group = grp, Value = round(val, 4))
  })
  output$t_explorer <- renderDT({
    datatable(ex_table(), options = list(pageLength = 10), rownames = FALSE, filter = "top")
  })
  output$dl_explorer <- downloadHandler(
    filename = function() paste0("explorer_", input$ex_metric, ".csv"),
    content = function(file) readr::write_csv(ex_table(), file)
  )
  
  # --- Accounts drill-down ---------------------------------------------------------------
  acct_data <- reactive({
    filtered() %>%
      filter(month == sel_month()) %>%
      arrange(desc(days_past_due), desc(outstanding_bdt)) %>%
      select(loan_account_number, product, region, disbursement_date, disbursed_amount_bdt,
             outstanding_bdt, days_past_due, dpd_bucket, status)
  })
  
  output$t_accts <- renderDT({
    datatable(
      acct_data() %>% mutate(product = factor(product), region = factor(region), status = factor(status)),
      colnames = c("Account", "Product", "Region", "Disbursed on", "Disbursed (BDT)",
                   "Outstanding (BDT)", "DPD", "DPD bucket", "Status"),
      rownames = FALSE, filter = "top", selection = "single",
      options = list(pageLength = 10, scrollX = TRUE)
    ) %>% formatRound(c("disbursed_amount_bdt", "outstanding_bdt"), 0)
  })
  
  output$dl_accounts <- downloadHandler(
    filename = function() paste0("accounts_", sel_month(), ".csv"),
    content = function(file) readr::write_csv(acct_data(), file)
  )
  
  acct_id <- reactive({
    i <- input$t_accts_rows_selected
    req(length(i) == 1)
    acct_data()$loan_account_number[i]
  })
  acct_hist <- reactive({
    id <- acct_id()
    base_data() %>% filter(loan_account_number == id) %>% arrange(month) %>%
      mutate(month_label_f = factor(month_label(month), levels = unique(month_label(month))))
  })
  
  output$acct_title <- renderUI({
    i <- input$t_accts_rows_selected
    if (length(i) != 1) return("Account history (select a row in the table above)")
    paste("Account history:", acct_id())
  })
  output$p_acct_dpd <- renderPlotly({
    df <- acct_hist()
    plot_ly(df, x = ~month_label_f, y = ~days_past_due, type = "scatter", mode = "lines+markers",
            line = list(color = PALETTE[5], width = 2.5), marker = list(color = PALETTE[5]),
            hovertemplate = "%{x}<br>DPD: %{y:,.0f}<extra></extra>") %>%
      style_plot("Days past due")
  })
  output$p_acct_os <- renderPlotly({
    df <- acct_hist()
    plot_ly(df, x = ~month_label_f, y = ~outstanding_bdt, type = "bar",
            marker = list(color = PALETTE[1]),
            hovertemplate = "%{x}<br>Outstanding: BDT %{y:,.0f}<extra></extra>") %>%
      style_plot("BDT")
  })
  
  # --- downloads -----------------------------------------------------------------------
  output$dl_kpis <- downloadHandler(
    filename = function() paste0("monthly_kpis_to_", sel_month(), ".csv"),
    content = function(file) readr::write_csv(m_total() %>% arrange(month), file)
  )
  
  # --- data-quality tab ------------------------------------------------------------
  output$t_checks <- renderDT({
    datatable(pf()$checks %>% rename(Check = check, `Rows affected` = rows),
              options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })
  output$t_dups <- renderDT({
    d <- pf()$dup_summary
    if (nrow(d) == 0) d <- tibble::tibble(month = character(), region = character(), type = character(),
                                          extra_rows = integer(), rows_raw = integer(), share_of_rows = numeric())
    datatable(d %>% mutate(share_of_rows = round(100 * share_of_rows, 1)) %>%
                rename(Month = month, Region = region, Type = type, `Extra rows` = extra_rows,
                       `Rows in file (month-region)` = rows_raw, `Share of rows (%)` = share_of_rows),
              options = list(dom = "t"), rownames = FALSE)
  })
  
  dq_regions <- reactive({
    d <- pf()
    if (nrow(d$dup_summary) > 0) return(unique(d$dup_summary$region))
    j <- monthly_kpis(d$raw, "region") %>% arrange(region, month) %>%
      group_by(region) %>% mutate(jump = n30 / lag(n30)) %>% ungroup()
    j$region[which.max(j$jump)]
  })
  
  dq_series <- reactive({
    d <- pf()
    bind_rows(
      monthly_kpis(d$raw %>% filter(region %in% dq_regions()), "region") %>% mutate(version = "Raw file"),
      monthly_kpis(d$clean %>% filter(region %in% dq_regions()), "region") %>% mutate(version = "De-duplicated")
    ) %>% with_labels()
  })
  
  output$dq_explain <- renderUI({
    d <- pf()
    if (nrow(d$dup_summary) == 0) return(p("No duplicates found in the current file."))
    s <- d$dup_summary[1, ]
    raw_m <- monthly_kpis(d$raw %>% filter(region == s$region), "region") %>% arrange(month)
    cln_m <- monthly_kpis(d$clean %>% filter(region == s$region), "region") %>% arrange(month)
    i <- which(raw_m$month == s$month)
    prev_txt <- if (i > 1) sprintf("%s in %s", fmt_int(raw_m$n30[i - 1]), month_label(raw_m$month[i - 1])) else "n/a"
    next_txt <- if (i < nrow(raw_m)) sprintf("%s in %s", fmt_int(raw_m$n30[i + 1]), month_label(raw_m$month[i + 1])) else "n/a (latest month)"
    tagList(
      p(sprintf("In the raw file the number of 30+ DPD loans in %s jumps to %s in %s (vs %s and %s), but every extra row is an exact copy of another row for the same account in the same month (%s extra rows, %s of the region's rows that month).",
                s$region, fmt_int(raw_m$n30[i]), month_label(s$month), prev_txt, next_txt,
                fmt_int(s$extra_rows), fmt_pct(s$share_of_rows, 0))),
      p(sprintf("The number of distinct accounts is unchanged (%s), and the 30+ DPD rate is %s in both versions because numerator and denominator double together. Conclusion: the spike in late-loan counts is a data-loading problem, not a genuine deterioration. The dashboard removes duplicate account-month rows by default and shows this warning.",
                fmt_int(cln_m$accounts[cln_m$month == s$month] + cln_m$closed[cln_m$month == s$month]),
                fmt_pct(cln_m$dpd30_rate[cln_m$month == s$month], 2)))
    )
  })
  
  output$p_dq_count <- renderPlotly({
    df <- dq_series()
    plot_ly(df, x = ~month_label_f, y = ~n30, color = ~version, colors = c(PALETTE[1], PALETTE[5]),
            type = "scatter", mode = "lines+markers",
            hovertemplate = "%{fullData.name}: %{y:,} loans<extra></extra>") %>%
      style_plot("Loans 30+ DPD") %>%
      layout(title = list(text = paste("Number of 30+ DPD loans -", paste(dq_regions(), collapse = ", ")), font = list(size = 13)))
  })
  output$p_dq_rate <- renderPlotly({
    df <- dq_series()
    plot_ly(df, x = ~month_label_f, y = ~dpd30_rate, color = ~version, colors = c(PALETTE[1], PALETTE[5]),
            type = "scatter", mode = "lines+markers",
            hovertemplate = "%{fullData.name}: %{y:.2%}<extra></extra>") %>%
      style_plot("30+ DPD rate", ".1%") %>%
      layout(title = list(text = paste("30+ DPD rate -", paste(dq_regions(), collapse = ", ")), font = list(size = 13)))
  })
  
  output$t_defs <- renderDT({
    datatable(kpi_definitions, options = list(dom = "t"), rownames = FALSE)
  })
}

shinyApp(ui, server)
