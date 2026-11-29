############################################
# Rate to Reality
# Mortgage rates, macroeconomic context, and home affordability
# Faith Stamm & Sydney Garbe
# Final Project - 2026
############################################

# Install once if needed:
# install.packages(c(
#   "shiny", "bslib", "dplyr", "tidyr", "ggplot2", "plotly",
#   "DT", "scales", "lubridate", "sandwich", "lmtest"
# ))

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)
library(scales)
library(lubridate)
library(sandwich)
library(lmtest)

palette <- list(
  ink = "#172B3A",
  teal = "#087E83",
  blue = "#4977A8",
  gold = "#D49B3D",
  coral = "#C96258",
  muted = "#657681",
  pale = "#F2F6F5"
)

series_labels <- c(
  FEDFUNDS = "Federal funds rate",
  DGS10 = "10-year Treasury yield",
  MORTGAGE30US = "30-year mortgage rate"
)

fetch_fred <- function(id) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id)
  data <- read.csv(url, na.strings = c(".", ""), stringsAsFactors = FALSE)
  date_column <- intersect(c("observation_date", "DATE"), names(data))
  if (ncol(data) != 2 || length(date_column) != 1 || !id %in% names(data)) {
    stop("FRED returned an unexpected data format for ", id, ".", call. = FALSE)
  }
  data %>%
    transmute(
      date = as.Date(.data[[date_column]]),
      value = as.numeric(.data[[id]])
    )
}

monthly_series <- function(id, new_name) {
  fetch_fred(id) %>%
    mutate(month = floor_date(date, "month")) %>%
    group_by(month) %>%
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
    mutate(value = ifelse(is.nan(value), NA_real_, value)) %>%
    rename(!!new_name := value)
}

load_data <- function() {
  series <- list(
    monthly_series("FEDFUNDS", "fedfunds"),
    monthly_series("DGS10", "treasury10"),
    monthly_series("MORTGAGE30US", "mortgage30"),
    monthly_series("CPIAUCSL", "cpi"),
    monthly_series("UNRATE", "unemployment"),
    monthly_series("USREC", "recession")
  )

  Reduce(function(x, y) inner_join(x, y, by = "month"), series) %>%
    arrange(month) %>%
    filter(month < floor_date(Sys.Date(), "month")) %>%
    mutate(
      inflation_yoy = 100 * (cpi / lag(cpi, 12) - 1),
      mortgage_spread = mortgage30 - treasury10,
      recession = ifelse(recession >= 0.5, 1, 0)
    ) %>%
    filter(if_all(
      c(fedfunds, treasury10, mortgage30, cpi, unemployment,
        inflation_yoy, recession),
      ~ !is.na(.x)
    ))
}

monthly_payment <- function(principal, annual_rate, years) {
  months <- as.numeric(years) * 12
  monthly_rate <- annual_rate / 100 / 12
  if (monthly_rate == 0) return(principal / months)
  principal * monthly_rate / (1 - (1 + monthly_rate)^(-months))
}

rolling_correlations <- function(data, window = 36) {
  if (nrow(data) < window) return(data.frame())
  ends <- seq.int(window, nrow(data))
  tibble(
    month = data$month[ends],
    `Mortgage & 10-year Treasury` = vapply(ends, function(end) {
      start <- end - window + 1
      cor(data$mortgage30[start:end], data$treasury10[start:end])
    }, numeric(1)),
    `Mortgage & federal funds` = vapply(ends, function(end) {
      start <- end - window + 1
      cor(data$mortgage30[start:end], data$fedfunds[start:end])
    }, numeric(1))
  ) %>%
    pivot_longer(-month, names_to = "relationship", values_to = "correlation")
}

app_theme <- bs_theme(
  version = 5,
  bootswatch = "minty",
  primary = palette$teal,
  secondary = palette$blue,
  success = palette$teal,
  base_font = font_google("DM Sans"),
  heading_font = font_google("DM Sans", wght = "700")
)

ui <- page_navbar(
  title = tagList(
    span(class = "brand-mark", "R"),
    span("Rate to Reality", class = "brand-name")
  ),
  id = "main_nav",
  theme = app_theme,
  header = tags$head(tags$style(HTML("
    :root { --ink: #172B3A; --teal: #087E83; --pale: #F2F6F5; --canvas: #F4F7F6; }
    body { color: var(--ink); background: var(--canvas); }
    .navbar { min-height:68px; padding:.5rem 1.15rem;
      background:rgba(255,255,255,.96)!important;
      border-bottom:1px solid rgba(23,43,58,.07);
      box-shadow:0 3px 18px rgba(23,43,58,.055); }
    .navbar-nav .nav-link { margin:0 2px; padding:.55rem .75rem!important;
      border-radius:9px; transition:.15s ease; }
    .navbar-nav .nav-link.active { color:white!important; background:var(--teal); }
    .navbar-nav .nav-link:hover { background:#EDF4F2; color:var(--teal)!important; }
    .container-fluid { max-width:1500px; }
    .tab-content { padding:20px 0 32px; }
    .bslib-sidebar-layout { border:0; gap:20px; }
    .sidebar { border:1px solid rgba(23,43,58,.06)!important; border-radius:16px!important;
      background:white!important; box-shadow:0 5px 22px rgba(23,43,58,.045); }
    .sidebar h4 { font-size:1.05rem; font-weight:800; letter-spacing:-.02em; }
    .form-control, .form-select { border-color:#DCE5E2; border-radius:9px; }
    .form-control:focus, .form-select:focus { border-color:#78B7B2;
      box-shadow:0 0 0 .22rem rgba(8,126,131,.12); }
    .irs--shiny .irs-bar { border-top-color:var(--teal); border-bottom-color:var(--teal);
      background:var(--teal); }
    .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background:var(--teal); }
    .irs--shiny .irs-handle { border-color:var(--teal); }
    .brand-mark { display:inline-grid; place-items:center; width:30px; height:30px;
      margin-right:9px; color:white; background:var(--teal); border-radius:9px;
      font-weight:800; font-size:15px; }
    .brand-name { font-weight:750; letter-spacing:-.03em; }
    .hero { position:relative; overflow:hidden; padding: clamp(24px, 5vw, 54px); border-radius:22px;
      color:white; background:linear-gradient(120deg,#14394A,#087E83 76%,#44A39B);
      margin-bottom:22px; }
    .hero:after { content:''; position:absolute; width:260px; height:260px; right:-95px; bottom:-165px;
      border:34px solid rgba(255,255,255,.09); border-radius:50%; }
    .hero > * { position:relative; z-index:1; }
    .hero h1 { max-width:820px; font-size:clamp(2rem,4vw,3.3rem);
      line-height:1.08; letter-spacing:-.045em; font-weight:800; }
    .hero p { max-width:760px; color:rgba(255,255,255,.86); font-size:1.08rem; }
    .eyebrow { color:#CDE9E4; text-transform:uppercase; letter-spacing:.12em;
      font-size:.75rem; font-weight:800; }
    .metric-card { border:1px solid rgba(23,43,58,.055); border-radius:16px;
      box-shadow:0 7px 24px rgba(23,43,58,.065); }
    .metric-label { color:#657681; font-size:.83rem; font-weight:700; text-transform:uppercase;
      letter-spacing:.06em; }
    .metric-value { color:#172B3A; font-size:clamp(1.6rem,3vw,2.25rem);
      line-height:1.2; font-weight:800; letter-spacing:-.04em; }
    .metric-note { color:#657681; font-size:.86rem; }
    .section-heading { margin:26px 0 14px; font-weight:800; letter-spacing:-.035em; }
    .soft-note { padding:14px 16px; color:#405864; background:#EAF3F1;
      border-left:4px solid #087E83; border-radius:8px; }
    .card { border:1px solid rgba(23,43,58,.055); border-radius:16px;
      box-shadow:0 5px 22px rgba(23,43,58,.052); }
    .card-header { background:white; border:0; padding:18px 20px 4px;
      font-weight:800; letter-spacing:-.015em; }
    .card-body { padding:18px 20px 20px; }
    .nav-link { font-weight:650; }
    .small-muted { color:#657681; font-size:.88rem; }
    .btn-primary { font-weight:700; }
    @media (max-width: 700px) {
      .hero { border-radius:14px; }
      .card-body { padding:15px; }
    }
  "))),

  nav_panel(
    "Overview",
    layout_sidebar(
      sidebar = sidebar(
        dateRangeInput(
          "dates", "Choose the time period",
          start = "2000-01-01", end = Sys.Date(),
          min = "1972-01-01", max = Sys.Date(),
          format = "yyyy-mm"
        ),
        checkboxGroupInput(
          "overview_series", "Show on the chart",
          choices = series_labels,
          selected = names(series_labels)
        ),
        helpText("Rates are monthly averages. Select at least 36 months for a meaningful comparison."),
        width = 300
      ),
      div(
        class = "hero",
        div(class = "eyebrow", "A data-driven guide to borrowing and affordability"),
        h1("What moves mortgage rates — and what do they mean for your budget?"),
        p("Explore how financial markets and the broader economy move alongside 30-year mortgage rates, then turn those patterns into a monthly home-cost estimate you can actually use.")
      ),
      uiOutput("data_status"),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        card(class = "metric-card", div(class = "metric-label", "30-year mortgage"), div(class = "metric-value", textOutput("latest_mortgage", inline = TRUE)), div(class = "metric-note", textOutput("latest_month", inline = TRUE))),
        card(class = "metric-card", div(class = "metric-label", "10-year Treasury"), div(class = "metric-value", textOutput("latest_treasury", inline = TRUE)), div(class = "metric-note", "A key long-term market benchmark")),
        card(class = "metric-card", div(class = "metric-label", "Mortgage spread"), div(class = "metric-value", textOutput("latest_spread", inline = TRUE)), div(class = "metric-note", "Mortgage rate minus Treasury yield")),
        card(class = "metric-card", div(class = "metric-label", "Inflation, year over year"), div(class = "metric-value", textOutput("latest_inflation", inline = TRUE)), div(class = "metric-note", "CPI change over the previous 12 months"))
      ),
      h2(class = "section-heading", "Start with the big picture"),
      card(
        card_header("Interest rates over time"),
        p(class = "small-muted", "The three lines share a percentage scale. Use the date and series controls to focus the story."),
        plotlyOutput("overview_trend", height = "390px")
      ),
      card(
        card_header("How to read the relationship"),
        p(class = "small-muted", textOutput("plain_language_insight"))
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header("Why don't mortgage rates simply follow the Fed?"),
          p("The federal funds rate is an overnight policy rate. A 30-year mortgage is priced in long-term markets and reflects expectations about future inflation and growth, investor demand, and the cost and risk of lending."),
          p("The 10-year Treasury yield is a useful benchmark, but lenders also price in servicing costs, prepayment risk, and the spread between mortgage-backed securities and Treasuries."),
          div(class = "soft-note", strong("This project looks for patterns, not causes. "), "A statistical relationship can be informative without proving that one series directly caused another.")
        ),
        card(
          card_header("What else is in the analysis?"),
          tags$ul(
            tags$li(strong("Inflation: "), "year-over-year CPI inflation."),
            tags$li(strong("Labor market: "), "the monthly unemployment rate."),
            tags$li(strong("Economic cycle: "), "NBER recession indicator from FRED."),
            tags$li(strong("Statistics: "), "rolling correlations and month-to-month regression with Newey–West standard errors.")
          ),
          actionButton("go_analysis", "Explore the evidence", class = "btn-primary")
        )
      )
    )
  ),

  nav_panel(
    "Rate Explorer",
    layout_sidebar(
      sidebar = sidebar(
        dateRangeInput(
          "explorer_dates", "Choose the time period",
          start = "2000-01-01", end = Sys.Date(),
          min = "1972-01-01", max = Sys.Date(),
          format = "yyyy-mm"
        ),
        checkboxGroupInput(
          "explorer_series", "Display rates",
          choices = series_labels,
          selected = names(series_labels)
        ),
        helpText("All lines are monthly averages, shown in percentage points."),
        width = 300
      ),
      h2(class = "section-heading", "Explore rate movements"),
      p("Compare the mortgage rate with the policy rate and the long-term Treasury yield. Then inspect the gap between mortgage rates and Treasury yields."),
      card(card_header("Selected rate series"), plotlyOutput("explorer_trend", height = "420px")),
      card(card_header("Mortgage–Treasury spread"), plotlyOutput("spread_plot", height = "300px")),
      div(class = "mt-3", downloadButton("download_data", "Download selected monthly data", class = "btn-primary"))
    )
  ),

  nav_panel(
    "What Moves Rates?",
    layout_sidebar(
      sidebar = sidebar(
        dateRangeInput(
          "analysis_dates", "Analysis period",
          start = "2000-01-01", end = Sys.Date(),
          min = "1972-01-01", max = Sys.Date(),
          format = "yyyy-mm"
        ),
        helpText("Use a longer period to see how relationships change across economic cycles."),
        width = 300
      ),
      h2(class = "section-heading", "Look beyond a single correlation"),
      p("Rates can trend together because of common economic conditions. These views compare both longer-run levels and month-to-month movements."),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Mortgage rate vs. 10-year Treasury"), plotlyOutput("scatter_treasury", height = "320px")),
        card(card_header("Rolling 36-month correlation"), plotlyOutput("rolling_plot", height = "320px"))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Correlation in rate levels"), plotOutput("level_corr", height = "320px")),
        card(card_header("Correlation in monthly changes"), plotOutput("change_corr", height = "320px"))
      ),
      card(
        card_header("Which factors move with monthly mortgage-rate changes?"),
        p("Exploratory model: monthly change in the 30-year mortgage rate is compared with monthly changes in the 10-year yield and federal funds rate, plus inflation, unemployment, and recession conditions. Predictors with no variation in the selected period are omitted and identified below. Newey–West standard errors account for some serial correlation and changing variance."),
        tableOutput("driver_model"),
        verbatimTextOutput("driver_model_info"),
        div(class = "soft-note", strong("Interpret with care. "), "This observational model does not establish cause and effect. Coefficients depend on the selected period, predictor overlap, model specification, and omitted factors.")
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("Average conditions by recession status"), tableOutput("recession_summary")),
        card(card_header("Monthly changes"), plotlyOutput("change_trend", height = "310px"))
      )
    )
  ),

  nav_panel(
    "Homebuyer Planner",
    layout_sidebar(
      sidebar = sidebar(
        h4("Build your estimate"),
        numericInput("price", "Home price ($)", 350000, min = 10000, step = 5000),
        sliderInput("down", "Down payment", min = 0, max = 50, value = 10, step = 1, post = "%"),
        numericInput("rate", "Annual mortgage rate (%)", 6.5, min = 0, max = 30, step = 0.125),
        selectInput("years", "Loan term", choices = c("15 years" = 15, "30 years" = 30), selected = 30),
        numericInput("tax", "Annual property tax ($)", 4200, min = 0, step = 100),
        numericInput("insurance", "Annual homeowners insurance ($)", 1800, min = 0, step = 100),
        numericInput("hoa", "Monthly HOA dues ($)", 0, min = 0, step = 25),
        numericInput("pmi", "Annual PMI estimate if down payment is under 20% (%)", 0.6, min = 0, max = 5, step = 0.1),
        hr(),
        h4("Check it against your budget"),
        numericInput("income", "Annual gross household income ($)", 80000, min = 0, step = 1000),
        numericInput("debts", "Other monthly debt payments ($)", 300, min = 0, step = 25),
        sliderInput("housing_share", "Target housing budget (% of gross monthly income)", 15, 40, value = 28, step = 1, post = "%"),
        width = 340
      ),
      h2(class = "section-heading", "A clearer picture of monthly home costs"),
      p("Adjust the assumptions to see how the purchase price, down payment, rate, taxes, and insurance affect an estimated monthly budget."),
      layout_columns(
        col_widths = c(4, 4, 4),
        card(class = "metric-card", div(class = "metric-label", "Estimated monthly housing cost"), div(class = "metric-value", textOutput("monthly_total", inline = TRUE)), div(class = "metric-note", "Principal, interest, taxes, insurance, PMI and HOA")),
        card(class = "metric-card", div(class = "metric-label", "Loan amount"), div(class = "metric-value", textOutput("loan_amount", inline = TRUE)), div(class = "metric-note", textOutput("down_payment_note", inline = TRUE))),
        card(class = "metric-card", div(class = "metric-label", "Budget check"), div(class = "metric-value", textOutput("budget_status", inline = TRUE)), div(class = "metric-note", textOutput("budget_detail", inline = TRUE)))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("What makes up the monthly estimate?"), plotOutput("payment_breakdown", height = "330px")),
        card(
          card_header("How much does the rate matter?"),
          p(class = "small-muted", "Each line uses the same home price and non-mortgage costs. These are hypothetical examples, not lender quotes."),
          plotlyOutput("scenario_plot", height = "300px"),
          textOutput("rate_sensitivity")
        )
      ),
      card(
        card_header("Your budget at a glance"),
        tableOutput("budget_table"),
        p(class = "small-muted", "This is an educational estimate, not financial advice, a loan offer, or an approval decision. Actual payments and affordability depend on lender terms, credit, debts, location, taxes, insurance, utilities, maintenance, closing costs, and savings.")
      ),
      div(class = "soft-note mt-3", strong("What this estimate leaves out: "), "closing costs, utilities, maintenance, mortgage-rate locks, and possible changes to taxes or insurance. PMI estimates are simplified and do not model when PMI may end.")
    )
  ),

  nav_panel(
    "Data & Methods",
    h2(class = "section-heading", "Sources, definitions, and limitations"),
    p("All series are retrieved from the Federal Reserve Bank of St. Louis FRED database when the app starts. Internet access is required."),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Data sources"),
        tags$ul(
          tags$li(tags$a("MORTGAGE30US — 30-Year Fixed Rate Mortgage Average", href = "https://fred.stlouisfed.org/series/MORTGAGE30US", target = "_blank")),
          tags$li(tags$a("DGS10 — 10-Year Treasury Constant Maturity Rate", href = "https://fred.stlouisfed.org/series/DGS10", target = "_blank")),
          tags$li(tags$a("FEDFUNDS — Federal Funds Effective Rate", href = "https://fred.stlouisfed.org/series/FEDFUNDS", target = "_blank")),
          tags$li(tags$a("CPIAUCSL — Consumer Price Index for All Urban Consumers", href = "https://fred.stlouisfed.org/series/CPIAUCSL", target = "_blank")),
          tags$li(tags$a("UNRATE — Civilian Unemployment Rate", href = "https://fred.stlouisfed.org/series/UNRATE", target = "_blank")),
          tags$li(tags$a("USREC — NBER based recession indicator", href = "https://fred.stlouisfed.org/series/USREC", target = "_blank"))
        )
      ),
      card(
        card_header("How the analysis is built"),
        tags$ol(
          tags$li("Daily Treasury yields and weekly mortgage rates are averaged by calendar month; monthly series are aligned to the same calendar month."),
          tags$li("Inflation is calculated as the percent change in CPI from 12 months earlier."),
          tags$li("Rate changes are first differences between consecutive months."),
          tags$li("Pearson correlations and rolling 36-month correlations describe association, not causation."),
          tags$li("The exploratory regression uses monthly rate changes and macroeconomic context, with Newey–West standard errors.")
        )
      )
    ),
    card(
      card_header("Important limitations"),
      tags$ul(
        tags$li("National mortgage-rate averages are not individual mortgage offers. Borrowers may receive different rates."),
        tags$li("Inflation, unemployment, Treasury yields, and policy rates are related; the model cannot isolate the independent causal effect of each."),
        tags$li("A monthly model simplifies complex expectations, mortgage-backed securities markets, lender pricing, and structural changes over time."),
        tags$li("FRED observations may be revised, and recent monthly values can be incomplete."),
        tags$li("Calculator results are estimates. They omit many costs and lender-specific rules.")
      )
    ),
    card(
      card_header("Analysis data preview"),
      DTOutput("data_table"),
      div(class = "mt-3", downloadButton("download_all", "Download complete analysis data"))
    ),
    p(class = "small-muted mt-3", "Project by Faith Stamm & Sydney Garbe. Cite FRED and each underlying data series in the final written report. Disclose AI assistance according to course policy.")
  )
)

server <- function(input, output, session) {
  load_error <- NULL
  raw_data <- tryCatch(
    load_data(),
    error = function(error) {
      load_error <<- conditionMessage(error)
      NULL
    }
  )

  observeEvent(input$go_analysis, {
    updateNavbarPage(session, "main_nav", selected = "What Moves Rates?")
  })

  output$data_status <- renderUI({
    if (is.null(raw_data)) {
      div(
        class = "alert alert-danger",
        strong("FRED data could not be loaded. "),
        "Check your internet connection and try restarting the app. Details: ",
        load_error
      )
    } else {
      div(
        class = "small-muted mb-3",
        paste0(
          "Data currently available from ",
          format(min(raw_data$month), "%B %Y"),
          " through ",
          format(max(raw_data$month), "%B %Y"),
          "."
        )
      )
    }
  })

  select_period <- function(dates) {
    req(raw_data, dates)
    data <- raw_data %>%
      filter(month >= as.Date(dates[1]), month <= as.Date(dates[2]))
    validate(need(nrow(data) >= 36, "Choose at least 36 months with complete data."))
    data
  }

  overview_data <- reactive(select_period(input$dates))
  explorer_data <- reactive(select_period(input$explorer_dates))
  analysis_data <- reactive(select_period(input$analysis_dates))

  output$latest_mortgage <- renderText({
    req(raw_data)
    latest <- tail(raw_data, 1)
    percent(latest$mortgage30 / 100, accuracy = 0.01)
  })
  output$latest_treasury <- renderText({
    req(raw_data)
    latest <- tail(raw_data, 1)
    percent(latest$treasury10 / 100, accuracy = 0.01)
  })
  output$latest_spread <- renderText({
    req(raw_data)
    latest <- tail(raw_data, 1)
    paste0(number(latest$mortgage_spread, accuracy = 0.01), " pp")
  })
  output$latest_inflation <- renderText({
    req(raw_data)
    latest <- tail(raw_data, 1)
    percent(latest$inflation_yoy / 100, accuracy = 0.1)
  })
  output$latest_month <- renderText({
    req(raw_data)
    paste("Latest complete month:", format(max(raw_data$month), "%B %Y"))
  })

  render_rates <- function(data, selected, height = 390) {
    validate(need(length(selected) > 0, "Choose at least one rate series to display."))
    long <- data %>%
      select(month, all_of(selected)) %>%
      pivot_longer(-month, names_to = "series", values_to = "rate") %>%
      mutate(series = recode(series, !!!as.list(series_labels)))
    colors <- c(
      "Federal funds rate" = palette$gold,
      "10-year Treasury yield" = palette$blue,
      "30-year mortgage rate" = palette$teal
    )
    plot <- ggplot(long, aes(month, rate, color = series,
                             text = paste0(series, "<br>", format(month, "%b %Y"),
                                           "<br>", number(rate, accuracy = 0.01), "%"))) +
      geom_line(linewidth = 0.95) +
      scale_color_manual(values = colors) +
      scale_y_continuous(labels = label_number(suffix = "%")) +
      labs(x = NULL, y = "Annual rate", color = NULL) +
      theme_minimal(base_size = 12) +
      theme(
        legend.position = "top",
        legend.text = element_text(color = palette$ink),
        panel.grid.minor = element_blank(),
        axis.title.y = element_text(color = palette$muted),
        plot.margin = margin(6, 12, 6, 6)
      )
    ggplotly(plot, tooltip = "text", height = height) %>%
      layout(hovermode = "x unified")
  }

  output$overview_trend <- renderPlotly({
    render_rates(overview_data(), input$overview_series)
  })
  output$plain_language_insight <- renderText({
    data <- overview_data()
    changes <- rate_changes(data)
    level_correlation <- cor(data$mortgage30, data$treasury10)
    change_correlation <- cor(changes$change_mortgage, changes$change_treasury)
    paste0(
      "From ", format(min(data$month), "%B %Y"), " to ",
      format(max(data$month), "%B %Y"),
      ", the mortgage rate and 10-year Treasury yield have a level correlation of ",
      number(level_correlation, accuracy = 0.01),
      " and a month-to-month change correlation of ",
      number(change_correlation, accuracy = 0.01),
      ". Comparing both helps separate long-run co-movement from shorter-term changes. ",
      "These are associations, not evidence that one rate causes the other."
    )
  })
  output$explorer_trend <- renderPlotly({
    render_rates(explorer_data(), input$explorer_series, 420)
  })
  output$spread_plot <- renderPlotly({
    data <- explorer_data()
    plot <- ggplot(data, aes(
      month, mortgage_spread,
      text = paste0(format(month, "%b %Y"), "<br>",
                    number(mortgage_spread, accuracy = 0.01), " percentage points")
    )) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#9AA8AF") +
      geom_line(color = palette$teal, linewidth = 1) +
      scale_y_continuous(labels = label_number(suffix = " pp")) +
      labs(x = NULL, y = "Mortgage rate minus Treasury yield") +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank())
    ggplotly(plot, tooltip = "text") %>% layout(hovermode = "x unified")
  })

  rate_changes <- function(data) {
    data %>%
      mutate(
        change_fedfunds = fedfunds - lag(fedfunds),
        change_treasury = treasury10 - lag(treasury10),
        change_mortgage = mortgage30 - lag(mortgage30)
      ) %>%
      filter(!is.na(change_mortgage))
  }

  output$scatter_treasury <- renderPlotly({
    data <- analysis_data()
    plot <- ggplot(data, aes(
      treasury10, mortgage30,
      text = paste0(format(month, "%b %Y"),
                    "<br>10-year Treasury: ", number(treasury10, accuracy = 0.01), "%",
                    "<br>Mortgage rate: ", number(mortgage30, accuracy = 0.01), "%")
    )) +
      geom_point(alpha = 0.5, color = palette$blue, size = 1.8) +
      geom_smooth(method = "lm", se = TRUE, color = palette$teal) +
      labs(x = "10-year Treasury yield (%)", y = "30-year mortgage rate (%)") +
      theme_minimal(base_size = 12)
    ggplotly(plot, tooltip = "text")
  })

  output$rolling_plot <- renderPlotly({
    data <- rolling_correlations(analysis_data())
    validate(need(nrow(data) > 0, "Select a period long enough to calculate rolling correlations."))
    plot <- ggplot(data, aes(month, correlation, color = relationship)) +
      geom_hline(yintercept = 0, color = "#9AA8AF", linetype = "dashed") +
      geom_line(linewidth = 0.9) +
      scale_color_manual(values = c(
        "Mortgage & 10-year Treasury" = palette$teal,
        "Mortgage & federal funds" = palette$gold
      )) +
      scale_y_continuous(limits = c(-1, 1)) +
      labs(x = NULL, y = "Pearson correlation", color = NULL) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom", panel.grid.minor = element_blank())
    ggplotly(plot, tooltip = c("x", "y", "color"))
  })

  correlation_plot <- function(data, columns) {
    correlation <- cor(data[, columns], use = "complete.obs")
    correlation_frame <- as.data.frame(as.table(correlation))
    names(correlation_frame) <- c("first", "second", "correlation")
    label_names <- c(
      fedfunds = "Federal funds",
      treasury10 = "10-year Treasury",
      mortgage30 = "Mortgage rate",
      change_fedfunds = "Federal funds change",
      change_treasury = "Treasury change",
      change_mortgage = "Mortgage change"
    )
    correlation_frame$first <- factor(
      label_names[as.character(correlation_frame$first)],
      levels = rev(unname(label_names[columns]))
    )
    correlation_frame$second <- factor(
      label_names[as.character(correlation_frame$second)],
      levels = unname(label_names[columns])
    )
    ggplot(correlation_frame, aes(first, second, fill = correlation)) +
      geom_tile(color = "white", linewidth = 1) +
      geom_text(aes(label = sprintf("%.2f", correlation)), fontface = "bold", size = 4) +
      scale_fill_gradient2(
        low = palette$coral, mid = "white", high = palette$teal,
        midpoint = 0, limits = c(-1, 1)
      ) +
      coord_equal() +
      labs(x = NULL, y = NULL, fill = "Pearson r") +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid = element_blank(),
        axis.text.x = element_text(angle = 25, hjust = 1, color = palette$ink),
        axis.text.y = element_text(color = palette$ink),
        legend.position = "bottom"
      )
  }

  output$level_corr <- renderPlot({
    data <- analysis_data()
    correlation_plot(data, c("fedfunds", "treasury10", "mortgage30"))
  })
  output$change_corr <- renderPlot({
    data <- rate_changes(analysis_data())
    correlation_plot(data, c("change_fedfunds", "change_treasury", "change_mortgage"))
  })

  output$change_trend <- renderPlotly({
    data <- rate_changes(analysis_data()) %>%
      select(month, change_fedfunds, change_treasury, change_mortgage) %>%
      pivot_longer(-month, names_to = "series", values_to = "change") %>%
      mutate(series = recode(
        series,
        change_fedfunds = "Federal funds",
        change_treasury = "10-year Treasury",
        change_mortgage = "Mortgage rate"
      ))
    plot <- ggplot(data, aes(month, change, color = series)) +
      geom_hline(yintercept = 0, color = "#9AA8AF", linetype = "dashed") +
      geom_line(linewidth = 0.8) +
      scale_color_manual(values = c(
        "Federal funds" = palette$gold,
        "10-year Treasury" = palette$blue,
        "Mortgage rate" = palette$teal
      )) +
      labs(x = NULL, y = "Monthly change (percentage points)", color = NULL) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "top", panel.grid.minor = element_blank())
    ggplotly(plot) %>% layout(hovermode = "x unified")
  })

  fit_driver_model <- reactive({
    data <- rate_changes(analysis_data())
    validate(need(nrow(data) >= 61, "Select at least 61 months for the macroeconomic model."))
    data <- data %>%
      transmute(
        change_mortgage,
        change_treasury,
        change_fedfunds,
        inflation_yoy,
        unemployment,
        recession
      )
    candidate_predictors <- c(
      "change_treasury", "change_fedfunds", "inflation_yoy",
      "unemployment", "recession"
    )
    predictors <- candidate_predictors[vapply(
      data[candidate_predictors],
      function(values) is.finite(sd(values)) && sd(values) > 0,
      logical(1)
    )]
    validate(need(
      length(predictors) > 0,
      "The selected period has no variation in the model predictors."
    ))
    model <- lm(
      reformulate(predictors, response = "change_mortgage"),
      data = data
    )
    attr(model, "omitted_predictors") <- setdiff(candidate_predictors, predictors)
    model
  })

  newey_west_table <- function(model) {
    lag_n <- max(1, floor(4 * (nobs(model) / 100)^(2 / 9)))
    coefficients <- lmtest::coeftest(
      model,
      vcov. = sandwich::NeweyWest(
        model, lag = lag_n, prewhite = FALSE, adjust = TRUE
      )
    )
    data.frame(
      Term = rownames(coefficients),
      Estimate = round(coefficients[, 1], 3),
      `NW standard error` = round(coefficients[, 2], 3),
      `t statistic` = round(coefficients[, 3], 2),
      `p value` = signif(coefficients[, 4], 3),
      check.names = FALSE,
      row.names = NULL
    )
  }

  output$driver_model <- renderTable({
    newey_west_table(fit_driver_model())
  }, striped = TRUE, bordered = FALSE, hover = TRUE)

  output$driver_model_info <- renderText({
    model <- fit_driver_model()
    paste0(
      "Observations: ", nobs(model),
      " | R-squared: ", round(summary(model)$r.squared, 3),
      " | Adjusted R-squared: ", round(summary(model)$adj.r.squared, 3),
      " | Newey-West lag: ",
      max(1, floor(4 * (nobs(model) / 100)^(2 / 9))),
      " month(s)",
      if (length(attr(model, "omitted_predictors")) > 0) {
        paste0(
          " | Omitted for no variation: ",
          paste(attr(model, "omitted_predictors"), collapse = ", ")
        )
      } else {
        ""
      }
    )
  })

  output$recession_summary <- renderTable({
    data <- analysis_data() %>%
      group_by(recession) %>%
      summarise(
        Months = n(),
        `Average mortgage rate` = mean(mortgage30),
        `Average 10-year yield` = mean(treasury10),
        `Average inflation` = mean(inflation_yoy),
        `Average unemployment` = mean(unemployment),
        .groups = "drop"
      ) %>%
      mutate(
        Period = ifelse(recession == 1, "Recession months", "Other months"),
        across(starts_with("Average"), ~ round(.x, 2))
      ) %>%
      select(Period, Months, everything(), -recession)
    data
  }, digits = 2, striped = TRUE, hover = TRUE)

  calc_parts <- reactive({
    planner_values <- c(
      input$price, input$down, input$rate, input$years,
      input$tax, input$insurance, input$hoa, input$pmi
    )
    validate(need(
      all(is.finite(as.numeric(planner_values))),
      "Enter a complete set of valid home-planning values."
    ))
    principal <- input$price * (1 - input$down / 100)
    pmi <- if (input$down < 20) principal * input$pmi / 100 / 12 else 0
    c(
      "Principal & interest" = monthly_payment(principal, input$rate, input$years),
      "Property tax" = input$tax / 12,
      "Homeowners insurance" = input$insurance / 12,
      "Estimated PMI" = pmi,
      "HOA dues" = input$hoa
    )
  })

  output$monthly_total <- renderText(dollar(sum(calc_parts()), accuracy = 1))
  output$loan_amount <- renderText({
    dollar(input$price * (1 - input$down / 100), accuracy = 1)
  })
  output$down_payment_note <- renderText({
    paste0(dollar(input$price * input$down / 100, accuracy = 1), " down (", input$down, "%)")
  })
  output$payment_breakdown <- renderPlot({
    data <- data.frame(item = names(calc_parts()), amount = as.numeric(calc_parts())) %>%
      filter(amount > 0)
    ggplot(data, aes(reorder(item, amount), amount)) +
      geom_col(fill = palette$teal, width = 0.68) +
      coord_flip() +
      scale_y_continuous(labels = dollar) +
      labs(x = NULL, y = "Estimated monthly cost") +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank())
  })

  output$scenario_plot <- renderPlotly({
    principal <- input$price * (1 - input$down / 100)
    fixed_costs <- sum(calc_parts()) - monthly_payment(principal, input$rate, input$years)
    rates <- seq(max(0, input$rate - 2), input$rate + 2, by = 0.25)
    scenarios <- data.frame(
      rate = rates,
      payment = vapply(
        rates,
        function(rate) monthly_payment(principal, rate, input$years) + fixed_costs,
        numeric(1)
      )
    )
    plot <- ggplot(scenarios, aes(
      rate, payment,
      text = paste0(number(rate, accuracy = 0.01), "% rate<br>",
                    dollar(payment, accuracy = 1), " per month")
    )) +
      geom_line(color = palette$teal, linewidth = 1.2) +
      geom_vline(xintercept = input$rate, linetype = "dashed", color = palette$coral) +
      scale_y_continuous(labels = dollar) +
      labs(x = "Hypothetical annual mortgage rate", y = "Estimated monthly cost") +
      theme_minimal(base_size = 12)
    ggplotly(plot, tooltip = "text")
  })

  output$rate_sensitivity <- renderText({
    principal <- input$price * (1 - input$down / 100)
    current <- monthly_payment(principal, input$rate, input$years)
    higher <- monthly_payment(principal, input$rate + 0.25, input$years)
    paste0(
      "A 0.25 percentage-point rate increase changes principal and interest by about ",
      dollar(higher - current, accuracy = 1),
      " per month."
    )
  })

  output$budget_status <- renderText({
    monthly_gross <- input$income / 12
    housing_budget <- monthly_gross * input$housing_share / 100
    if (sum(calc_parts()) <= housing_budget) "Within target" else "Above target"
  })

  output$budget_detail <- renderText({
    monthly_gross <- input$income / 12
    housing_budget <- monthly_gross * input$housing_share / 100
    difference <- housing_budget - sum(calc_parts())
    if (difference >= 0) {
      paste(dollar(difference, accuracy = 1), "under your monthly target")
    } else {
      paste(dollar(abs(difference), accuracy = 1), "over your monthly target")
    }
  })

  output$budget_table <- renderTable({
    monthly_gross <- input$income / 12
    estimated_housing <- sum(calc_parts())
    data.frame(
      Measure = c(
        "Gross monthly household income",
        "Target monthly housing budget",
        "Estimated monthly housing cost",
        "Housing cost as share of gross income",
        "Housing + other debt as share of gross income",
        "Other monthly debt payments"
      ),
      Estimate = c(
        dollar(monthly_gross, accuracy = 1),
        dollar(monthly_gross * input$housing_share / 100, accuracy = 1),
        dollar(estimated_housing, accuracy = 1),
        percent(estimated_housing / max(1, monthly_gross), accuracy = 0.1),
        percent((estimated_housing + input$debts) / max(1, monthly_gross), accuracy = 0.1),
        dollar(input$debts, accuracy = 1)
      )
    )
  }, striped = TRUE, bordered = FALSE, hover = TRUE)

  output$data_table <- renderDT({
    req(raw_data)
    datatable(
      raw_data %>%
        mutate(month = format(month, "%Y-%m")) %>%
        rename(
          Month = month,
          `Federal funds (%)` = fedfunds,
          `10-year Treasury (%)` = treasury10,
          `30-year mortgage (%)` = mortgage30,
          `CPI index` = cpi,
          `Unemployment (%)` = unemployment,
          `Year-over-year inflation (%)` = inflation_yoy,
          `Mortgage spread (pp)` = mortgage_spread,
          `Recession month` = recession
        ),
      options = list(pageLength = 8, scrollX = TRUE, searching = TRUE),
      rownames = FALSE
    )
  })

  make_download <- function(data, file) {
    write.csv(data, file, row.names = FALSE, na = "")
  }

  output$download_data <- downloadHandler(
    filename = function() paste0("rate-to-reality-selected-", Sys.Date(), ".csv"),
    content = function(file) make_download(explorer_data(), file)
  )
  output$download_all <- downloadHandler(
    filename = function() paste0("rate-to-reality-full-", Sys.Date(), ".csv"),
    content = function(file) {
      req(raw_data)
      make_download(raw_data, file)
    }
  )
}

shinyApp(ui, server)
