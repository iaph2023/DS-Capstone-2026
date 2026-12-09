# app.R
#
# Explorer for FERC Electric Quarterly Report data.
# Reads only the pre-aggregated cubes in data/, so every filter is instant and
# nothing touches the network. Run prep_cube.R first.

library(shiny); library(ggplot2); library(dplyr); library(tidyr); library(DT)

tx_cube <- read.csv("data/tx_cube.csv",     stringsAsFactors = FALSE)
ct_cube <- read.csv("data/ct_cube.csv",     stringsAsFactors = FALSE)
ct_q    <- read.csv("data/contracts_q.csv", stringsAsFactors = FALSE)
sellers <- read.csv("data/sellers.csv",     stringsAsFactors = FALSE)

POMONA <- "#00553A"; ACCENT <- "#F08000"
theme_eqr <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot")

# Filter choices, biggest first so the useful ones are at the top of the list.
by_size <- function(d, col, wt) d |>
  group_by(.data[[col]]) |> summarise(w = sum(.data[[wt]]), .groups = "drop") |>
  arrange(desc(w)) |> pull(1)

REGIONS  <- by_size(tx_cube, "ba",          "pos_mwh")
MARKETS  <- by_size(tx_cube, "market_type", "n_rows")
PRODUCTS <- by_size(tx_cube, "product",     "n_rows")
TERMS    <- by_size(tx_cube, "term",        "n_rows")
YEARS    <- range(tx_cube$year)

fmt <- function(x) format(round(x), big.mark = ",", scientific = FALSE)

ui <- fluidPage(
  tags$head(tags$style(HTML(sprintf("
    h2 { color:%s; font-weight:600; }
    .lede { color:#444; font-size:15px; margin-bottom:14px; }
    .stat { background:#f5f6f4; border-left:4px solid %s; padding:10px 14px;
            margin-bottom:8px; }
    .stat .n { font-size:21px; font-weight:600; color:%s; }
    .stat .l { font-size:12px; color:#666; text-transform:uppercase;
               letter-spacing:.4px; }
    .note { font-size:12.5px; color:#555; }
  ", POMONA, POMONA, POMONA)))),

  titlePanel("FERC Electric Quarterly Reports: an explorer"),
  p(class = "lede",
    "Wholesale electricity sales reported to FERC. Filter by region, market",
    "type, product and period, and the charts recompute from a pre-aggregated",
    "summary of the underlying filings."),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      radioButtons("measure", "Measure",
        choices = c("Transactions reported"        = "n_rows",
                    "Energy delivered (MWh)"       = "pos_mwh",
                    "Volume-weighted price ($/MWh)" = "price",
                    "Contract rows"                = "ct_rows"),
        selected = "n_rows"),

      sliderInput("yrs", "Period", min = floor(YEARS[1]), max = ceiling(YEARS[2]),
                  value = c(floor(YEARS[1]), ceiling(YEARS[2])),
                  step = 1, sep = ""),

      selectizeInput("ba", "Delivery region", choices = REGIONS, multiple = TRUE,
                     options = list(placeholder = "all regions")),

      selectizeInput("mkt", "Market type", choices = MARKETS, multiple = TRUE,
                     options = list(placeholder = "all market types")),

      selectizeInput("prod", "Product", choices = PRODUCTS, multiple = TRUE,
                     options = list(placeholder = "all products")),

      selectizeInput("term", "Term", choices = TERMS, multiple = TRUE,
                     options = list(placeholder = "all terms")),
      
      checkboxInput("fixkwh",
                    "Apply the kWh unit correction (see Notes)", value = TRUE),

      actionButton("reset", "Clear filters", class = "btn-sm"),
      hr(),
      uiOutput("filterNote")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        type = "tabs",

        tabPanel("Explore", br(),
          fluidRow(
            column(3, uiOutput("stat1")), column(3, uiOutput("stat2")),
            column(3, uiOutput("stat3")), column(3, uiOutput("stat4"))),
          br(),
          plotOutput("trend",   height = "320px"), br(),
          fluidRow(
            column(6, plotOutput("byRegion",  height = "360px")),
            column(6, plotOutput("byProduct", height = "360px")))),

        tabPanel("How you measure changes the answer", br(),
          p(class = "note",
            "The same regions, ranked two ways. Counting transactions says",
            "almost everywhere runs on an organized market. Counting energy",
            "says something very different, because an RTO reports a sale",
            "every five minutes while a bilateral deal reports a month in one",
            "row. The filters on the left apply here too."),
          plotOutput("compare", height = "520px")),

        tabPanel("Who sells what", br(),
          textInput("sellerSearch", NULL, placeholder = "search a seller"),
          DTOutput("sellerTable")),

        tabPanel("Notes", br(),
          htmlOutput("notes"))
      )
    )
  ),
  hr(),
  p(class = "note",
    "Ian Palmer, DS 190 capstone. Data: FERC Form No. 920, cleaned and",
    "republished by the Public Utility Data Liberation project (PUDL).")
)

server <- function(input, output, session) {

  observeEvent(input$reset, {
    updateSelectizeInput(session, "ba",   selected = character(0))
    updateSelectizeInput(session, "mkt",  selected = character(0))
    updateSelectizeInput(session, "prod", selected = character(0))
    updateSelectizeInput(session, "term", selected = character(0))
    updateSliderInput(session, "yrs",
                      value = c(floor(YEARS[1]), ceiling(YEARS[2])))
  })

  using_contracts <- reactive(input$measure == "ct_rows")
  
  # Which energy column to read: corrected, or the raw values the file holds.
  qty_col <- reactive(if (input$fixkwh) "pos_mwh" else "pos_mwh_raw")

  # Apply the sidebar to whichever cube the measure needs. Contracts do not
  # record a market type, so that filter is ignored there and the note says so.
  dat <- reactive({
    d <- if (using_contracts()) ct_cube else tx_cube
    d <- d |> filter(year >= input$yrs[1], year <= input$yrs[2] + 0.75)
    if (length(input$ba))   d <- d |> filter(ba      %in% input$ba)
    if (length(input$prod)) d <- d |> filter(product %in% input$prod)
    if (length(input$term)) d <- d |> filter(term    %in% input$term)
    if (length(input$mkt) && !using_contracts())
      d <- d |> filter(market_type %in% input$mkt)
    d
  })

  # One function turns a filtered slice into the selected measure, so every
  # chart below groups by something different and then calls this.
  measure_of <- function(d, by) {
    if (input$measure == "price") {
      d |> group_by(across(all_of(by))) |>
        summarise(value = sum(rev) / pmax(sum(priced_mwh), 1), .groups = "drop")
    } else {
      col <- if (using_contracts())            "n_rows"
      else if (input$measure == "pos_mwh") qty_col()
      else                               input$measure
      d |> group_by(across(all_of(by))) |>
        summarise(value = sum(.data[[col]]), .groups = "drop")
    }
  }

  mlabel <- reactive(switch(input$measure,
    n_rows   = "Transactions reported",
    pos_mwh  = "Energy delivered (MWh)",
    price    = "Volume-weighted price ($/MWh)",
    ct_rows  = "Contract rows"))

  output$filterNote <- renderUI({
    bits <- c()
    if (length(input$mkt) && using_contracts())
      bits <- c(bits, "Market type is ignored for contract measures, since the contracts table does not record it.")
    if (input$measure == "price")
      bits <- c(bits, "Price is weighted by energy and trimmed to $0-1000, per Section 5.")
    if (!length(bits)) bits <- "Leave a filter empty to include everything."
    div(class = "note", lapply(bits, p))
  })

  # -- summary tiles -------------------------------------------------------
  output$stat1 <- renderUI({
    v <- measure_of(dat(), character(0))$value
    div(class = "stat", div(class = "n", fmt(v)), div(class = "l", mlabel()))
  })
  output$stat2 <- renderUI({
    d <- dat()
    div(class = "stat", div(class = "n", length(unique(d$ba))),
        div(class = "l", "Delivery regions"))
  })
  output$stat3 <- renderUI({
    d <- dat()
    div(class = "stat", div(class = "n", length(unique(d$year_quarter))),
        div(class = "l", "Quarters"))
  })
  output$stat4 <- renderUI({
    if (using_contracts()) {
      q <- ct_q |> filter(year >= input$yrs[1], year <= input$yrs[2] + 0.75)
      # A contract still in force is refiled every quarter, so summing distinct
      # counts across quarters counts it once per quarter. Show the latest
      # quarter in range, where the number is actually correct.
      latest <- q |> slice_max(year, n = 1)
      div(class = "stat", div(class = "n", fmt(latest$n_contracts[1])),
          div(class = "l", paste("Contracts in", latest$year_quarter[1])))
    } else {
      d  <- dat(); qc <- qty_col()
      pct <- 100 * sum(d[[qc]][d$market_type == "RTO/ISO"]) /
        pmax(sum(d[[qc]]), 1)
      div(class = "stat", div(class = "n", sprintf("%.0f%%", pct)),
          div(class = "l", "Energy via RTO/ISO"))
    }
  })

  # -- charts --------------------------------------------------------------
  output$trend <- renderPlot({
    d <- measure_of(dat(), "year_quarter") |>
      mutate(year = as.numeric(substr(year_quarter, 1, 4)) +
                    (as.numeric(substr(year_quarter, 6, 6)) - 1) / 4) |>
      arrange(year)
    validate(need(nrow(d) > 0, "No data matches these filters."))

    ggplot(d, aes(year, value)) +
      geom_line(linewidth = 0.9, colour = POMONA) +
      geom_point(size = 1.5, colour = POMONA) +
      scale_y_continuous(labels = scales::comma) +
      labs(title = paste(mlabel(), "over time"), x = NULL, y = NULL) +
      theme_eqr
  })

  output$byRegion <- renderPlot({
    d <- measure_of(dat(), "ba") |> slice_max(value, n = 12)
    validate(need(nrow(d) > 0, "No data."))
    ggplot(d, aes(value, reorder(ba, value))) +
      geom_col(fill = POMONA, width = 0.75) +
      scale_x_continuous(labels = scales::comma) +
      labs(title = "By delivery region", x = mlabel(), y = NULL) + theme_eqr
  })

  output$byProduct <- renderPlot({
    d <- measure_of(dat(), "product") |> slice_max(value, n = 12)
    validate(need(nrow(d) > 0, "No data."))
    ggplot(d, aes(value, reorder(product, value))) +
      geom_col(fill = ACCENT, width = 0.75) +
      scale_x_continuous(labels = scales::comma) +
      labs(title = "By product", x = mlabel(), y = NULL) + theme_eqr
  })

  output$compare <- renderPlot({
    d <- tx_cube |> filter(year >= input$yrs[1], year <= input$yrs[2] + 0.75)
    if (length(input$ba))   d <- d |> filter(ba      %in% input$ba)
    if (length(input$prod)) d <- d |> filter(product %in% input$prod)
    if (length(input$term)) d <- d |> filter(term    %in% input$term)
    
    qc <- qty_col()
    
    d <- d |>
      group_by(ba) |>
      summarise(rows = sum(n_rows), mwh = sum(.data[[qc]]),
                rto_rows = sum(n_rows[market_type == "RTO/ISO"]),
                rto_mwh  = sum(.data[[qc]][market_type == "RTO/ISO"]),
                .groups = "drop") |>
      filter(mwh > 0) |>
      slice_max(mwh, n = 18) |>
      transmute(ba,
                `By transaction count` = 100 * rto_rows / pmax(rows, 1),
                `By energy delivered`  = 100 * rto_mwh  / pmax(mwh, 1)) |>
      pivot_longer(-ba, names_to = "basis", values_to = "pct")
    validate(need(nrow(d) > 0, "No data matches these filters."))

    ggplot(d, aes(pct, reorder(ba, pct), fill = basis)) +
      geom_col(position = "dodge", width = 0.75) +
      scale_fill_manual(values = c(`By transaction count` = ACCENT,
                                   `By energy delivered`  = POMONA)) +
      labs(title = "Organized market share, measured two ways",
           x = "Percent priced through an RTO or ISO", y = NULL, fill = NULL) +
      theme_eqr + theme(legend.position = "top")
  })

  # -- seller table --------------------------------------------------------
  output$sellerTable <- renderDT({
    d <- sellers
    if (nzchar(input$sellerSearch))
      d <- d |> filter(grepl(input$sellerSearch, seller, ignore.case = TRUE))
    d |> transmute(Seller = seller, Contracts = contracts, Buyers = buyers,
                   `Main product` = top_product, `Main region` = top_region,
                   `Median $/MWh` = median_rate) |>
      datatable(rownames = FALSE, selection = "none",
                options = list(pageLength = 12, dom = "tp"))
  })

  output$notes <- renderUI(HTML(sprintf("
    <p class='note'><b>What the numbers mean.</b> Everything here comes from a
    pre-aggregated summary of FERC filings, grouped by quarter, delivery region,
    market type, product, class and term. The app sums that summary, so any
    combination of filters is exact for the additive measures.</p>

          <p class='note'><b>Energy</b> counts only positive quantities, since about a
    fifth of transaction rows are negative and appear to be the buy side of a
    market settlement. It also applies a unit correction. The column PUDL calls
    standardized_quantity is not standardized: it holds whatever unit the filer
    used, and rate_units is what says which. Rows filed in dollars per
    kilowatt-hour are a thousand times too large, and although they are only
    0.03%% of the table they carry about 92%% of all reported energy. Those
    rows are divided by a thousand here. Untick the box in the sidebar to see
    the column exactly as it is published.</p>

    <p class='note'><b>Price</b> is weighted by energy, not an average of
    prices, and is trimmed to $0-1000/MWh. The untrimmed column runs from
    -$9.3m to $44.7m, which are filing errors.</p>

    <p class='note'><b>Contract rows</b> are rows, not contracts. One agreement
    is filed as one row per product and rate, and is refiled every quarter it
    stays in force, so the row count overstates the number of agreements by
    about three and a half times. The contract tile reports a distinct count
    for a single quarter, which is the only level at which that count is
    correct.</p>

    <p class='note'><b>Coverage.</b> %d quarters loaded, %s to %s. Sellers tab
    is the most recent quarter only. ERCOT, Alaska and Hawaii are outside
    FERC's jurisdiction and barely appear.</p>",
    length(unique(tx_cube$year_quarter)),
    min(tx_cube$year_quarter), max(tx_cube$year_quarter))))
}

shinyApp(ui, server)
