# ============================================================
# ETW2001 Assignment 3
# Regional E-Commerce Operations Dashboard
# ============================================================


# 1. Load packages --------------------------------------------

library(shiny)
library(plotly)
library(ggplot2)
library(ggrepel)


# 2. Read the dataset -----------------------------------------

# The CSV file must be in the same folder as app.R
supply_data <- read.csv(
  "data.csv",
  check.names = FALSE,
  stringsAsFactors = FALSE,
  fileEncoding = "latin1"
)


# 3. Validate the required data -------------------------------

required_columns <- c(
  "Order Id",
  "Order Item Id",
  "Order Region",
  "Category Name",
  "Shipping Mode",
  "Delivery Status",
  "order date (DateOrders)",
  "Order Profit Per Order",
  "Order Item Total"
)

missing_columns <- setdiff(
  required_columns,
  names(supply_data)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing required columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

missing_counts <- sapply(
  supply_data[required_columns],
  function(x) {
    sum(is.na(x) | trimws(as.character(x)) == "")
  }
)

stopifnot(all(missing_counts == 0))
stopifnot(!anyDuplicated(supply_data[["Order Item Id"]]))

# Confirm that order-level attributes are consistent
order_fields <- c(
  "Order Region",
  "Shipping Mode",
  "Delivery Status",
  "order date (DateOrders)"
)

inconsistent_orders <- sapply(
  order_fields,
  function(field) {
    values_by_order <- split(
      supply_data[[field]],
      supply_data[["Order Id"]]
    )
    
    sum(vapply(
      values_by_order,
      function(x) length(unique(x)) > 1,
      logical(1)
    ))
  }
)

stopifnot(all(inconsistent_orders == 0))


# 4. Prepare item-level data ----------------------------------

dashboard_items <- supply_data[, required_columns]

names(dashboard_items) <- c(
  "order_id",
  "item_id",
  "region",
  "category",
  "shipping_mode",
  "delivery_status",
  "order_date",
  "item_profit",
  "item_sales"
)

dashboard_items$order_date <- as.Date(
  dashboard_items$order_date,
  format = "%m/%d/%Y"
)

stopifnot(!anyNA(dashboard_items$order_date))
stopifnot(is.numeric(dashboard_items$item_profit))
stopifnot(is.numeric(dashboard_items$item_sales))
stopifnot(all(is.finite(dashboard_items$item_profit)))
stopifnot(all(is.finite(dashboard_items$item_sales)))

# Use the same delivery-status scope as the initial analysis
dashboard_items <- dashboard_items[
  dashboard_items$delivery_status %in% c(
    "Advance shipping",
    "Shipping on time",
    "Late delivery"
  ),
]

stopifnot(nrow(dashboard_items) > 0)

# Record losses from negative-profit items as positive amounts
dashboard_items$item_loss <- pmax(
  -dashboard_items$item_profit,
  0
)


# 5. Prepare order-level data ---------------------------------

# Sum all items within each order before classifying its profit
order_totals <- aggregate(
  dashboard_items[c("item_profit", "item_sales")],
  by = list(order_id = dashboard_items$order_id),
  FUN = sum
)

names(order_totals) <- c(
  "order_id",
  "profit",
  "sales"
)

order_totals$profit <- round(order_totals$profit, 2)
order_totals$sales <- round(order_totals$sales, 2)

order_details <- unique(
  dashboard_items[c(
    "order_id",
    "region",
    "shipping_mode",
    "delivery_status",
    "order_date"
  )]
)

stopifnot(!anyDuplicated(order_details$order_id))

dashboard_orders <- merge(
  order_details,
  order_totals,
  by = "order_id"
)

dashboard_orders$is_late <-
  dashboard_orders$delivery_status == "Late delivery"

dashboard_orders$loss_amount <- pmax(
  -dashboard_orders$profit,
  0
)


# 6. Prepare filter choices -----------------------------------

region_choices <- sort(unique(dashboard_orders$region))

shipping_choices <- sort(
  unique(dashboard_orders$shipping_mode)
)

date_limits <- range(dashboard_orders$order_date)

default_region <- "Western Europe"

stopifnot(default_region %in% region_choices)


# 7. Check the prepared data ----------------------------------

print(data.frame(
  orders = nrow(dashboard_orders),
  net_profit = sum(dashboard_orders$profit),
  loss_amount = sum(dashboard_orders$loss_amount),
  late_orders = sum(dashboard_orders$is_late),
  late_rate_pct = round(
    mean(dashboard_orders$is_late) * 100,
    2
  )
), digits = 12)








# 8. Define the dashboard interface ---------------------------

default_comparison <- intersect(
  c(
    "Western Europe",
    "Central America",
    "South America",
    "Oceania",
    "Northern Europe",
    "Central Africa"
  ),
  region_choices
)

ui <- fluidPage(
  
  # Style the header, navigation, filters and chart cards
  tags$head(
    tags$style(HTML("
      body {
        background: #F2F5F8;
        color: #243746;
        font-family: 'Segoe UI', Arial, sans-serif;
        font-size: 14px;
      }

      .container-fluid {
        max-width: 1600px;
        padding: 20px 26px;
      }

      .dashboard-header {
        background: linear-gradient(110deg, #17354A, #28556D);
        color: white;
        border-radius: 16px;
        padding: 22px 28px;
        margin-bottom: 22px;
        box-shadow: 0 6px 18px rgba(23, 53, 74, 0.10);
      }

      .header-eyebrow {
        color: #BDD7E5;
        font-size: 11px;
        font-weight: 700;
        letter-spacing: 2px;
        margin-bottom: 7px;
      }

      .dashboard-header h2 {
        margin: 0 0 8px;
        font-size: 28px;
        font-weight: 700;
      }

      .dashboard-header p {
        margin: 0;
        color: #DFEAF0;
        line-height: 1.5;
      }

      .well {
        background: white;
        border: 1px solid #E0E7ED;
        border-radius: 14px;
        padding: 20px;
        box-shadow: 0 3px 12px rgba(23, 53, 74, 0.04);
      }

      .filter-heading {
        font-size: 12px;
        font-weight: 700;
        letter-spacing: 1px;
        color: #28556D;
        margin: 0 0 14px;
        text-transform: uppercase;
      }

      .control-label {
        font-size: 13px;
        font-weight: 600;
        margin-bottom: 8px;
      }

      .form-control,
      .selectize-input {
        border-radius: 7px;
        border-color: #D7E1E8;
        box-shadow: none;
      }

      .form-control:focus,
      .selectize-input.focus {
        border-color: #2878A5;
        box-shadow: 0 0 0 2px rgba(40, 120, 165, 0.12);
      }

      .selectize-input .item {
        background: #EDF3F7 !important;
        color: #25465A !important;
        border-radius: 4px;
      }

      input[type='checkbox'],
      input[type='radio'] {
        accent-color: #2878A5;
      }

      .help-block {
        font-size: 12px;
        color: #6B7C89;
        line-height: 1.5;
      }

      hr {
        border-top: 1px solid #E8EDF1;
        margin: 20px 0;
      }

      .scope-note {
        background: #F2F6F9;
        border-radius: 8px;
        padding: 11px 12px;
        font-size: 12px;
        color: #5C7080;
        line-height: 1.5;
      }

      #chart_page {
        display: flex;
        flex-wrap: wrap;
        gap: 8px;
        background: white;
        border: 1px solid #E0E7ED;
        border-radius: 12px;
        padding: 8px;
        margin-bottom: 16px;
      }

      #chart_page > li {
        float: none;
        flex: 1 1 125px;
        margin: 0;
        text-align: center;
      }

      #chart_page > li > a {
        border-radius: 8px;
        color: #526878;
        font-weight: 600;
        padding: 12px 10px;
        transition: background 0.15s ease;
      }

      #chart_page > li > a:hover {
        background: #F1F5F8;
        color: #17354A;
      }

      #chart_page > li.active > a,
      #chart_page > li.active > a:hover,
      #chart_page > li.active > a:focus {
        background: #C45D24;
        color: white;
        box-shadow: 0 3px 8px rgba(196, 93, 36, 0.16);
      }

      .chart-panel {
        background: white;
        border: 1px solid #E0E7ED;
        border-radius: 14px;
        padding: 22px 24px;
        margin-bottom: 16px;
        box-shadow: 0 3px 12px rgba(23, 53, 74, 0.04);
      }

      .page-kicker {
        color: #B45422;
        font-size: 11px;
        font-weight: 700;
        letter-spacing: 1.5px;
        margin-bottom: 8px;
      }

      .chart-panel h3 {
        font-size: 22px;
        font-weight: 700;
        margin: 0 0 10px;
        color: #17354A;
      }

      .chart-description {
        color: #657987;
        font-size: 13px;
        line-height: 1.6;
        margin-bottom: 10px;
      }

      .focus-strip .chart-panel {
        padding: 14px 20px;
        border-left: 4px solid #2878A5;
      }

      .focus-strip h3 {
        font-size: 17px;
        margin-bottom: 7px;
      }

      .focus-strip h4 {
        font-size: 12px;
        font-weight: 600;
        color: #6B7C89;
        margin: 8px 0 5px;
      }

      .focus-strip .row p {
        font-size: 16px;
        font-weight: 700;
        color: #17354A;
        margin-bottom: 0;
      }

      .focus-strip p {
        font-size: 12px;
        margin-bottom: 4px;
      }

      .shiny-output-error-validation {
        color: #7B5A33;
        background: #FFF7EA;
        border-radius: 8px;
        padding: 18px;
      }

      @media (min-width: 992px) {
        .dashboard-body > .row > .col-sm-3 {
          position: sticky;
          top: 16px;
          max-height: calc(100vh - 32px);
          overflow-y: auto;
        }
      }

      @media (max-width: 767px) {
        .container-fluid {
          padding: 12px;
        }

        .dashboard-header {
          padding: 20px;
        }

        .dashboard-header h2 {
          font-size: 23px;
        }

        .chart-panel {
          padding: 16px 12px;
        }
      }
    "))
  ),
  
  # Display the dashboard title
  div(
    class = "dashboard-header",
    
    div(
      class = "header-eyebrow",
      "REGIONAL PERFORMANCE"
    ),
    
    h2("E-Commerce Operations"),
    
    p(
      "Identify priority regions, investigate losses, ",
      "and monitor delivery performance."
    )
  ),
  
  div(
    class = "dashboard-body",
    
    sidebarLayout(
      
      sidebarPanel(
        width = 3,
        
        div(class = "filter-heading", "Analysis scope"),
        
        dateRangeInput(
          inputId = "date_range",
          label = "Order date range",
          start = date_limits[1],
          end = date_limits[2],
          min = date_limits[1],
          max = date_limits[2],
          format = "yyyy-mm-dd"
        ),
        
        checkboxGroupInput(
          inputId = "shipping_modes",
          label = "Shipping modes",
          choices = shipping_choices,
          selected = shipping_choices
        ),
        
        helpText(
          "These filters apply to all five pages."
        ),
        
        # Show comparison controls on the regional pages
        conditionalPanel(
          condition = paste0(
            "input.chart_page == 'regions' || ",
            "input.chart_page == 'delivery'"
          ),
          
          hr(),
          
          div(class = "filter-heading", "Compare regions"),
          
          selectizeInput(
            inputId = "comparison_regions",
            label = "Regions to compare",
            choices = region_choices,
            selected = default_comparison,
            multiple = TRUE
          ),
          
          helpText(
            "This selection controls the Regions and Delivery pages."
          )
        ),
        
        # Switch the regional comparison between amount and sales-relative losses
        conditionalPanel(
          condition = "input.chart_page == 'regions'",
          hr(),
          div(class = "filter-heading", "Regional measure"),
          radioButtons(
            inputId = "region_metric",
            label = NULL,
            choices = c(
              "Loss amount" = "loss_amount",
              "Losses as % of sales" = "loss_sales_pct"
            ),
            selected = "loss_amount"
          )
        ),

        # Keep the focus selector available across all pages
        hr(),
        
        div(class = "filter-heading", "Focus region"),
        
        selectInput(
          inputId = "focus_region",
          label = "Region to investigate",
          choices = region_choices,
          selected = default_region
        ),
        
        helpText(
          "Controls the Profit, Categories and Trend pages."
        ),
        
        # Show category controls only on the category page
        conditionalPanel(
          condition = "input.chart_page == 'categories'",
          
          hr(),
          
          div(class = "filter-heading", "Category view"),
          
          radioButtons(
            inputId = "category_metric",
            label = "Measure",
            choices = c(
              "Loss amount" = "loss_amount",
              "Losses as % of sales" = "loss_sales_pct"
            ),
            selected = "loss_amount"
          ),
          
          sliderInput(
            inputId = "top_categories",
            label = "Number of categories",
            min = 5,
            max = 20,
            value = 10,
            step = 1
          ),
          
          helpText(
            "Both views use the same categories, selected by loss amount."
          )
        ),
        
        # Show delivery controls only on the delivery page
        conditionalPanel(
          condition = "input.chart_page == 'delivery'",
          
          hr(),
          
          div(class = "filter-heading", "Delivery measure"),
          
          radioButtons(
            inputId = "heatmap_metric",
            label = NULL,
            choices = c(
              "Late delivery rate" = "late_rate",
              "Number of late orders" = "late_count"
            ),
            selected = "late_rate"
          )
        ),
        
        # Show trend controls only on the trend page
        conditionalPanel(
          condition = "input.chart_page == 'trend'",
          
          hr(),
          
          div(class = "filter-heading", "Trend measure"),
          
          radioButtons(
            inputId = "trend_metric",
            label = NULL,
            choices = c(
              "Late delivery rate" = "late_rate",
              "Losses from loss-making orders" = "loss_amount"
            ),
            selected = "late_rate"
          )
        ),
        
        hr(),
        
        div(
          class = "scope-note",
          "Canceled shipments are excluded. ",
          "Selections are retained when you switch pages."
        )
      ),
      
      mainPanel(
        width = 9,
        
        tabsetPanel(
          id = "chart_page",
          type = "pills",
          selected = "regions",
          
          # Display the shared regional summary on detail pages
          header = conditionalPanel(
            condition = paste0(
              "input.chart_page == 'profit' || ",
              "input.chart_page == 'categories' || ",
              "input.chart_page == 'trend'"
            ),
            
            div(
              class = "focus-strip",
              uiOutput("focus_summary")
            )
          ),
          
          # Page 1: Regional comparison
          tabPanel(
            title = "1  Regions",
            value = "regions",
            
            div(
              class = "chart-panel",
              
              div(class = "page-kicker", "COMPARE"),
              
              h3("Which regions need closer attention?"),
              
              p(
                class = "chart-description",
                "Compare loss amounts or losses relative to sales, alongside delivery delays. ",
                "Click a bubble to open that region's profit view."
              ),
              
              plotlyOutput(
                outputId = "region_plot",
                height = "460px"
              ),
              uiOutput("region_measure_note")
            )
          ),
          
          # Page 2: Regional profit
          tabPanel(
            title = "2  Profit",
            value = "profit",
            
            div(
              class = "chart-panel",
              
              div(class = "page-kicker", "UNDERSTAND"),
              
              h3("How much do losses reduce profit?"),
              
              p(
                class = "chart-description",
                "See how profitable and loss-making orders ",
                "combine to produce the region's net profit."
              ),
              
              plotlyOutput(
                outputId = "profit_plot",
                height = "380px"
              )
            )
          ),
          
          # Page 3: Product categories
          tabPanel(
            title = "3  Categories",
            value = "categories",
            
            div(
              class = "chart-panel",
              
              div(class = "page-kicker", "INVESTIGATE"),
              
              h3("Which product categories need attention?"),
              
              p(
                class = "chart-description",
                "Compare loss amounts and losses as a percentage of category sales. ",
                "Losses are summed from individual loss-making items. ",
                "The percentage uses sales from all included items in each category."
              ),
              
              plotlyOutput(
                outputId = "category_plot",
                height = "460px"
              )
            )
          ),
          
          # Page 4: Delivery performance
          tabPanel(
            title = "4  Delivery",
            value = "delivery",
            
            div(
              class = "chart-panel",
              
              div(class = "page-kicker", "LOCATE"),
              
              h3("Where are delivery delays concentrated?"),
              
              p(
                class = "chart-description",
                "Compare shipping modes across regions. ",
                "Switch between delay rates and late-order counts ",
                "to assess frequency and scale."
              ),
              
              plotlyOutput(
                outputId = "shipping_plot",
                height = "480px"
              )
            )
          ),
          
          # Page 5: Monthly performance
          tabPanel(
            title = "5  Trend",
            value = "trend",
            
            div(
              class = "chart-panel",
              
              div(class = "page-kicker", "MONITOR"),
              
              h3("Does the problem persist over time?"),
              
              p(
                class = "chart-description",
                "Hover over points to check monthly order counts. ",
                "Gaps indicate months without recorded orders."
              ),
              
              plotlyOutput(
                outputId = "trend_plot",
                height = "400px"
              )
            )
          )
        )
      )
    )
  )
)
# 9. Define shared chart helpers ------------------------------

format_count <- function(x) {
  scales::comma(x, accuracy = 1)
}

format_amount <- function(x) {
  scales::comma(x, accuracy = 0.01)
}

dashboard_theme <- function() {
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor = element_blank(),
      axis.text = element_text(
        colour = "#263238",
        face = "bold"
      ),
      axis.title = element_text(face = "bold"),
      legend.title = element_text(face = "bold"),
      legend.position = "bottom",
      plot.margin = margin(15, 20, 15, 15)
    )
}

make_interactive <- function(
    chart,
    chart_title,
    source_id = "other") {
  
  widget <- plotly::ggplotly(
    chart,
    tooltip = "text",
    source = source_id
  )
  
  widget <- plotly::layout(
    widget,
    title = list(
      text = chart_title,
      x = 0,
      font = list(size = 14)
    ),
    margin = list(t = 65, b = 85),
    hoverlabel = list(align = "left")
  )
  
  plotly::config(
    widget,
    displaylogo = FALSE,
    scrollZoom = FALSE
  )
}


# 10. Define server logic -------------------------------------

server <- function(input, output, session) {
  
  # Filter orders using the shared controls
  filtered_orders <- reactive({
    
    req(input$date_range)
    
    shiny::validate(
      shiny::need(
        length(input$date_range) == 2 &&
          !anyNA(input$date_range),
        "Select a valid date range."
      ),
      shiny::need(
        length(input$shipping_modes) > 0,
        "Select at least one shipping mode."
      )
    )
    
    shiny::validate(
      shiny::need(
        input$date_range[1] <= input$date_range[2],
        "The start date must be before the end date."
      )
    )
    
    d <- dashboard_orders[
      dashboard_orders$order_date >= input$date_range[1] &
        dashboard_orders$order_date <= input$date_range[2] &
        dashboard_orders$shipping_mode %in%
        input$shipping_modes,
    ]
    
    shiny::validate(
      shiny::need(
        nrow(d) > 0,
        "No orders match these filters. Adjust the selection."
      )
    )
    
    d
  })
  
  
  # Preserve complete orders when selecting their item records
  filtered_items <- reactive({
    
    order_ids <- filtered_orders()$order_id
    
    dashboard_items[
      dashboard_items$order_id %in% order_ids,
    ]
  })
  
  
  # Select orders for the detailed regional views
  focus_orders <- reactive({
    
    req(input$focus_region)
    
    d <- filtered_orders()
    d <- d[d$region == input$focus_region, ]
    
    shiny::validate(
      shiny::need(
        nrow(d) > 0,
        "No orders for this focus region under the current filters."
      )
    )
    
    d
  })
  
  
  # Select item records for the category view
  focus_items <- reactive({
    
    order_ids <- focus_orders()$order_id
    d <- filtered_items()
    
    d[d$order_id %in% order_ids, ]
  })
  
  
  # Summarise the selected comparison regions
  comparison_summary <- reactive({
    
    shiny::validate(
      shiny::need(
        length(input$comparison_regions) > 0,
        "Select at least one region to compare."
      )
    )
    
    d <- filtered_orders()
    d <- d[d$region %in% input$comparison_regions, ]
    
    shiny::validate(
      shiny::need(
        nrow(d) > 0,
        "No orders for the selected comparison regions."
      )
    )
    
    result <- do.call(
      rbind,
      lapply(split(d, d$region), function(x) {
        data.frame(
          region = x$region[1],
          orders = nrow(x),
          sales = sum(x$sales),
          loss_per_order = sum(x$loss_amount) / nrow(x),
          loss_sales_pct = if (sum(x$sales) > 0) {
            sum(x$loss_amount) / sum(x$sales) * 100
          } else { NA_real_ },
          profit_margin_pct = if (sum(x$sales) > 0) {
            sum(x$profit) / sum(x$sales) * 100
          } else { NA_real_ },
          loss_amount = sum(x$loss_amount),
          net_profit = sum(x$profit),
          late_orders = sum(x$is_late),
          late_rate_pct = mean(x$is_late) * 100
        )
      })
    )
    
    rownames(result) <- NULL
    result
  })
  
  
  # Benchmark all regions using the same date and shipping-mode filters
  company_loss_benchmark <- reactive({
    d <- filtered_orders()
    total_sales <- sum(d$sales)
    if (total_sales > 0) sum(d$loss_amount) / total_sales * 100 else NA_real_
  })

  output$region_measure_note <- renderUI({
    req(input$region_metric)
    if (identical(input$region_metric, "loss_sales_pct")) {
      d <- comparison_summary()
      omitted <- sum(!is.finite(d$loss_sales_pct))
      p(
        class = "chart-description",
        "Losses as % of sales = losses from loss-making orders / sales from all included orders x 100. ",
        "The company reference includes all regions for the selected dates and shipping modes.",
        if (omitted > 0) paste0(
          " Regions without positive sales are omitted from this view: ", omitted, "."
        )
      )
    } else {
      p(
        class = "chart-description",
        "Losses are summed after item profits are combined within each order. ",
        "Switch to Losses as % of sales to compare losses relative to regional sales."
      )
    }
  })

  # Display the active scope and focus-region measures
  output$focus_summary <- renderUI({
    
    d <- focus_orders()
    
    div(
      class = "chart-panel",
      
      h3(paste("Focus region:", input$focus_region)),
      
      p(
        paste(
          "Order dates:",
          input$date_range[1],
          "to",
          input$date_range[2]
        )
      ),
      
      p(
        paste(
          "Shipping modes:",
          paste(input$shipping_modes, collapse = ", ")
        )
      ),
      
      fluidRow(
        column(
          3,
          h4("Orders"),
          p(format_count(nrow(d)))
        ),
        column(
          3,
          h4("Net profit"),
          p(format_amount(sum(d$profit)))
        ),
        column(
          3,
          h4("Order-level losses"),
          p(format_amount(sum(d$loss_amount)))
        ),
        column(
          3,
          h4("Late delivery"),
          p(paste0(
            round(mean(d$is_late) * 100, 2),
            "% | ",
            format_count(sum(d$is_late)),
            " orders"
          ))
        )
      )
    )
  })
  
  
  # Chart 1: Compare the scale and sales-relative size of order losses
  output$region_plot <- renderPlotly({
    req(input$region_metric)
    d <- comparison_summary()
    use_ratio <- identical(input$region_metric, "loss_sales_pct")
    benchmark <- company_loss_benchmark()

    d$tooltip <- paste0(
      "Region: ", d$region,
      "<br>Orders: ", format_count(d$orders),
      "<br>Sales: ", format_amount(d$sales),
      "<br>Losses from loss-making orders: ", format_amount(d$loss_amount),
      "<br>Losses as % of sales: ",
      ifelse(is.finite(d$loss_sales_pct),
             sprintf("%.2f%%", d$loss_sales_pct), "Not available"),
      "<br>Losses per included order: ", format_amount(d$loss_per_order),
      "<br>Net profit: ", format_amount(d$net_profit),
      "<br>Net profit margin: ",
      ifelse(is.finite(d$profit_margin_pct),
             sprintf("%.2f%%", d$profit_margin_pct), "Not available"),
      "<br>Late orders: ", format_count(d$late_orders),
      "<br>Late delivery rate: ", sprintf("%.2f%%", d$late_rate_pct)
    )

    d$plot_value <- if (use_ratio) d$loss_sales_pct else d$loss_amount
    d <- d[is.finite(d$plot_value), , drop = FALSE]
    shiny::validate(shiny::need(
      nrow(d) > 0,
      "Losses as a percentage of sales require positive regional sales."
    ))

    # Rank labels by the active measure and keep the focus region visible
    labelled_regions <- unique(c(
      head(d$region[order(-d$plot_value)], 6), input$focus_region
    ))
    value_labels <- if (use_ratio) {
      sprintf("%.2f%%", d$plot_value)
    } else {
      format_count(d$plot_value)
    }
    d$label <- ifelse(
      d$region %in% labelled_regions,
      paste0(d$region, "\n", value_labels), ""
    )

    chart <- ggplot(d, aes(
      x = late_rate_pct, y = plot_value, text = tooltip, key = region
    ))

    # Use a ratio of company totals, including all regions under shared filters
    if (use_ratio && is.finite(benchmark)) {
      chart <- chart + geom_hline(
        yintercept = benchmark, linetype = "dashed",
        colour = "#C45D24", linewidth = 0.7
      )
    }

    chart <- chart +
      geom_point(aes(size = orders), colour = "#2878A5", alpha = 0.7) +
      geom_text(
        aes(label = label), vjust = -1.1, size = 3,
        colour = "#263238", lineheight = 1.05
      ) +
      scale_size_area(
        max_size = 20, name = "Number of orders",
        labels = scales::label_comma()
      ) +
      scale_x_continuous(
        labels = scales::label_number(suffix = "%"),
        expand = expansion(mult = c(0.20, 0.24))
      ) +
      labs(
        x = "Late delivery rate",
        y = if (use_ratio) "Order losses as % of sales" else
          "Losses from loss-making orders"
      ) + dashboard_theme()

    if (use_ratio) {
      # Position encodes the percentage; a focused range reveals small differences
      chart <- chart + scale_y_continuous(
        labels = scales::label_number(accuracy = 0.1, suffix = "%"),
        expand = expansion(mult = c(0.18, 0.35))
      )
      chart_title <- paste0(
        "Losses as % of sales | Bubble area represents order count",
        "<br>",
        if (is.finite(benchmark)) {
          paste0("Dashed line: company overall = ",
                 sprintf("%.2f%%", benchmark))
        } else {
          "Company reference unavailable: total sales are not positive"
        }
      )
    } else {
      chart <- chart + scale_y_continuous(
        limits = c(0, NA), labels = scales::label_comma(),
        expand = expansion(mult = c(0.05, 0.25))
      )
      chart_title <- "Loss amount | Bubble area represents order count"
    }

    widget <- make_interactive(
      chart, chart_title, source_id = "region_click"
    )
    plotly::event_register(widget, "plotly_click")
  })


  # Update the focus region when a bubble is clicked
  observeEvent(
    plotly::event_data(
      "plotly_click",
      source = "region_click",
      priority = "event"
    ),
    {
      clicked <- plotly::event_data(
        "plotly_click",
        source = "region_click",
        priority = "event"
      )
      
      if (!is.null(clicked$key) && length(clicked$key) > 0) {
        
        selected_region <- as.character(clicked$key[1])
        
        if (selected_region %in% region_choices) {
          
          # Update the focus region
          updateSelectInput(
            session,
            "focus_region",
            selected = selected_region
          )
          
          # Open the profit page
          updateTabsetPanel(
            session,
            "chart_page",
            selected = "profit"
          )
        }
      }
    },
    ignoreNULL = TRUE
  )
  
  
  # Chart 2: Regional profit waterfall
  output$profit_plot <- renderPlotly({
    
    d <- focus_orders()
    
    positive_profit <- sum(d$profit[d$profit > 0])
    negative_profit <- sum(d$profit[d$profit < 0])
    net_profit <- sum(d$profit)
    
    waterfall <- data.frame(
      position = 1:3,
      component = c("Profit", "Loss", "Net"),
      start = c(0, positive_profit, 0),
      end = c(positive_profit, net_profit, net_profit),
      value = c(positive_profit, negative_profit, net_profit)
    )
    
    waterfall$ymin <- pmin(waterfall$start, waterfall$end)
    waterfall$ymax <- pmax(waterfall$start, waterfall$end)
    
    waterfall$tooltip <- paste0(
      c(
        "Profit from profitable orders",
        "Losses from loss-making orders",
        "Net profit"
      ),
      ": ",
      format_amount(waterfall$value)
    )
    
    connector <- data.frame(
      x = c(1.32, 2.32),
      xend = c(1.68, 2.68),
      level = c(positive_profit, net_profit)
    )
    
    chart <- ggplot(
      waterfall,
      aes(text = tooltip)
    ) +
      geom_hline(
        yintercept = 0,
        colour = "#777777",
        linewidth = 0.4
      ) +
      geom_segment(
        data = connector,
        aes(
          x = x,
          xend = xend,
          y = level,
          yend = level
        ),
        inherit.aes = FALSE,
        colour = "#888888",
        linetype = "dashed"
      ) +
      geom_rect(
        aes(
          xmin = position - 0.32,
          xmax = position + 0.32,
          ymin = ymin,
          ymax = ymax,
          fill = component
        )
      ) +
      geom_text(
        aes(
          x = position,
          y = ymax,
          label = format_amount(value)
        ),
        vjust = -0.7,
        size = 3.8,
        fontface = "bold"
      ) +
      scale_fill_manual(
        values = c(
          Profit = "#2878A5",
          Loss = "#D97732",
          Net = "#34495E"
        ),
        guide = "none"
      ) +
      scale_x_continuous(
        breaks = 1:3,
        labels = c(
          "Profitable orders",
          "Loss-making orders",
          "Net profit"
        )
      ) +
      scale_y_continuous(
        labels = scales::label_comma(),
        expand = expansion(mult = c(0.10, 0.20))
      ) +
      labs(
        x = NULL,
        y = "Profit contribution"
      ) +
      dashboard_theme() +
      theme(panel.grid.major.x = element_blank())
    
    make_interactive(
      chart,
      paste(input$focus_region, "| Order-level calculation")
    )
  })
  
  
  # Chart 3: Losses from negative-profit items by category
  # Chart 3: Category losses and losses relative to sales
  output$category_plot <- renderPlotly({
    
    d <- focus_items()
    
    # Sum losses and sales across all included items
    categories <- aggregate(
      cbind(item_loss, item_sales) ~ category,
      data = d,
      FUN = sum
    )
    
    categories <- categories[categories$item_loss > 0, ]
    
    shiny::validate(
      shiny::need(
        nrow(categories) > 0,
        "No loss-making items under the current filters."
      )
    )
    
    # Calculate losses relative to total category sales
    categories$loss_sales_pct <- ifelse(
      categories$item_sales > 0,
      categories$item_loss / categories$item_sales * 100,
      NA_real_
    )
    
    total_item_losses <- sum(categories$item_loss)
    
    # Keep the same category selection in both views
    categories <- categories[
      order(-categories$item_loss, categories$category),
    ]
    
    displayed <- head(categories, input$top_categories)
    
    use_ratio <- identical(
      input$category_metric,
      "loss_sales_pct"
    )
    
    if (use_ratio) {
      displayed$plot_value <- displayed$loss_sales_pct
      axis_title <- "Losses as % of category sales"
    } else {
      displayed$plot_value <- displayed$item_loss
      axis_title <- "Losses from loss-making items"
    }
    
    shiny::validate(
      shiny::need(
        all(is.finite(displayed$plot_value)),
        "The percentage view requires positive sales for each selected category."
      )
    )
    
    # Sort the selected categories by the active measure
    displayed <- displayed[
      order(-displayed$plot_value, displayed$category),
    ]
    
    coverage <- sum(displayed$item_loss) /
      total_item_losses * 100
    
    displayed$tooltip <- paste0(
      "Category: ", displayed$category,
      "<br>Losses from loss-making items: ",
      format_amount(displayed$item_loss),
      "<br>Total category sales: ",
      format_amount(displayed$item_sales),
      "<br>Losses as % of sales: ",
      sprintf("%.2f%%", displayed$loss_sales_pct),
      "<br>Share of regional item-level losses: ",
      sprintf(
        "%.1f%%",
        displayed$item_loss / total_item_losses * 100
      )
    )
    
    if (use_ratio) {
      displayed$bar_label <- sprintf(
        "%.2f%%",
        displayed$plot_value
      )
      axis_labels <- scales::label_number(
        accuracy = 0.1,
        suffix = "%"
      )
    } else {
      displayed$bar_label <- format_count(displayed$plot_value)
      axis_labels <- scales::label_comma()
    }
    
    displayed$category <- factor(
      displayed$category,
      levels = rev(displayed$category)
    )
    
    chart <- ggplot(
      displayed,
      aes(
        x = plot_value,
        y = category,
        text = tooltip
      )
    ) +
      geom_col(
        fill = "#D97732",
        width = 0.65
      ) +
      geom_text(
        aes(label = bar_label),
        hjust = -0.1,
        size = 3.2
      ) +
      scale_x_continuous(
        labels = axis_labels,
        expand = expansion(mult = c(0, 0.25))
      ) +
      labs(
        x = axis_title,
        y = NULL
      ) +
      dashboard_theme() +
      theme(
        panel.grid.major.y = element_blank()
      )
    
    make_interactive(
      chart,
      paste0(
        input$focus_region,
        " | Top ", nrow(displayed),
        " categories by loss amount",
        "<br>",
        if (use_ratio) {
          "Losses as % of category sales"
        } else {
          paste0(
            round(coverage, 1),
            "% of regional item-level losses"
          )
        }
      )
    )
  })
  
  
  # Chart 4: Regional delivery heatmap
  output$shipping_plot <- renderPlotly({
    
    regions <- comparison_summary()
    d <- filtered_orders()
    
    d <- d[d$region %in% input$comparison_regions, ]
    
    d$order_count <- 1L
    d$late_count <- as.integer(d$is_late)
    
    shipping <- aggregate(
      cbind(order_count, late_count) ~ region + shipping_mode,
      data = d,
      FUN = sum
    )
    
    # Keep empty region-mode combinations visible
    grid <- expand.grid(
      region = input$comparison_regions,
      shipping_mode = input$shipping_modes,
      stringsAsFactors = FALSE
    )
    
    shipping <- merge(
      grid,
      shipping,
      by = c("region", "shipping_mode"),
      all.x = TRUE
    )
    
    no_orders <- is.na(shipping$order_count)
    
    shipping$order_count[no_orders] <- 0L
    shipping$late_count[no_orders] <- 0L
    
    shipping$late_rate_pct <- with(
      shipping,
      ifelse(
        order_count > 0,
        late_count / order_count * 100,
        NA_real_
      )
    )
    
    if (input$heatmap_metric == "late_rate") {
      
      shipping$fill_value <- shipping$late_rate_pct
      legend_title <- "Late rate"
      upper_limit <- 100
      legend_labels <- scales::label_number(suffix = "%")
      
      shipping$value_label <- sprintf(
        "%.1f%%",
        shipping$late_rate_pct
      )
      
    } else {
      
      shipping$fill_value <- ifelse(
        shipping$order_count > 0,
        shipping$late_count,
        NA_real_
      )
      
      legend_title <- "Late orders"
      upper_limit <- max(
        1,
        shipping$late_count,
        na.rm = TRUE
      )
      
      legend_labels <- scales::label_comma()
      
      shipping$value_label <- paste0(
        "Late: ",
        format_count(shipping$late_count)
      )
    }
    
    shipping$cell_label <- ifelse(
      shipping$order_count > 0,
      paste0(
        shipping$value_label,
        "\nOrders: ",
        format_count(shipping$order_count)
      ),
      "No orders"
    )
    
    shipping$tooltip <- ifelse(
      shipping$order_count > 0,
      paste0(
        "Region: ", shipping$region,
        "<br>Shipping mode: ", shipping$shipping_mode,
        "<br>Orders: ", format_count(shipping$order_count),
        "<br>Late orders: ", format_count(shipping$late_count),
        "<br>Late rate: ",
        round(shipping$late_rate_pct, 2), "%"
      ),
      paste0(
        "Region: ", shipping$region,
        "<br>Shipping mode: ", shipping$shipping_mode,
        "<br>No recorded orders under the current filters"
      )
    )
    
    region_order <- regions$region[
      order(-regions$loss_amount)
    ]
    
    # Place regions without matching orders at the bottom
    region_order <- c(
      region_order,
      setdiff(input$comparison_regions, region_order)
    )
    
    shipping$region <- factor(
      shipping$region,
      levels = rev(region_order)
    )
    
    shipping$shipping_mode <- factor(
      shipping$shipping_mode,
      levels = shipping_choices[
        shipping_choices %in% input$shipping_modes
      ]
    )
    
    shipping$text_colour <- ifelse(
      !is.na(shipping$fill_value) &
        shipping$fill_value >= upper_limit * 0.6,
      "white",
      "#263238"
    )
    
    # Use hover details when many regions are displayed
    show_cell_labels <- length(region_order) <= 10
    
    chart <- ggplot(
      shipping,
      aes(
        x = shipping_mode,
        y = region,
        text = tooltip
      )
    ) +
      geom_tile(
        aes(fill = fill_value),
        colour = "white",
        linewidth = 0.8
      ) +
      scale_fill_gradient(
        low = "#FFF5EB",
        high = "#A63603",
        limits = c(0, upper_limit),
        na.value = "#E5E7EB",
        name = legend_title,
        labels = legend_labels
      ) +
      labs(
        x = "Shipping mode",
        y = NULL
      ) +
      dashboard_theme() +
      theme(
        panel.grid = element_blank(),
        legend.position = "right",
        legend.justification = "bottom"
      )
    
    if (show_cell_labels) {
      chart <- chart +
        geom_text(
          aes(
            label = cell_label,
            colour = text_colour
          ),
          size = 3.1
        ) +
        scale_colour_identity()
    }
    
    chart_title <- if (show_cell_labels) {
      "Selected regions | Labels include total order counts"
    } else {
      "Selected regions | Hover over cells for rates and counts"
    }
    
    widget <- make_interactive(chart, chart_title)
    
    # Position the colour bar at the lower right
    for (i in seq_along(widget$x$data)) {
      if (!is.null(widget$x$data[[i]]$colorbar)) {
        widget$x$data[[i]]$colorbar <- utils::modifyList(
          widget$x$data[[i]]$colorbar,
          list(
            x = 1.02,
            y = 0,
            yanchor = "bottom",
            len = 0.5
          )
        )
      }
    }
    
    widget
  })
  
  
  # Chart 5: Monthly trend for the focus region
  output$trend_plot <- renderPlotly({
    
    d <- focus_orders()
    
    d$month <- as.Date(
      format(d$order_date, "%Y-%m-01")
    )
    
    d$order_count <- 1L
    d$late_count <- as.integer(d$is_late)
    
    monthly <- aggregate(
      cbind(order_count, late_count, loss_amount) ~ month,
      data = d,
      FUN = sum
    )
    
    first_month <- as.Date(
      format(input$date_range[1], "%Y-%m-01")
    )
    
    last_month <- as.Date(
      format(input$date_range[2], "%Y-%m-01")
    )
    
    grid <- data.frame(
      month = seq(first_month, last_month, by = "month")
    )
    
    monthly <- merge(
      grid,
      monthly,
      by = "month",
      all.x = TRUE,
      sort = TRUE
    )
    
    no_orders <- is.na(monthly$order_count)
    
    monthly$order_count[no_orders] <- 0L
    monthly$late_count[no_orders] <- 0L
    
    monthly$late_rate_pct <- with(
      monthly,
      ifelse(
        order_count > 0,
        late_count / order_count * 100,
        NA_real_
      )
    )
    
    if (input$trend_metric == "late_rate") {
      
      monthly$plot_value <- monthly$late_rate_pct
      y_title <- "Late delivery rate"
      line_colour <- "#A63603"
      
      y_scale <- scale_y_continuous(
        limits = c(0, 100),
        labels = scales::label_number(suffix = "%")
      )
      
    } else {
      
      monthly$plot_value <- monthly$loss_amount
      y_title <- "Losses from loss-making orders"
      line_colour <- "#D97732"
      
      y_scale <- scale_y_continuous(
        limits = c(0, NA),
        labels = scales::label_comma(),
        expand = expansion(mult = c(0.02, 0.12))
      )
    }
    
    monthly$tooltip <- paste0(
      "Order month: ", format(monthly$month, "%Y-%m"),
      "<br>Orders: ", format_count(monthly$order_count),
      "<br>Late orders: ", format_count(monthly$late_count),
      "<br>Late rate: ",
      round(monthly$late_rate_pct, 2), "%",
      "<br>Order-level losses: ",
      format_amount(monthly$loss_amount)
    )
    
    # Break the line across months with no recorded orders
    monthly$line_group <- cumsum(
      is.na(monthly$plot_value)
    )
    
    plotted <- monthly[
      !is.na(monthly$plot_value),
    ]
    
    # Only draw lines for groups containing two or more months
    group_sizes <- table(plotted$line_group)
    
    line_data <- plotted[
      as.integer(
        group_sizes[as.character(plotted$line_group)]
      ) >= 2,
    ]
    
    date_spacing <- if (nrow(monthly) <= 12) {
      "1 month"
    } else {
      "6 months"
    }
    
    chart <- ggplot(
      plotted,
      aes(
        x = month,
        y = plot_value,
        group = line_group,
        text = tooltip
      )
    ) +
      geom_line(
        data = line_data,
        colour = line_colour,
        linewidth = 0.8
      ) +
      geom_point(
        colour = line_colour,
        size = 2.5
      ) +
      scale_x_date(
        date_breaks = date_spacing,
        date_labels = "%Y-%m",
        limits = c(first_month, last_month)
      ) +
      y_scale +
      labs(
        x = "Order month",
        y = y_title
      ) +
      dashboard_theme()
    
    # Label the lowest rate, highest rate and busiest month
    # Label key months using English names and clear positions
    trend_annotations <- list()
    
    if (input$trend_metric == "late_rate" && nrow(plotted) > 0) {
      
      label_rows <- unique(c(
        which.min(plotted$late_rate_pct),
        which.max(plotted$late_rate_pct),
        which.max(plotted$order_count)
      ))
      
      label_data <- plotted[label_rows, ]
      
      date_span <- max(
        as.numeric(last_month - first_month),
        1
      )
      
      trend_annotations <- lapply(
        seq_len(nrow(label_data)),
        function(i) {
          
          point <- label_data[i, ]
          
          # Use English month names regardless of system language
          month_number <- as.integer(
            format(point$month, "%m")
          )
          
          month_label <- paste(
            month.abb[month_number],
            format(point$month, "%Y")
          )
          
          # Move labels left into open space
          label_x <- max(
            as.numeric(first_month) + date_span * 0.12,
            as.numeric(point$month) - date_span * 0.10
          )
          
          # Place labels away from the main line
          label_y <- if (point$plot_value >= 80) {
            88
          } else if (point$plot_value <= 20) {
            20
          } else {
            85
          }
          
          list(
            x = as.numeric(point$month),
            y = point$plot_value,
            xref = "x",
            yref = "y",
            
            text = paste0(
              month_label,
              "<br>",
              sprintf("%.1f%%", point$late_rate_pct),
              " late",
              "<br>",
              format_count(point$late_count),
              " late / ",
              format_count(point$order_count),
              " orders"
            ),
            
            # Position the label using chart coordinates
            ax = label_x,
            ay = label_y,
            axref = "x",
            ayref = "y",
            
            showarrow = TRUE,
            arrowhead = 0,
            arrowwidth = 1,
            arrowcolor = "#777777",
            
            bgcolor = "rgba(255,255,255,0.95)",
            bordercolor = "#DDDDDD",
            borderwidth = 1,
            borderpad = 4,
            
            font = list(
              size = 11,
              color = "#263238"
            )
          )
        }
      )
    }
    
    widget <- make_interactive(
      chart,
      paste0(
        input$focus_region,
        " | ", y_title,
        "<br>Boundary months include only selected dates; ",
        "hover to check order counts."
      )
    )
    
    plotly::layout(
      widget,
      annotations = c(
        widget$x$layout$annotations,
        trend_annotations
      ),
      margin = list(t = 85, b = 85)
    )
  })
  
}


# 11. Launch the dashboard ------------------------------------

shinyApp(
  ui = ui,
  server = server
)