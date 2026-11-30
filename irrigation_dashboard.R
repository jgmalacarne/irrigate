# ==============================================================================
# Wild Blueberry Irrigation Cost Analysis - Shiny Dashboard
# ==============================================================================

# Load packages
library(bslib)              # Modern dashboard styling
library(dplyr)              # Data manipulation
library(ggplot2)            # Payback plot
library(readxl)             # Read Excel files
library(rmarkdown)          # Generate downloadable reports
library(shiny)              # Core Shiny framework
library(shinyalert)         # Nice popup alerts
library(shinyBS)            # Extra Bootstrap components
library(shinydashboard)     # Dashboard layout
library(shinydashboardPlus) # Extra dashboard features
library(shinyjs)            # JavaScript utilities
library(shinyWidgets)       # Nice buttons and inputs
library(shinyvalidate)      # Input validation
library(stringr)            # String handling
library(tidyverse)          # General data wrangling


# Define constants and Data Path
prefill <- c("Prefilled", "Blank")                    # Option for pre-filled vs blank inputs
methods <- c("Large Gun - Handline Moveable",         # All available irrigation methods
             "Reels Gun - Moveable",
             "Reels Gun - Moveable_Layflat",
             "Small Sprinkler - Moveable",
             "Small Sprinkler - Moveable_Layflat",
             "Small Gun - Permanent Set")
scales  <- c("25 acres", "50 acres", "100 acres")     # Farm size options
tabID   <- c("start_here", "method_details", "cost_input", 
             "operating_cost", "cost_summary", "benefit") # Tab names used for navigation
base_path <- "G:/My Drive/Research-Synced/Projects/Blueberries/Schattman - BNRE/Irrigation Dashboard"  # Folder where Excel files are stored

# Method descriptions
method_descriptions <- list(
  "Large Gun - Handline Moveable" = "The handline moveable large gun system includes solid set moveable piping with large irrigation guns (350 GPM).",
  "Reels Gun - Moveable" = "The moveable reel gun system uses reels (from manufacturers such as Kifco or Bauer) that are moved along an aluminum mainline and rolled out to cover a full lateral section.",
  "Reels Gun - Moveable_Layflat" = "The moveable reel gun system with layflat hose uses reels (from manufacturers such as Kifco or Bauer) that are moved along a layflat hose mainline and rolled out to cover a full lateral section.",
  "Small Sprinkler - Moveable" = "The moveable small sprinkler system uses an aluminum mainline and laterals laid on top of the ground to allow the attachment of small sprinklers (7 gpm).",
  "Small Sprinkler - Moveable_Layflat" = "The moveable small sprinkler system with layflat hose uses layflat hose for the mainline and flexnet hose (pre-punctured layflat) for the laterals. Sprinklers (5 gpm) are made of a plastic material and require a small rod to support the sprinkler head.",
  "Small Gun - Permanent Set" = "The system uses buried PVC mainline and polyethylene laterals. We consider three scales for the system – 25 acres, 50 acres, and 100 acres – assuming rectangular-shaped fields with limited slope. The system covers all acreage, which can be fully irrigated in one event. Small sprinklers (4.5 GPM) are used in a 50’ x 60’ grid."
)

# Image filenames and meaningful alternative text for screen readers.
method_image_files <- c(
  "Large Gun - Handline Moveable" = "large_gun_handline1.jpg",
  "Reels Gun - Moveable" = "reels_gun_moveable1.jpg",
  "Reels Gun - Moveable_Layflat" = "reels_gun_layflat1.jpg",
  "Small Sprinkler - Moveable" = "small_sprinkler_moveable1.jpg",
  "Small Sprinkler - Moveable_Layflat" = "small_sprinkler_layflat1.jpg",
  "Small Gun - Permanent Set" = "small_gun_permanent1.jpg"
)
method_image_alt <- c(
  "Large Gun - Handline Moveable" = "Large irrigation gun watering a wild blueberry field using a moveable handline system.",
  "Reels Gun - Moveable" = "Reel-mounted irrigation gun watering a wild blueberry field.",
  "Reels Gun - Moveable_Layflat" = "Reel irrigation gun connected to a layflat hose in a blueberry field.",
  "Small Sprinkler - Moveable" = "Moveable small sprinklers irrigating a wild blueberry field.",
  "Small Sprinkler - Moveable_Layflat" = "Small sprinklers supplied by layflat hose irrigating blueberries.",
  "Small Gun - Permanent Set" = "Permanent-set small irrigation guns watering a wild blueberry field."
)

# Report template and optional images live beside app.R.
app_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
report_template <- file.path(app_dir, "report.Rmd")
resolve_report_asset <- function(filename) {
  candidates <- c(file.path(app_dir, "www", filename), file.path(app_dir, filename))
  found <- candidates[file.exists(candidates)]
  if (length(found)) normalizePath(found[[1]], winslash = "/") else NULL
}

# ==============================================================================
# USER INTERFACE (UI)
# ==============================================================================

# Create sidebar
sidebar <- dashboardSidebar(
  collapsed = FALSE,
  minified = FALSE,
  sidebarMenu(
    id = "tabs",
    menuItem("Start Here", tabName = "start_here"),
    menuItem("Method Details", tabName = "method_details"),
    menuItem("Installation & Ownership Costs", tabName = "cost_input"),
    menuItem("Operating Cost", tabName = "operating_cost"),
    menuItem("Cost Summary & Breakeven", tabName = "cost_summary"),
    menuItem("Net Returns & Payback", tabName = "benefit")
  )
)

# Create header
header <- dashboardHeader(
  title = "Wild Blueberry Irrigation Cost Analysis",
  leftUi = tagList(
    dropdownButton(
      label = "Help",
      icon = icon("question-circle"),
      status = "primary",
      circle = TRUE,
      size = "sm",
      tooltip = TRUE,
      width = "50%",
      helpText(
        textOutput("help")
      )
    )
  )
)

# Create body
body <- dashboardBody(
  includeCSS("www/text.css"),
  tags$style(HTML("
    .irrigation-image, .responsive-image {
      display: block; width: 100%; max-width: 100%; height: auto;
      border-radius: 8px;
    }
    .irrigation-image-container, .banner-container {
      width: 100%; max-width: 100%; overflow: hidden; border-radius: 8px;
    }
    .banner-image {
      display: block; width: 100%; max-width: 100%; height: auto;
      border-radius: 8px;
    }
    .cost-summary, .ownership-summary {
      padding: 12px; background-color: #f5f7fa; border-radius: 6px;
      margin-bottom: 15px; text-align: right;
    }
    .ownership-summary #annual_table table {
      width: auto; margin-left: auto;
    }
    #annual_table tbody tr:last-child td {
      border-top: 2px solid #333;
    }
    #annual_table tbody tr:last-child td:nth-child(2) {
      font-size: 1.4em;
      font-weight: bold;
    }
    #annual_table tbody tr:last-child td:last-child {
      font-size: 1.4em;
      font-weight: bold;
    }
    #strategy_table tbody tr:last-child td {
      font-weight: bold;
    }
    #cost_summary_scenarios tbody tr:last-child td {
      font-weight: bold;
    }
    #benefit_table tbody tr:last-child td {
      border-top: 2px solid #333;
      border-bottom: 2px solid #333;
      font-weight: bold;
    }
    .cost-summary-section {
      margin-bottom: 32px;
    }
    .heading-label {
      background-color: #e6f3ff;
      padding: 6px 12px;
      border-radius: 6px;
      margin-bottom: 12px;
    }
    .heading-label > h1, .heading-label > h2, .heading-label > h3,
    .heading-label > h4, .heading-label > h5, .heading-label > h6 {
      color: #003262;
      margin: 0;
    }
    .cost-summary-section > .heading-label {
      margin-bottom: 16px;
    }
    #shiny-tab-benefit .box-body > .row {
      margin-bottom: 28px;
    }
    .roi-table-section {
      margin-bottom: 36px;
    }
    .roi-table-section > .heading-label {
      margin-bottom: 18px;
      text-align: center;
    }
    .roi-table-content {
      width: 100%;
      max-width: 900px;
      min-width: 620px;
      margin: 0 auto;
    }
    .roi-gain-heading {
      width: 100%;
      text-align: center;
      font-size: 14px;
      font-weight: bold;
      margin-bottom: 8px;
    }
    .roi-table-content table {
      width: 100%;
      table-layout: fixed;
    }
    .roi-table-content table thead th {
      font-size: 14px;
    }
    .roi-table-content table thead th:nth-child(4),
    .roi-table-content table tbody td:nth-child(4),
    .roi-table-content table tbody tr:nth-child(5) td {
      background-color: #eeeeee;
    }
    #strategy_inputs .strategy-scenario,
    #strategy_inputs .strategy-event-input label {
      font-size: 14px;
    }
    @media (max-width: 768px) {
      .irrigation-image-container, .banner-container { border-radius: 4px; }
    }
  ")),
  tabItems(
    # Start here tab
    tabItem(
      tabName = "start_here",
      fluidRow(
        box(
          title = "Start Here",
          width = 12,
          status = "primary",
          fluidRow(
            align = "center",
            column(
              width = 12,
              div(
                class = "banner-container",
                tags$img(
                  src = "header_image3.jpg",
                  class = "banner-image",
                  alt = "Wild blueberry irrigation dashboard header image"
                )
              )
            )
          ),
          headerPanel(""),
          htmlOutput("welcome"),
          htmlOutput("directions"),
          headerPanel(""),
          fluidRow(
            align = "center",
            selectInput("prefillType", "Would you like prices and quantities to be prefilled?", prefill, width = "30%"),
            headerPanel("")
          ),
          headerPanel(""),
          fluidRow(
            align = "center",
            selectInput("methodType", "Select irrigation method:", methods, width = "30%"),
            headerPanel("")
          ),
          headerPanel(""),
          fluidRow(
            align = "center",
            selectInput("scaleType", "Select scale:", scales, width = "30%"),
            headerPanel("")
          ),
          headerPanel(""),
          column(
            width = 12,
            fluidRow(
              align = "center",
              actionBttn("begin", "Begin", block = TRUE),
              headerPanel("")
            ),
            fluidRow(
              align = "center",
              tags$img(src = "banner1.png", class = "responsive-image", alt = "Wild blueberry irrigation dashboard banner")
            )
          )
        )
      )
    ),
    # Method details tab
    tabItem(
      tabName = "method_details",
      fluidRow(
        box(
          title = "Method Details",
          width = 12,
          status = "primary",
          fluidRow(
            align = "center",
            column(
              width = 12,
              uiOutput("method_image_responsive")
            )
          ),
          headerPanel(""),
          htmlOutput("method_description"),
          headerPanel(""),
          htmlOutput("method_items"),
          headerPanel(""),
          fluidRow(
            column(
              width = 6,
              align = "center",
              actionBttn("prev_md", "Previous Page")
            ),
            column(
              width = 6,
              align = "center",
              actionBttn("next_md", "Next Page")
            )
          )
        )
      )
    ),
    
    # Cost input tab
    tabItem(
      tabName = "cost_input",
      fluidRow(
        box(
          title = "Installation & Ownership Costs",
          status = "primary",
          width = 12,
          htmlOutput("cost_directions"),
          # headerPanel(""),
          # tableOutput("cost_table"),
          headerPanel(""),
          headerPanel(""),
          uiOutput("cost_input"),
          htmlOutput("costshare_note"),
          uiOutput("cost_share_controls"),
          uiOutput("cost_share_summary"),
          headerPanel(""),
          headerPanel(""),
          htmlOutput("annual_notes"),
          headerPanel(""),
          uiOutput("annual_input"),
          headerPanel(""),
          div(class = "ownership-summary", tableOutput("annual_table")),
          headerPanel(""),
          fluidRow(
            column(
              width = 6,
              align = "center",
              actionBttn("prev_ci", "Previous Page")
            ),
            column(
              width = 6,
              align = "center",
              actionBttn("next_ci", "Next Page")
            )
          )
        )
      )
    ),
    
    # Operating cost tab
    tabItem(
      tabName = "operating_cost",
      fluidRow(
        box(
          title = "Operating Cost & Irrigation Strategy",
          status = "primary",
          width = 12,
          #htmlOutput("op_directions"),
          headerPanel(""),
          uiOutput("op_input"),
          headerPanel(""),
          uiOutput("strategy_inputs"),
          headerPanel(""),
          
          # Calculated Operating Costs with small inline ?
          div(class = "heading-label", h3("Calculated Operating Costs")),
          tableOutput("op_table"),
          headerPanel(""),
          
          # Irrigation strategy cost breakdown by weather scenario
          div(class = "heading-label", h3("Irrigation Strategy Costs")),
          tableOutput("strategy_table"),
          headerPanel(""),
          fluidRow(
            column(
              width = 6,
              align = "center",
              actionBttn("prev_oc", "Previous Page")
            ),
            column(
              width = 6,
              align = "center",
              actionBttn("next_oc", "Next Page")
            )
          ),
          headerPanel("")
        )
      )
    ),
    
    # Cost summary tab
    tabItem(
      tabName = "cost_summary",
      fluidRow(
        box(
          title = "Cost Summary & Breakeven Yields",
          status = "primary",
          width = 12,
          div(
            class = "cost-summary-section",
            style = "padding: 15px; background-color: #e6f3ff; border-radius: 8px;",
            p("The tables below summarize the cost of installation, ownership, and operation of your irrigation system in each weather scenario.",
              style = "color: #555;")
          ),
          div(class = "cost-summary-section",
              div(class = "heading-label", h3("Installation and Ownership")),
              tableOutput("cost_summary_totals")),
          div(class = "cost-summary-section",
              div(class = "heading-label", h3("Annual Costs by Weather Scenario")),
              tableOutput("cost_summary_scenarios")),
          div(
            class = "cost-summary-section",
            style = "background-color: #e6f3ff; padding: 15px; border-radius: 8px;",
            div(class = "heading-label", h3("Breakeven Yield Gain")),
            p("In order to be a worthwhile investment, the gains from irrigation need to outweigh the costs summarized above. As the cost of irrigating is different in different types of years, the additional yield (over the unirrigated expectation) required to cover total annual cost is different in each weather scenario, as well. In each scenario, the breakeven yield gain is calculated as:",
              style = "color: #555;"),
            withMathJax(
              tags$div(
                "$$\\text{Breakeven Yield Gain} = \\frac{\\text{Total Annual Cost}}{0.5 \\times \\text{Scale Acreage} \\times \\text{Price}}$$",
                style = "color: #555; text-align: center;"
              )
            )),
          div(
            class = "cost-summary-section",
            style = "background-color: #e6f3ff; padding: 15px; border-radius: 8px;",
            div(class = "heading-label", h3("Price Scenarios")),
            p("Start by choosing three prices at which you would like to see breakeven yields calculated.",
              style = "color: #555;")
          ),
          div(
            class = "cost-summary-section",
            fluidRow(
              column(4,
                     numericInput("be_price1", label = "Price 1 ($/lb)", value = 0.50, step = 0.01, min = 0, width = "100%")
              ),
              column(4,
                     numericInput("be_price2", label = "Price 2 ($/lb)", value = 0.60, step = 0.01, min = 0, width = "100%")
              ),
              column(4,
                     numericInput("be_price3", label = "Price 3 ($/lb)", value = 0.70, step = 0.01, min = 0, width = "100%")
              )
            )
          ),
          div(
            class = "cost-summary-section",
            style = "background-color: #e6f3ff; padding: 15px; border-radius: 8px;",
            div(class = "heading-label", h3("Weather Scenarios (Years Out of Ten)")),
            p("The average gain over unirrigated yields needed to cover your costs depends on how often you experience dry, non-dry, and wet years.",
              style = "color: #555;"),
            p("Enter how many years out of ten you expect each type of year. The counts should add to ten.",
              style = "color: #555;")
          ),
          div(
            class = "cost-summary-section",
            fluidRow(
              column(4,
                     numericInput("years_dry", "Dry Years Out of Ten",
                                  value = 3, min = 0, max = 10, step = 1,
                                  width = "100%")
              ),
              column(4,
                     numericInput("years_non_dry", "Non-Dry Years Out of Ten",
                                  value = 4, min = 0, max = 10, step = 1,
                                  width = "100%")
              ),
              column(4,
                     numericInput("years_wet", "Wet Years Out of Ten",
                                  value = 3, min = 0, max = 10, step = 1,
                                  width = "100%")
              )
            ),
            div(style = "color: #a94442;", textOutput("year_count_status"))
          ),
          div(
            class = "cost-summary-section",
            div(
              style = "padding: 4px; text-align: center;
                       font-weight: bold; font-size: 1.25em; margin-bottom: 16px; border-radius: 6px;",
              " "
            ),
            div(class = "cost-summary-section",
                style = "background-color: #e6f3ff; padding: 15px; border-radius: 8px;",
                p("The table below shows the additional yield (over the unirrigated expectation) required to cover total annual cost in each weather scenario at the prices selected above. The last row of the table uses the relative frequency of dry, non-dry, and wet years that you entered to calculate an average breakeven yield gain at each price point.")
            ),
            tableOutput("benefit_table")
          ),
          fluidRow(
            column(width = 6, align = "center",
                   actionBttn("prev_cs", "Previous Page")),
            column(width = 6, align = "center",
                   actionBttn("next_cs", "Next Page"))
          )
        )
      )
    ),
    
    # Net returns tab including interactive ROI sensitivity analysis
    tabItem(
      tabName = "benefit",
      fluidRow(
        box(
          title = "Net Returns & Payback Period",
          status = "primary",
          width = 12,
          headerPanel(""),
          # Net returns sensitivity analysis
          div(
            style = "background-color: #e6f3ff; padding: 15px; border-radius: 8px; margin-bottom: 28px;",
            p("Explore net returns from irrigation under different prices, yield gains, and weather scenarios. Weighted Average uses the year counts below to combine the three weather scenarios.",
              style = "color: #555;")
          ),
          div(class = "heading-label", h3("Yield Without Irrigation (lbs/acre)"),
              p("Enter the yield (in lbs/acre) expected without irrigation for each type of year.")),
          div(
            style = "background-color: #f9f9f9; padding: 15px; border-radius: 8px; margin-bottom: 28px;",
            fluidRow(
              column(4, numericInput("yield_no_irr_dry", "Dry Year", value = 2300,
                                     step = 50, min = 0, width = "100%")),
              column(4, numericInput("yield_no_irr_normal", "Non-dry Year", value = 4500,
                                     step = 50, min = 0, width = "100%")),
              column(4, numericInput("yield_no_irr_wet", "Wet Year", value = 4300,
                                     step = 50, min = 0, width = "100%"))
            )
          ),
          div(class = "heading-label", h3("Weather Scenarios (Years Out of Ten)"),
              p("The year counts you entered on the previous page have been copied over here. You can them here if you'd like to see how the analysis below changes as weather expectations change.")),
          div(
            style = "background-color: #f9f9f9; padding: 15px; border-radius: 8px; margin-bottom: 28px;",
            fluidRow(
              column(4, numericInput("roi_years_dry", "Dry Years Out of Ten", value = 3,
                                     step = 1, min = 0, max = 10, width = "100%")),
              column(4, numericInput("roi_years_non_dry", "Non-Dry Years Out of Ten", value = 4,
                                     step = 1, min = 0, max = 10, width = "100%")),
              column(4, numericInput("roi_years_wet", "Wet Years Out of Ten", value = 3,
                                     step = 1, min = 0, max = 10, width = "100%"))
            ),
            div(style = "color: #a94442;", textOutput("roi_year_count_status"))
          ),
          
          div(
            style = "background-color: #e6f3ff; padding: 15px; border-radius: 8px; margin-bottom: 28px;",
            div(class = "heading-label", h3("Anticipated Yield Gain (%)")),
            p("Use the fields below to enter the percentage gain in yield that you expect from irrigating in each type of year (over unirrigated yields. When you are done, enter an average expected price to serve as a reference point for the tables below.", 
              style = "color: #555;")
          ),
          
          div(
            style = "background-color: #f9f9f9; padding: 15px; border-radius: 8px; margin-bottom: 28px;",
            fluidRow(
              column(4, numericInput("yield_gain_dry", "Dry Year", value = 0.50,
                                     step = 0.01, min = 0, width = "100%")),
              column(4, numericInput("yield_gain_normal", "Non-dry Year", value = 0.10,
                                     step = 0.01, min = 0, width = "100%")),
              column(4, numericInput("yield_gain_wet", "Wet Year", value = 0.00,
                                     step = 0.01, min = 0, width = "100%"))
            )
          ),
          div(class = "heading-label", h3("Average Expected Price ($/lb)"),
              p("While price varies from year to year and, perhpas, you might sell part of your harvest at different prices, please choose a single average expected price to act as the mid-point for the analysis below.")),
          div(
            style = "background-color: #f9f9f9; padding: 15px; border-radius: 8px; margin-bottom: 28px;",
            fluidRow(
              column(4, numericInput("avg_price", "Average Price ($/lb)", value = 0.70,
                                     step = 0.01, min = 0, width = "100%"))
            )
          ),
          # Scenario Selection
          fluidRow(
            column(
              width = 12,
              align = "center",
              radioButtons(
                "roi_scenario",
                "Select Analysis Scenario:",
                choices = c("Dry Year" = "Dry Year", "Non-dry Year" = "Normal Year",
                            "Wet Year" = "Wet Year", "Weighted Average" = "Weighted Average"),
                selected = "Dry Year",
                inline = TRUE
              )
            )
          ),
          
          # Review Cost and Chosen Parameters
          fluidRow(
            column(
              width = 12,
              align = "left",
              div(
                style = "background-color: #e6f3ff; padding: 12px; border-radius: 6px; margin: 15px 0;",
                div(class = "heading-label", h3("Scenario Summary")),
                uiOutput("roi_inherited_costs"),
                htmlOutput("expected_gain_help")
              )
            )
          ),
          
          # Net Return over Operating Costs Explanation
          fluidRow(
            column(
              width = 12,
              align = "left",
              div(
                style = "background-color: #e6f3ff; padding: 12px; border-radius: 6px; margin: 15px 0;",
                div(class = "heading-label", h3("Net Return above Operating Costs")),
                p("The table below shows the net return above operating costs (operation and set-up/take-down). Net return above operating cost is calculated as:" ),
                withMathJax(
                  tags$div(
                    "$$\\text{Return} = \\text{Base Yield} \\times \\text{Bearing Acres} \\times \\text{Price} \\times \\text{Yield Gain} - \\text{Operating Cost}$$",
                    style = "color: #555; text-align: center;"
                  )
                ),
                p("The table calculates net return above operating cost for a variety of output prices and yield gains, anchored by the inputs you chose above. The table updates when you change the inputs.")
                
              )
            )
          ),
          
          
          # Net Return over Operating Cost table
          div(
            class = "roi-table-section",
            div(class = "heading-label", h4("Net Return above Operating Cost")),
            div(
              style = "overflow-x: auto;",
              div(
                class = "roi-table-content",
                div(class = "roi-gain-heading", "Gain over Unirrigated Yields (lbs/acre)"),
                tableOutput("roi_sensitivity_table")
              )
            )
          ),
          
          
          
          
          # Net Return over Total Annual Cost Explanation
          fluidRow(
            column(
              width = 12,
              align = "left",
              div(
                style = "background-color: #e6f3ff; padding: 12px; border-radius: 6px; margin: 15px 0;",
                div(class = "heading-label", h3("Net Return over Total Annual Cost")),
                p("The table below shows the net return above total annual cost (operation and set-up/take-down). Net return above total annual cost is calculated as:" ),
                withMathJax(
                  tags$div(
                    "$$\\text{Return} = \\text{Base Yield} \\times \\text{Bearing Acres} \\times \\text{Price} \\times \\text{Yield Gain} - \\text{Operating Cost} - \\text{Annual Ownership Cost}$$",
                    style = "color: #555; text-align: center;"
                  )
                ),
                p("The table calculates net return above total annual cost for a variety of output prices and yield gains, anchored by the inputs you chose above. The table updates when you change the inputs.")
                
              )
            )
          ),
          
          
          # Net Return over Total Annual Cost table
          div(
            class = "roi-table-section",
            div(class = "heading-label", h4("Net Return above Total Annual Cost")),
            div(
              style = "overflow-x: auto;",
              div(
                class = "roi-table-content",
                div(class = "roi-gain-heading", "Gain over Unirrigated Yields (lbs/acre)"),
                tableOutput("roi_sensitivity_table_net_annual")
              )
            )
          ),
          
          # Payback Period Intro
          fluidRow(
            column(
              width = 12,
              align = "left",
              div(
                style = "background-color: #e6f3ff; padding: 12px; border-radius: 6px; margin: 15px 0;",
                div(class = "heading-label", h3("Payback Period")),
                p("The table and figure below show the estimated length of time required to recover the installation cost of your irrigation system.  For this exercise, we assume that the full installation cost was paid up front and we see how long it takes us \"to get back to zero\".  To do so, we use the following equation, where t=1 is the first time period and t=50 is the final time period."),
                uiOutput("payback_equation"),
                p("In practice, the return is different each year, depending on the weather scenario, yield realized, and output price.  For the purpose of this exercise, we assume that the retun in each year is given by the \"Weighted Average\" scenario above, using the expected yield gains and weather scenario probabilities you defined.  We also assume the price to be the average price you selected above.  The return each year is thus: "),
                withMathJax(
                  tags$div(
                    "$$\\overline{\\text{Return}} = \\text{Price} \\times \\overline{\\text{Yield Gain}} \\times \\text{Bearing Acres} - \\overline{\\text{Operating Cost}} $$",
                    style = "color: #555; text-align: center;"
                  )
                ),
                uiOutput("roi_weighted_return"),
                p("Payback period is defined as the first year where ROI is positive. We show two payback periods. The first discounts future returns by the interest rate (which you can update below). The second does not.")
              ),
              numericInput("payback_interest_rate", "Payback Interest Rate",
                           value = 0.02, step = 0.01, min = 0, width = "250px"),
              helpText("Enter 0.05 for a 5% interest rate."),
              plotOutput("payback_plot", height = "460px"),
              div(class = "heading-label", h4("First Year with Positive Return")),
              tableOutput("payback_year_table")
            )
          ),
          
          # Payback Period Figure and Explanation
          
          
          
          
          
          
          
          headerPanel(""),
          fluidRow(
            column(
              width = 6,
              align = "center",
              actionBttn("prev_b", "Previous Page")
            ),
            column(
              width = 6,
              align = "center",
              actionBttn("next_b", "Next Page")
            )
          ),
          headerPanel(""),
          fluidRow(
            column(
              width = 12,
              align = "center",
              downloadBttn("report", "Download Report", style = "bordered")
            )
          )
        )
      )
    )
  )
)

# ==============================================================================
# SERVER LOGIC
# ==============================================================================

server <- function(input, output, session) {
  
  # Copy the Cost Summary year counts when Net Returns is first opened.
  roi_years_initialized <- reactiveVal(FALSE)
  observe({
    req(identical(input$tabs, "benefit"), !roi_years_initialized())
    req(!is.null(input$years_dry),
        !is.null(input$years_non_dry),
        !is.null(input$years_wet))
    
    updateNumericInput(session, "roi_years_dry", value = input$years_dry)
    updateNumericInput(session, "roi_years_non_dry", value = input$years_non_dry)
    updateNumericInput(session, "roi_years_wet", value = input$years_wet)
    roi_years_initialized(TRUE)
  })
  
  # Copy the installation rate once; subsequent payback edits stay independent.
  payback_rate_initialized <- reactiveVal(FALSE)
  observe({
    req(identical(input$tabs, "benefit"), !payback_rate_initialized())
    rate <- input$interest_rate
    req(length(rate) == 1L, is.finite(rate))
    updateNumericInput(session, "payback_interest_rate", value = rate)
    payback_rate_initialized(TRUE)
  })
  
  output$payback_equation <- renderUI({
    rate <- input$payback_interest_rate
    req(length(rate) == 1L, is.finite(rate), rate >= 0)
    rate_text <- format(rate, scientific = FALSE, trim = TRUE)
    withMathJax(
      tags$div(
        paste0("$$ROI_t = -(\\text{Initial Investment}) + \\sum_{t=1}^{50} ",
               "\\left(\\frac{1}{1+", rate_text,
               "}\\right)^{t-1} \\text{Return}_t$$"),
        style = "color: #555; text-align: center;"
      )
    )
  })
  
  # Increment on each change of method, acreage, or prefill setting.
  # IDs from earlier selections can never supply stale input values.
  input_generation <- reactiveVal(0L)
  observeEvent(list(input$methodType, input$scaleType, input$prefillType), {
    input_generation(isolate(input_generation()) + 1L)
  }, priority = 1000)
  
  field_id <- function(prefix, row = NULL) {
    base <- if (is.null(row)) prefix else paste0(prefix, row)
    paste0(base, "_selection_", input_generation())
  }
  
  field_value <- function(prefix, row = NULL) {
    input[[field_id(prefix, row)]]
  }
  
  scenario_key <- function(labels) {
    normalized <- gsub("[^[:alnum:]]", "", tolower(trimws(as.character(labels))))
    ifelse(grepl("weightedaverage", normalized), "weighted",
           ifelse(grepl("wet", normalized), "wet",
                  ifelse(grepl("normal|nondry|average", normalized), "normal",
                         ifelse(grepl("dry", normalized), "dry", NA_character_))))
  }
  
  # Input validation
  iv <- InputValidator$new()
  iv$add_rule("numeric_inputs", function(value) {
    if (is.na(value) || value == "" || is.null(value)) {
      "Please enter a valid number"
    }
  })
  iv$enable()
  
  # Navigation handlers
  handle_next <- function() {
    current_tab <- input$tabs
    current_index <- which(tabID == current_tab)
    next_index <- current_index + 1
    
    if (next_index > length(tabID)) {
      next_index = 1
    }
    
    next_tab <- tabID[next_index]
    updateTabItems(session, "tabs", next_tab)
  }
  
  handle_prev <- function() {
    current_tab <- input$tabs
    current_index <- which(tabID == current_tab)
    prev_index <- current_index - 1
    
    if (prev_index < 1) {
      prev_index <- length(tabID)
    }
    
    prev_tab <- tabID[prev_index]
    updateTabItems(session, "tabs", prev_tab)
  }
  
  # Button behaviors
  observeEvent(input$begin, {
    updateTabItems(session, "tabs", "method_details")
  })
  
  observeEvent(input$next_md, { handle_next() })
  observeEvent(input$next_ci, { handle_next() })
  observeEvent(input$next_oc, { handle_next() })
  observeEvent(input$next_cs, { handle_next() })
  observeEvent(input$next_b, { handle_next() })
  
  observeEvent(input$prev_md, { handle_prev() })
  observeEvent(input$prev_ci, { handle_prev() })
  observeEvent(input$prev_oc, { handle_prev() })
  observeEvent(input$prev_cs, { handle_prev() })
  observeEvent(input$prev_b, { handle_prev() })
  
  # Read Excel cost data ------------------------------------------------------
  read_excel_data <- function(file_path) {
    if (!file.exists(file_path)) {
      showModal(modalDialog(
        title = "Error",
        paste("Excel file not found at:", file_path),
        easyClose = TRUE,
        footer = NULL
      ))
      return(NULL)
    }
    
    data <- tryCatch(
      read_excel(file_path),
      error = function(e) {
        showModal(modalDialog(
          title = "Error",
          paste("Error reading the Excel file:", e$message),
          easyClose = TRUE,
          footer = NULL
        ))
        return(NULL)
      }
    )
    
    if (!is.null(data)) {
      data <- data %>%
        rename_with(~ trimws(.), everything()) %>%           
        rename_with(~ gsub("\\s+", " ", .), everything())
      required_cols <- c("Item", "Quantity", "Unit", "Price")
      if (!all(required_cols %in% colnames(data))) {
        showModal(modalDialog(
          title = "Error",
          paste("Excel file missing required columns:", paste(required_cols[!required_cols %in% colnames(data)], collapse = ", ")),
          easyClose = TRUE,
          footer = NULL
        ))
        return(NULL)
      }
      
      # Rename and clean columns
      rename_map <- c(                       
        Total           = "Total ($)",
        Salvage_Coeff   = "Salvage Coefficient (%)",
        Salvage_Value   = "Salvage Value ($)",
        Useful_Life     = "Useful Life (Years)",
        Dep_Int         = "Depreciation and Interest ($)",
        Tax_Rate        = "Tax and Insurance (rate/$)",
        Tax_Charge      = "Tax and insurance Charge ($)",
        Annual_Own      = "Annual Ownership Cost($)"
      )
      if ("Tax and insurance Charge ($) " %in% colnames(data)) {
        rename_map["Tax_Charge"] <- "Tax and insurance Charge ($) "
      }
      existing_map <- rename_map[rename_map %in% colnames(data)]
      
      if (length(existing_map) > 0) {
        data <- data %>% rename(!!!existing_map)
      }
      
      if (!"Salvage_Coeff" %in% names(data)) data$Salvage_Coeff <- 0.15
      if (!"Useful_Life"    %in% names(data)) data$Useful_Life    <- 15
      if (!"Tax_Rate"       %in% names(data)) data$Tax_Rate       <- 0.007
      
      data <- data %>%
        mutate(
          across(where(is.numeric), ~ ifelse(is.na(.), 0, .))
        )
    }
    return(data)
  }
  
  # ROI Sensitivity Analysis --------------------------------------------------
  
  roi_year_weights <- reactive({
    counts <- c(dry = input$roi_years_dry,
                normal = input$roi_years_non_dry,
                wet = input$roi_years_wet)
    if (length(counts) != 3L || any(!is.finite(counts)) ||
        any(counts < 0 | counts > 10 | counts != floor(counts)) ||
        sum(counts) != 10) return(NULL)
    counts / 10
  })
  
  output$roi_year_count_status <- renderText({
    if (is.null(roi_year_weights())) {
      "Enter whole-year counts that add to ten for the Weighted Average scenario."
    } else {
      ""
    }
  })
  
  roi_yield_basis <- reactive({
    req(input$roi_scenario)
    yields <- c(dry = input$yield_no_irr_dry,
                normal = input$yield_no_irr_normal,
                wet = input$yield_no_irr_wet)
    gain_rates <- c(dry = input$yield_gain_dry,
                    normal = input$yield_gain_normal,
                    wet = input$yield_gain_wet)
    req(length(yields) == 3L, length(gain_rates) == 3L,
        all(is.finite(yields)), all(is.finite(gain_rates)))
    
    if (identical(input$roi_scenario, "Weighted Average")) {
      weights <- roi_year_weights()
      req(!is.null(weights))
      base_yield <- sum(yields * weights)
      expected_gain_lbs <- sum(yields * gain_rates * weights)
    } else {
      key <- scenario_key(input$roi_scenario)
      req(length(key) == 1L, !is.na(key), key %in% names(yields))
      base_yield <- yields[[key]]
      expected_gain_lbs <- base_yield * gain_rates[[key]]
    }
    
    list(base_yield = base_yield,
         expected_gain_lbs = expected_gain_lbs,
         expected_effect = if (base_yield > 0)
           expected_gain_lbs / base_yield else 0)
  })
  
  # Use the selected scale and its weather-specific strategy costs.
  roi_cost_basis <- reactive({
    strat <- strategy_calcs()
    req(strat, nrow(strat) > 0, input$roi_scenario)
    
    bearing_acres <- half_area()
    scenario_keys <- scenario_key(strat$Scenario)
    if (identical(input$roi_scenario, "Weighted Average")) {
      weights <- roi_year_weights()
      req(!is.null(weights))
      scenario_rows <- match(names(weights), scenario_keys)
      req(all(!is.na(scenario_rows)))
      scenario_costs <- as.numeric(strat$`Operating Cost`[scenario_rows])
      req(all(is.finite(scenario_costs)))
      operating_cost <- sum(scenario_costs * weights)
    } else {
      scenario_row <- match(scenario_key(input$roi_scenario), scenario_keys)
      req(!is.na(scenario_row))
      operating_cost <- as.numeric(strat$`Operating Cost`[scenario_row])
    }
    req(is.finite(bearing_acres), bearing_acres > 0, is.finite(operating_cost))
    
    list(bearing_acres = bearing_acres, operating_cost = operating_cost)
  })
  
  roi_weighted_return <- reactive({
    weights <- roi_year_weights()
    req(!is.null(weights))
    yields <- c(dry = input$yield_no_irr_dry,
                normal = input$yield_no_irr_normal,
                wet = input$yield_no_irr_wet)
    gain_rates <- c(dry = input$yield_gain_dry,
                    normal = input$yield_gain_normal,
                    wet = input$yield_gain_wet)
    price <- input$avg_price
    bearing_acres <- half_area()
    strat <- strategy_calcs()
    req(length(yields) == 3L, length(gain_rates) == 3L,
        all(is.finite(yields)), all(is.finite(gain_rates)),
        length(price) == 1L, is.finite(price),
        length(bearing_acres) == 1L, is.finite(bearing_acres),
        strat, nrow(strat) > 0)
    
    scenario_rows <- match(names(weights), scenario_key(strat$Scenario))
    req(all(!is.na(scenario_rows)))
    scenario_costs <- as.numeric(strat$`Operating Cost`[scenario_rows])
    req(all(is.finite(scenario_costs)))
    
    average_yield_gain <- sum(yields * gain_rates * weights)
    average_operating_cost <- sum(scenario_costs * weights)
    list(
      bearing_acres = bearing_acres,
      price = price,
      average_yield_gain = average_yield_gain,
      average_operating_cost = average_operating_cost,
      return = price * average_yield_gain * bearing_acres - average_operating_cost
    )
  })
  
  # Server-only payback paths for gross and cost-share-adjusted installation costs.
  payback_data <- reactive({
    costs <- cost_share()
    total_cost <- costs$gross
    adjusted_cost <- costs$net
    annual_return <- roi_weighted_return()$return
    interest_rate <- input$payback_interest_rate
    req(length(total_cost) == 1L, is.finite(total_cost),
        length(adjusted_cost) == 1L, is.finite(adjusted_cost),
        length(annual_return) == 1L, is.finite(annual_return),
        length(interest_rate) == 1L, is.finite(interest_rate),
        interest_rate >= 0)
    
    years <- 0:50
    returns <- rep(annual_return, 50)
    discounted_returns <- returns / (1 + interest_rate)^(0:49)
    cumulative_returns <- c(0, cumsum(returns))
    cumulative_discounted_returns <- c(0, cumsum(discounted_returns))
    data.frame(
      Year = years,
      payback_adjusted_undiscounted = -adjusted_cost + cumulative_returns,
      payback_adjusted_discounted = -adjusted_cost + cumulative_discounted_returns,
      payback_total_undiscounted = -total_cost + cumulative_returns,
      payback_total_discounted = -total_cost + cumulative_discounted_returns
    )
  })
  
  active_payback_series <- reactive({
    series <- c("payback_total_undiscounted", "payback_total_discounted")
    if (cost_share()$share_amount > 0) {
      series <- c(series, "payback_adjusted_undiscounted",
                  "payback_adjusted_discounted")
    }
    series
  })
  
  output$payback_plot <- renderPlot({
    payback <- payback_data()
    series <- active_payback_series()
    plot_data <- do.call(rbind, lapply(series, function(name) {
      data.frame(Year = payback$Year, Balance = payback[[name]], Series = name)
    }))
    plot_data$Starting_Cost <- ifelse(
      grepl("_adjusted_", plot_data$Series),
      "Adjusted after cost share", "Total installation cost"
    )
    plot_data$Discounting <- ifelse(
      grepl("_undiscounted$", plot_data$Series),
      "Undiscounted", "Discounted"
    )
    
    ggplot(plot_data, aes(x = Year, y = Balance,
                          colour = Starting_Cost, linetype = Discounting,
                          group = Series)) +
      geom_hline(yintercept = 0, colour = "#666666",
                 linetype = "dashed", linewidth = 0.6) +
      geom_line(linewidth = 1) +
      scale_colour_manual(
        name = "Starting cost",
        values = c("Total installation cost" = "#2563eb",
                   "Adjusted after cost share" = "#0f766e")
      ) +
      scale_linetype_manual(
        name = "Return",
        values = c("Undiscounted" = "solid", "Discounted" = "dotdash")
      ) +
      scale_x_continuous(breaks = seq(0, 50, by = 5), limits = c(0, 50)) +
      labs(x = "Year", y = "Cumulative return ($)") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
  
  output$payback_year_table <- renderTable({
    payback <- payback_data()
    series <- active_payback_series()
    first_positive <- vapply(series, function(name) {
      positive_years <- payback$Year[payback[[name]] > 0]
      if (length(positive_years)) as.character(min(positive_years)) else ">50"
    }, character(1))
    
    data.frame(
      `Starting cost` = ifelse(grepl("_adjusted_", series),
                               "Adjusted after cost share", "Total installation cost"),
      `Return` = ifelse(grepl("_undiscounted$", series),
                        "Undiscounted", "Discounted"),
      `First positive year` = unname(first_positive),
      check.names = FALSE
    )
  }, rownames = FALSE, striped = TRUE, align = "llc")
  
  output$roi_weighted_return <- renderUI({
    values <- roi_weighted_return()
    number <- function(x, digits) formatC(x, format = "f", digits = digits,
                                          big.mark = ",")
    money <- function(x) paste0(if (x < 0) "-$" else "$",
                                number(abs(x), 2))
    
    tags$div(
      style = "color: #555; text-align: left; margin-top: 12px;",
      tags$p(
        "Given your inputs above, the average return is calculated as:"
      ),
      tags$p(
        tags$strong("Return: "),
        money(values$price), "/lb × ",
        number(values$average_yield_gain, 2), " lb/acre × ",
        number(values$bearing_acres, 1), " acres − ",
        money(values$average_operating_cost), " = ",
        tags$strong(money(values$return)), " per year."
      )
    )
  })
  
  # Function to calculate ROI sensitivity
  calculate_roi_sensitivity <- reactive({
    scenario <- input$roi_scenario       # Get user inputs
    
    # Get control variables
    yield_normal <- input$yield_no_irr_normal
    yield_dry    <- input$yield_no_irr_dry
    yield_wet    <- input$yield_no_irr_wet
    
    yield_gain_normal <- input$yield_gain_normal
    yield_gain_dry    <- input$yield_gain_dry
    yield_gain_wet    <- input$yield_gain_wet
    
    avg_price       <- input$avg_price
    basis           <- roi_cost_basis()
    operating_cost  <- basis$operating_cost
    bearing_acres   <- basis$bearing_acres
    
    yield_basis <- roi_yield_basis()
    expected_effect <- yield_basis$expected_effect
    base_yield <- yield_basis$base_yield
    expected_gain_lbs <- yield_basis$expected_gain_lbs
    
    # Yield gain in lbs/acre for each multiplier level
    multipliers     <- c(0.25, 0.5, 1.0, 1.5, 2.0)
    yield_gains_lbs <- expected_gain_lbs * multipliers
    
    # Create price adjustment sequence (from -0.4 to +0.4 in 0.1 increments)
    price_adjustments <- seq(-0.4, 0.4, by = 0.1)
    
    # Build empty table with correct columns
    sensitivity_table <- data.frame(
      Price_Adjustment = numeric(),
      pct25  = numeric(),
      pct50  = numeric(),
      Base   = numeric(),
      pct150 = numeric(),
      pct200 = numeric()
    )
    
    # Calculate for each scenario
    for (i in seq_along(price_adjustments)) {
      price_adj    <- price_adjustments[i]
      current_price <- avg_price + price_adj
      
      rois <- numeric(5)
      for (j in 1:5) {
        mult <- multipliers[j]
        roi_value <- expected_gain_lbs * bearing_acres * current_price * mult - operating_cost
        rois[j] <- roi_value
      }
      
      new_row <- data.frame(
        Price_Adjustment = current_price,
        pct25  = rois[1],
        pct50  = rois[2],
        Base   = rois[3],
        pct150 = rois[4],
        pct200 = rois[5]
      )
      
      # Add row to table
      sensitivity_table <- rbind(sensitivity_table, new_row)
    }
    
    # Return list with all calculated values
    return(list(
      sensitivity_table = sensitivity_table,
      expected_effect = expected_effect,
      expected_gain_lbs = expected_gain_lbs,
      base_yield = base_yield,
      scenario = scenario,
      operating_cost = operating_cost,
      bearing_acres = bearing_acres,
      avg_price = avg_price,
      yield_normal = yield_normal,
      yield_dry = yield_dry,
      yield_wet = yield_wet,
      yield_gains_lbs = yield_gains_lbs
    ))
  })
  
  
  
  # SECOND TABLE: same logic but subtracts Annual Ownership
  calculate_roi_sensitivity_net_annual <- reactive({
    scenario <- input$roi_scenario
    
    # Get control variables (identical to first table)
    yield_normal <- input$yield_no_irr_normal
    yield_dry    <- input$yield_no_irr_dry
    yield_wet    <- input$yield_no_irr_wet
    
    yield_gain_normal <- input$yield_gain_normal
    yield_gain_dry    <- input$yield_gain_dry
    yield_gain_wet    <- input$yield_gain_wet
    
    avg_price       <- input$avg_price
    basis           <- roi_cost_basis()
    bearing_acres   <- basis$bearing_acres
    operating_cost  <- basis$operating_cost
    
    yield_basis <- roi_yield_basis()
    expected_effect <- yield_basis$expected_effect
    base_yield <- yield_basis$base_yield
    expected_gain_lbs <- yield_basis$expected_gain_lbs
    
    multipliers     <- c(0.25, 0.5, 1.0, 1.5, 2.0)
    yield_gains_lbs <- expected_gain_lbs * multipliers
    
    price_adjustments <- seq(-0.4, 0.4, by = 0.1)
    
    sensitivity_table <- data.frame(
      Price_Adjustment = numeric(),
      pct25  = numeric(),
      pct50  = numeric(),
      Base   = numeric(),
      pct150 = numeric(),
      pct200 = numeric()
    )
    
    # Pull the Annual Ownership cost from the ownership calculations
    own <- ownership_calcs()
    annual_ownership <- if (is.null(own) || is.null(own$total_annual)) 0 else own$total_annual
    
    # Build Second table
    for (i in seq_along(price_adjustments)) {
      price_adj    <- price_adjustments[i]
      current_price <- avg_price + price_adj
      
      rois <- numeric(5)
      for (j in 1:5) {
        mult <- multipliers[j]
        roi_value <- expected_gain_lbs * bearing_acres * current_price * mult - operating_cost - annual_ownership
        rois[j] <- roi_value
      }
      
      new_row <- data.frame(
        Price_Adjustment = current_price,
        pct25  = rois[1],
        pct50  = rois[2],
        Base   = rois[3],
        pct150 = rois[4],
        pct200 = rois[5]
      )
      
      sensitivity_table <- rbind(sensitivity_table, new_row)
    }
    
    return(list(
      sensitivity_table = sensitivity_table,
      expected_effect = expected_effect,
      expected_gain_lbs = expected_gain_lbs,
      base_yield = base_yield,
      scenario = scenario,
      bearing_acres = bearing_acres,
      avg_price = avg_price,
      yield_normal = yield_normal,
      yield_dry = yield_dry,
      yield_wet = yield_wet,
      yield_gains_lbs = yield_gains_lbs
    ))
  })
  
  
  output$roi_inherited_costs <- renderUI({
    basis <- roi_cost_basis()
    own <- ownership_calcs()
    req(own, is.finite(own$total_annual))
    money <- function(x) paste0("$", formatC(x, format = "f", digits = 2,
                                             big.mark = ","))
    context <- if (identical(input$roi_scenario, "Weighted Average")) {
      "the weighted average scenario"
    } else {
      paste0("the ", tolower(input$roi_scenario), " scenario")
    }
    tags$p(
      style = "font-size: 14px; color: #555;",
      paste0("The analysis below assumes ",
             formatC(basis$bearing_acres, format = "f", digits = 1),
             " bearing acres. For ", context,
             ", total operation and set-up cost is ", money(basis$operating_cost),
             ", annual ownership cost is ", money(own$total_annual),
             ", and total annual cost is ",
             money(basis$operating_cost + own$total_annual), ".")
    )
  })
  
  # Display expected effect
  output$expected_effect_display <- renderText({
    data <- calculate_roi_sensitivity()
    if (is.null(data)) return("")
    paste0(round(data$expected_effect * 100, 1), "%")
  })
  
  # Update yield-gain assumptions when the scenario changes.
  observe({
    scenario <- input$roi_scenario
    
    if (scenario == "Dry Year") {
      updateNumericInput(session, "yield_gain_dry", value = 0.75)
    } else if (scenario == "Normal Year") {
      updateNumericInput(session, "yield_gain_normal", value = 0.10)
    } else if (scenario == "Wet Year") {
      updateNumericInput(session, "yield_gain_wet", value = 0.05)
    }
  })
  
  
  # REACTIVE help text for Expected Yield Gain
  output$expected_gain_help <- renderUI({
    scenario <- input$roi_scenario
    
    if (identical(scenario, "Weighted Average")) {
      yield_basis <- roi_yield_basis()
      weights <- roi_year_weights()
      req(!is.null(weights))
      lbs <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
      return(tags$p(
        style = "font-size: 14px; color: #555;",
        paste0("Across ten years (", 10 * weights[["dry"]], " dry, ",
               10 * weights[["normal"]], " non-dry, and ",
               10 * weights[["wet"]], " wet), the weighted yield without irrigation is ",
               lbs(yield_basis$base_yield), " lb/acre. The weighted expected gain from irrigation is ",
               lbs(yield_basis$expected_gain_lbs), " lb/acre, or ",
               round(100 * yield_basis$expected_effect, 1),
               "% of the weighted unirrigated yield. The tables show returns at different multiples of this gain.")
      ))
    }
    
    # Get the relevant values dynamically
    yield_no_irr <- switch(scenario,
                           "Dry Year"    = input$yield_no_irr_dry,
                           "Normal Year" = input$yield_no_irr_normal,
                           "Wet Year"    = input$yield_no_irr_wet,
                           2300)
    
    yield_gain_pct <- switch(scenario,
                             "Dry Year"    = input$yield_gain_dry,
                             "Normal Year" = input$yield_gain_normal,
                             "Wet Year"    = input$yield_gain_wet,
                             0.50)
    
    gain_percent <- round(yield_gain_pct * 100, 0)
    gain_lbs <- round(yield_no_irr * yield_gain_pct, 0)
    
    HTML(paste0(
      "<p style='font-size: 14px; color: #555;'>",
      "You have stated that you expect a ", gain_percent, "% increase in yields if you irrigate in a ", 
      tolower(scenario), ", over what you would have experienced in a ", tolower(scenario), 
      " without irrigation. ",
      "Given your expected yield in a ", tolower(scenario), " without irrigation of ", 
      yield_no_irr, " lb per acre, this translates to an expected yield gain of ", gain_lbs, " lb/acre. ",
      "The table below shows your potential net returns at different multiples of this expected gain ",
      "(25%, 50%, 100%, 150%, or 200%). Your selections have been highlighted with a gray background. ",
      "</p>"
    ))
  })
  
  # Reactive data loading -----------------------------------------------------
  
  # Reactive values for initial data
  initial_values <- reactiveValues(data = NULL)
  
  # Combined data (installation with ownership params)
  cost_data <- reactive({
    method_file <- gsub(" - ", "_", input$methodType)
    file_name <- file.path(base_path, input$prefillType, paste0(method_file, "_", input$scaleType, ".xlsx"))
    
    cat("Attempting to read file:", file_name, "\n")
    data <- read_excel_data(file_name)
    initial_values$data <- data
    if (is.null(data)) return(NULL)
    data <- data %>% filter(!is.na(Item) & Item != "" & !is.na(Quantity))
    return(data)
  })
  
  # Operating cost raw data
  op_data_raw <- reactive({
    method_file <- gsub(" - ", "_", input$methodType)
    file_name <- file.path(base_path, "Prefilled", paste0("Operating Cost & Irrigational Strategy", method_file, "_", input$scaleType, ".xlsx"))
    
    if (!file.exists(file_name)) {
      showModal(modalDialog(
        title = "Error",
        paste("Operating cost Excel file not found at:", file_name),
        easyClose = TRUE,
        footer = NULL
      ))
      return(NULL)
    }
    
    raw_data <- tryCatch(
      suppressWarnings(read_excel(file_name, range = "A2:B23", col_names = c("Label", "Value"))),
      error = function(e) {
        showModal(modalDialog(
          title = "Error",
          paste("Error reading the operating cost Excel file:", e$message),
          easyClose = TRUE,
          footer = NULL
        ))
        return(NULL)
      }
    )
    
    raw_data
  })
  
  # Additional factor from the selected operating-cost workbook (cell B24).
  irrigation_factor <- reactive({
    req(input$methodType, input$scaleType)
    method_file <- gsub(" - ", "_", input$methodType)
    file_name <- file.path(base_path, "Prefilled",
                           paste0("Operating Cost & Irrigational Strategy", method_file,
                                  "_", input$scaleType, ".xlsx"))
    req(file.exists(file_name))
    value <- readxl::read_excel(file_name, range = "B24", col_names = FALSE)
    as.numeric(value[[1]][1])
  })
  
  # Irrigation Strategy raw data
  strategy_data_raw <- reactive({
    method_file <- gsub(" - ", "_", input$methodType)
    file_name <- file.path(base_path, "Prefilled", paste0("Operating Cost & Irrigational Strategy", method_file, "_", input$scaleType, ".xlsx"))
    
    if (!file.exists(file_name)) {
      showModal(modalDialog(
        title = "Error",
        paste("Excel file not found at:", file_name),
        easyClose = TRUE,
        footer = NULL
      ))
      return(NULL)
    }
    
    raw_data <- tryCatch(
      suppressWarnings(read_excel(file_name, skip = 33, col_names = TRUE)),
      error = function(e) {
        showModal(modalDialog(
          title = "Error",
          paste("Error reading the irrigation strategy Excel file:", e$message),
          easyClose = TRUE,
          footer = NULL
        ))
        return(NULL)
      }
    )
    
    if (!is.null(raw_data)) {
      colnames(raw_data) <- c("Scenario", "Quantity_of_Water", "Half_Area", "Events_Bearing", "Events_Non_Bearing", "Cost_per_Acre", "Operating_Cost", "Total_Annual_Cost")
    }
    
    raw_data
  })
  
  # Half area reactive
  half_area <- reactive({
    as.numeric(gsub(" acres", "", input$scaleType)) / 2
  })
  
  # UI for annual inputs  ------------------------------------------------------
  output$annual_input <- renderUI({
    tagList(
      fluidRow(
        column(
          width = 6,
          numericInput("interest_rate", "Interest Rate", value = 0.02, step = 0.01, min = 0)
        )
      )
    )
  })
  
  # UI for operating inputs
  output$op_input <- renderUI({
    raw <- op_data_raw()
    if (is.null(raw) || nrow(raw) == 0) {
      return(HTML("<p>No operating data available for this selection.</p>"))
    }
    
    selected_rows <- c(10, 22, 13, 6)
    
    tagList(
      div(
        style = "padding: 15px; background-color: #e6f3ff; border-radius: 8px; margin-bottom: 20px;",
        div(class = "heading-label", h4("Enter Operating Cost Details")),
        p("This section allows you to enter and adjust the key operating cost parameters for your irrigation system. Note that 'per event' in this section refers to applying water to half the scale acerage (either bearing or prune acres).", style = "color: #555;")
      ),
      lapply(selected_rows, function(j) {
        fluidRow(
          style = "background-color: #f9f9f9; padding: 10px; margin-bottom: 10px; border-radius: 5px;",
          column(
            width = 8,
            div(
              style = "font-weight: bold; color: #333; align-items: center;",
              HTML(paste0("<label>", raw$Label[j], "</label>"))
            )
          ),
          column(
            width = 4,
            numericInput(
              field_id("op", j),
              label = NULL,
              value = ifelse(is.na(raw$Value[j]), 0, raw$Value[j]),
              step = 0.01,
              width = "100%"
            )
          )
        )
      })
    )
  })
  
  # Irrigation Strategy inputs UI
  output$strategy_inputs <- renderUI({
    raw <- strategy_data_raw()
    if (is.null(raw) || nrow(raw) == 0) {
      return(HTML("<p>No irrigation strategy data available for this selection.</p>"))
    }
    
    default_qty <- ifelse(is.na(raw$Quantity_of_Water[1]), 0, raw$Quantity_of_Water[1])
    
    tagList(
      fluidRow(
        column(
          width = 12,
          div(
            style = "background-color: #e6f3ff; padding: 15px; margin-bottom: 20px; border-radius: 8px; text-align: left;",
            div(class = "heading-label", h4("Enter Irrigation Strategy Details")),
            p("The default water quantity is set to 0.67 is chosen to result in 1.00 inch of water per week, assuming two events per week and allowing for evaporation loss. Default event numbers assume twice-weekly irrigation on bearing acres for twelve weeks during dry years. Less frequent irrigation is assumed on non-bearing acres and in non-dry years. Fuel use is determined by the amount of time required to apply the selected quantity of water, given the irrigation method and associated pump.)", style = "color: #555; margin-top: 5px;")
          )
        )
      ),
      fluidRow(
        column(12,
               div(style = "background-color: #f9f9f9; padding: 10px; margin-bottom: 10px; border-radius: 5px;",
                   fluidRow(
                     column(8,
                            div(style = "font-weight: bold; color: #333; align-items: center;",
                                tags$label(`for` = field_id("strategy_qty_global"),
                                           "Water Quantity Per Event (inches)"))
                     ),
                     column(4,
                            numericInput(field_id("strategy_qty_global"), NULL,
                                         value = default_qty, step = 0.01, min = 0,
                                         width = "100%")
                     )
                   ),
                   uiOutput("fuel_use_text")
               )
        )
      ),
      lapply(1:nrow(raw), function(i) {
        fluidRow(
          style = "background-color: #f9f9f9; padding: 10px; margin-bottom: 10px; border-radius: 5px;",
          column(
            width = 4,
            div(class = "strategy-scenario",
                style = "font-weight: bold; color: #333; margin-top: 8px;",
                raw$Scenario[i])
          ),
          column(
            width = 4,
            div(class = "strategy-event-input",
                numericInput(
                  field_id("strategy_eb_", i),
                  label = "Events Bearing",
                  value = ifelse(is.na(raw$Events_Bearing[i]), 0, raw$Events_Bearing[i]),
                  step = 1,
                  min = 0,
                  width = "100%"
                )
            )
          ),
          column(
            width = 4,
            div(class = "strategy-event-input",
                numericInput(
                  field_id("strategy_enb_", i),
                  label = "Events Non-Bearing",
                  value = ifelse(is.na(raw$Events_Non_Bearing[i]), 0, raw$Events_Non_Bearing[i]),
                  step = 1,
                  min = 0,
                  width = "100%"
                )
            )
          )
        )
      })
    )
  })
  
  # ROI Sensitivity Table Output - Interactive  --------------------------------
  output$roi_sensitivity_table <- renderTable({
    data <- calculate_roi_sensitivity()
    if (is.null(data)) return(NULL)
    
    sensitivity_table <- data$sensitivity_table
    formatted_table <- sensitivity_table
    formatted_table$Price_Adjustment <- sprintf("$%.2f", formatted_table$Price_Adjustment)
    
    # Three-color logic: red (negative), yellow (near zero / small positive), green (good positive)
    for (col in c("pct25", "pct50", "Base", "pct150", "pct200")) {
      vals <- formatted_table[[col]]
      formatted_table[[col]] <- ifelse(
        is.na(vals), 
        "",
        ifelse(
          vals < 0, 
          paste0('<span style="color: #b22222; font-weight: bold;">$', format(round(vals, 2), nsmall = 2), '</span>'),  # dark red
          ifelse(
            vals <= 500,  # threshold for "small" positive â adjust as needed
            paste0('<span style="color: #dAA520; font-weight: bold;">$', format(round(vals, 2), nsmall = 2), '</span>'),  # dark yellow/gold
            paste0('<span style="color: #006400; font-weight: bold;">$', format(round(vals, 2), nsmall = 2), '</span>')   # dark green
          )
        )
      )
    }
    
    # Make base column slightly bolder
    formatted_table$Base <- gsub("font-weight: bold;", "font-weight: 900;", formatted_table$Base)
    
    lbs_str <- formatC(data$yield_gains_lbs, format = "f", digits = 2, drop0trailing = TRUE)
    
    dynamic_colnames <- c("Price ($/lb)", lbs_str)
    
    colnames(formatted_table) <- dynamic_colnames
    formatted_table
  }, align = "c", sanitize.text.function = function(x) x)
  
  
  
  # Render the second table (identical formatting, colors, dynamic headers)
  output$roi_sensitivity_table_net_annual <- renderTable({
    data <- calculate_roi_sensitivity_net_annual()
    if (is.null(data)) return(NULL)
    
    sensitivity_table <- data$sensitivity_table
    formatted_table <- sensitivity_table
    formatted_table$Price_Adjustment <- sprintf("$%.2f", formatted_table$Price_Adjustment)
    
    # Same three-color logic as the first table
    for (col in c("pct25", "pct50", "Base", "pct150", "pct200")) {
      vals <- formatted_table[[col]]
      formatted_table[[col]] <- ifelse(
        is.na(vals), 
        "",
        ifelse(
          vals < 0, 
          paste0('<span style="color: #b22222; font-weight: bold;">$', format(round(vals, 2), nsmall = 2), '</span>'),
          ifelse(
            vals <= 500,
            paste0('<span style="color: #dAA520; font-weight: bold;">$', format(round(vals, 2), nsmall = 2), '</span>'),
            paste0('<span style="color: #006400; font-weight: bold;">$', format(round(vals, 2), nsmall = 2), '</span>')
          )
        )
      )
    }
    
    formatted_table$Base <- gsub("font-weight: bold;", "font-weight: 900;", formatted_table$Base)
    
    lbs_str <- formatC(data$yield_gains_lbs, format = "f", digits = 2, drop0trailing = TRUE)
    
    dynamic_colnames <- c("Price ($/lb)", lbs_str)
    
    colnames(formatted_table) <- dynamic_colnames
    formatted_table
  }, align = "c", sanitize.text.function = function(x) x)
  
  
  
  # Cost & ownership calculations ---------------------------------------------
  
  # COST SHARING FEATURE -------------------------------------------------------
  # Scenario-specific IDs reset this control on a change of method or acreage.
  output$cost_share_controls <- renderUI({
    input_generation()
    tagList(
      selectInput(
        field_id("cost_share_mode"), label = NULL,
        choices = c("No cost share" = "none",
                    "Dollar amount ($)" = "dollars",
                    "Percentage (%)" = "percent"),
        selected = "none", width = "280px"
      ),
      uiOutput("cost_share_value_ui")
    )
  })
  
  output$cost_share_value_ui <- renderUI({
    mode <- field_value("cost_share_mode")
    if (is.null(mode) || identical(mode, "none")) return(NULL)
    args <- list(
      inputId = paste0(field_id("cost_share_value"), "_", mode),
      label = if (identical(mode, "percent")) "Cost share (%)" else "Cost share ($)",
      value = 0, min = 0,
      step = if (identical(mode, "percent")) 1 else 100,
      width = "280px"
    )
    if (identical(mode, "percent")) args$max <- 100
    do.call(numericInput, args)
  })
  
  # Apply the selected cost share to the CURRENT edited gross capital cost.
  cost_share <- reactive({
    install <- reactive_install()
    req(install)
    gross <- as.numeric(install$Total[install$Item == "Total Installation Costs"])
    req(length(gross) == 1L, is.finite(gross))
    
    mode <- field_value("cost_share_mode")
    if (is.null(mode) || !(mode %in% c("none", "dollars", "percent"))) mode <- "none"
    value <- if (mode == "none") NULL else
      input[[paste0(field_id("cost_share_value"), "_", mode)]]
    if (is.null(value) || length(value) != 1L || !is.finite(value)) value <- 0
    value <- max(0, value)
    
    shared <- switch(
      mode,
      dollars = min(value, gross),
      percent = gross * min(value, 100) / 100,
      0
    )
    net <- max(0, gross - shared)
    
    list(gross = gross, share_amount = shared, net = net,
         owner_fraction = if (gross > 0) net / gross else 1,
         mode = mode)
  })
  
  output$cost_share_summary <- renderUI({
    s <- cost_share()
    money <- function(x) paste0("$", formatC(x, format = "f", digits = 2, big.mark = ","))
    div(
      class = "cost-summary",
      p(strong("Gross Installation Cost: "), money(s$gross)),
      p(strong("Cost Share: "), paste0("-", money(s$share_amount))),
      div(style = "font-size: 1.4em; font-weight: bold;",
          "Adjusted Total Installation Cost (After Cost Share): ", money(s$net))
    )
  })
  
  # Reactive ownership calculations
  ownership_calcs <- reactive({
    input_generation()
    cdata <- cost_data()
    if (is.null(cdata) || nrow(cdata) == 0) return(NULL)
    
    i <- input$interest_rate
    if (is.null(i) || is.na(i)) i <- 0.02
    
    calcs_list <- list()
    total_purchase <- 0
    total_annual <- 0
    
    for (ii in 1:nrow(cdata)) {
      q <- field_value("qc", ii)
      if (is.null(q) || is.na(q)) q <- cdata$Quantity[ii]
      
      p <- field_value("pc", ii)
      if (is.null(p) || is.na(p)) p <- cdata$Price[ii]
      
      sc <- field_value("sc", ii)
      if (is.null(sc) || is.na(sc)) sc <- cdata$Salvage_Coeff[ii]
      
      n <- field_value("ul", ii)
      if (is.null(n) || is.na(n)) n <- cdata$Useful_Life[ii]
      if (n == 0) n <- 1
      
      r <- field_value("tr", ii)
      if (is.null(r) || is.na(r)) r <- cdata$Tax_Rate[ii]
      
      P_item <- q * p * cost_share()$owner_fraction
      SV <- P_item * sc
      
      if (i == 0) {
        crf <- 1 / n
        sf <- 1 / n
      } else {
        pow <- (1 + i)^n
        crf <- i * pow / (pow - 1)
        sf <- i / (pow - 1)
      }
      
      A <- round(P_item * crf - SV * sf, 0)
      IN <- P_item * r
      OC_item <- A + IN
      
      calcs_list[[ii]] <- data.frame(
        Item = cdata$Item[ii],
        Item_Total = P_item,
        Salvage = SV,
        `Depreciation & Interest` = A,
        `Tax & Insurance` = IN,
        `Annual Ownership` = OC_item,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      
      total_purchase <- total_purchase + P_item
      total_annual <- total_annual + OC_item
    }
    
    calcs_df <- do.call(rbind, calcs_list)
    list(
      calcs_df = calcs_df,
      total_purchase = total_purchase,
      total_annual = total_annual,
      interest_rate = i
    )
  })
  #Anchor
  # Reactive operating calculations
  op_calcs <- reactive({
    input_generation()
    raw <- op_data_raw()
    if (is.null(raw) || nrow(raw) < 13) return(NULL)
    
    get_val <- function(row_num) {
      id <- field_id("op", row_num)
      inp <- input[[id]]
      if (!is.null(inp) && !is.na(inp)) return(inp)
      return(as.numeric(raw$Value[row_num]))
    }
    
    acres <- as.numeric(gsub(" acres", "", input$scaleType))
    fuel_cost <- get_val(6)
    total_fuel_use <- get_val(7)
    half_labor <- get_val(22)
    labor_cost <- get_val(10)
    setup_hours <- get_val(13)
    
    labor_event_half <- half_labor * labor_cost
    
    cost_per_event <- (half_labor * 2 * labor_cost) +
      (irrigation_factor() * waterperevent() * fuel_cost)
    cost_per_acre <- cost_per_event / acres
    
    cost_per_event_half <- cost_per_acre*(acres/2) 
    
    actual_setup_cost <- setup_hours * labor_cost
    
    list(
      fuel_cost = fuel_cost,
      total_fuel_use = total_fuel_use,
      labor_event_half = labor_event_half,
      cost_per_event = cost_per_event,
      cost_per_event_half = cost_per_event_half,
      cost_per_acre = cost_per_acre,
      actual_setup_cost = actual_setup_cost
    )
  })
  
  # Reactive strategy calculations
  strategy_calcs <- reactive({
    input_generation()
    raw <- strategy_data_raw()
    op <- op_calcs()
    own <- ownership_calcs()
    if (is.null(raw) || nrow(raw) == 0 || is.null(op) || is.null(own)) return(NULL)
    
    half_a <- half_area()
    cost_pa <- op$cost_per_acre
    setup_cost <- op$actual_setup_cost
    annual_own <- own$total_annual
    default_qty <- ifelse(is.na(raw$Quantity_of_Water[1]), 0, raw$Quantity_of_Water[1])
    
    calcs_list <- list()
    for (i in 1:nrow(raw)) {
      qty <- field_value("strategy_qty_global")
      if (is.null(qty) || is.na(qty)) qty <- default_qty
      
      eb_id <- field_id("strategy_eb_", i)
      enb_id <- field_id("strategy_enb_", i)
      
      eb <- input[[eb_id]]
      if (is.null(eb) || is.na(eb)) eb <- raw$Events_Bearing[i]
      
      enb <- input[[enb_id]]
      if (is.null(enb) || is.na(enb)) enb <- raw$Events_Non_Bearing[i]
      
      events_cost <- half_a * (eb + enb) * cost_pa
      op_cost <- events_cost + setup_cost
      total_cost <- op_cost + annual_own
      
      calcs_list[[i]] <- data.frame(
        Scenario = raw$Scenario[i],
        Quantity_of_Water = qty,
        Events_Bearing = eb,
        Events_Non_Bearing = enb,
        Cost_per_Acre = cost_pa,
        `Operating Cost` = op_cost,
        `Total Annual Cost` = total_cost,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }
    
    do.call(rbind, calcs_list)
  })
  
  # Reactive benefit calculations
  benefit_calcs <- reactive({
    input_generation()
    op <- op_calcs()
    own <- ownership_calcs()
    strat_raw <- strategy_data_raw()
    if (is.null(op) || is.null(own) || is.null(strat_raw) || nrow(strat_raw) == 0) return(NULL)
    
    half_area_val <- half_area()
    cost_per_acre <- op$cost_per_acre
    setup_cost <- op$actual_setup_cost
    annual_own <- own$total_annual
    
    # Get the three adjustable price points
    p1 <- input$be_price1 %||% 0.50
    p2 <- input$be_price2 %||% 0.60
    p3 <- input$be_price3 %||% 0.70
    if (is.na(p1)) p1 <- 0.50
    if (is.na(p2)) p2 <- 0.60
    if (is.na(p3)) p3 <- 0.70
    
    calcs_list <- list()
    for (i in 1:nrow(strat_raw)) {
      scenario_name <- strat_raw$Scenario[i]
      
      eb <- field_value("strategy_eb_", i) 
      if (is.null(eb) || is.na(eb)) eb <- strat_raw$Events_Bearing[i]
      enb <- field_value("strategy_enb_", i) 
      if (is.null(enb) || is.na(enb)) enb <- strat_raw$Events_Non_Bearing[i]
      
      op_cost_s <- half_area_val * (eb + enb) * cost_per_acre
      total_cost_s <- annual_own + setup_cost + op_cost_s
      
      bey1 <- total_cost_s / (p1 * half_area_val)
      bey2 <- total_cost_s / (p2 * half_area_val)
      bey3 <- total_cost_s / (p3 * half_area_val)
      
      calcs_list[[i]] <- data.frame(
        Scenario = scenario_name,
        p1 = round(bey1, 4),
        p2 = round(bey2, 4),
        p3 = round(bey3, 4),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }
    do.call(rbind, calcs_list)
  })
  
  # Gross installation costs are independent of cost sharing.
  reactive_install <- reactive({
    input_generation()
    cdata <- cost_data()
    if (is.null(cdata) || nrow(cdata) == 0) return(NULL)
    
    cdata_out <- cdata %>% select(Item, Quantity, Price)
    
    for (i in 1:nrow(cdata)) {
      q_input <- field_value("qc", i)
      p_input <- field_value("pc", i)
      if (!is.null(q_input) && !is.na(q_input)) cdata_out$Quantity[i] <- q_input
      if (!is.null(p_input) && !is.na(p_input)) cdata_out$Price[i] <- p_input
    }
    
    cdata_out$Total <- cdata_out$Quantity * cdata_out$Price
    ctotal <- sum(cdata_out$Total, na.rm = TRUE)
    
    ctitle_row <- data.frame(Item = "Installation Costs", Quantity = "", Price = "", Total = "", stringsAsFactors = FALSE)
    ctotal_row <- data.frame(Item = "Total Installation Costs", Quantity = "", Price = "", Total = ctotal, stringsAsFactors = FALSE)
    
    rbind(ctitle_row, cdata_out, ctotal_row)
  })
  
  # Reactive annual data for table
  reactive_annual <- reactive({
    calcs <- ownership_calcs()
    if (is.null(calcs)) return(NULL)
    
    totals <- data.frame(
      Item = "Total Annual Ownership Cost",
      `Depreciation & Interest` = round(sum(calcs$calcs_df$`Depreciation & Interest`), 2),
      `Tax & Insurance` = round(sum(calcs$calcs_df$`Tax & Insurance`), 2),
      `Annual Ownership` = round(sum(calcs$calcs_df$`Annual Ownership`), 2),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    
    atitle_row <- data.frame(
      Item = "Annual Ownership Costs",
      `Depreciation & Interest` = "",
      `Tax & Insurance` = "",
      `Annual Ownership` = "",
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    
    rbind(atitle_row, totals)
  })
  
  # Render all output tables and text -----------------------------------------
  
  # Render outputs
  output$method_description <- renderUI({
    method <- input$methodType
    description <- method_descriptions[[method]]
    HTML(paste0("<p class='shiny-text-output'>", description, "</p>"))
  })
  
  output$method_items <- renderUI({
    cdata <- cost_data()
    if (is.null(cdata) || nrow(cdata) == 0) {
      return(HTML("<p class='shiny-text-output'>No items available for this selection.</p>"))
    }
    
    items <- cdata$Item
    formatted_items <- paste0("<li>", items, "</li>")
    HTML(paste0(
      "<p class='shiny-text-output'>Items required for ", input$methodType, ":</p>",
      "<ul>", paste(formatted_items, collapse = ""), "</ul>"
    ))
  })
  
  # Responsive method image with accessible alternative text, no visual overlay.
  output$method_image_responsive <- renderUI({
    method <- input$methodType
    req(method, method %in% names(method_image_files))
    div(
      class = "irrigation-image-container",
      tags$img(
        src = unname(method_image_files[[method]]),
        alt = unname(method_image_alt[[method]]),
        class = "irrigation-image"
      )
    )
  })
  
  # Operating directions
  output$op_directions <- renderUI({
    raw_text <- paste0(
      "1. Review and adjust operating parameters (e.g., fuel efficiency, labor hours, rates) below.\n",
      "2. Calculations for total fuel use, setup costs, and per-event/per-acre irrigation costs update automatically.\n",
      "3. These help estimate ongoing expenses beyond installation and ownership."
    )
    paragraphs <- unlist(strsplit(raw_text, "\n"))
    HTML(paste0("<p class='indented-text'>", paste(paragraphs, collapse = "</p><p class='indented-text'>"), "</p>"))
  })
  
  # Directions
  output$welcome <- renderUI({ HTML(paste0("<p class='shiny-text-output'>Welcome to the Wild Blueberry Irrigation Cost Analysis tool.", 
                                           "This tool helps analyze the costs of different irrigation methods", 
                                           " for wild blueberry production at various scales and methods.</p>")) })
  
  output$directions <- renderUI({
    tags$div(
      style = "background-color: #f5f5f5; padding: 10px; border-radius: 5px;",
      tags$code(tags$pre(paste0(
        "1. Select whether you want prefilled values or blank inputs\n",
        "2. Choose the scale of your operation (25, 50, or 100 acres)\n",
        "3. Select the irrigation method you want to analyze\n",
        "4. Click 'Begin' to view method details\n",
        "5. Review method details and proceed to cost analysis\n",
        "\nAvailable methods:\n",
        paste0("- ", methods, collapse = "\n")
      )))
    )
  })
  
  output$cost_directions <- renderUI({
    raw_text <- HTML(paste0(
      '<div style="background-color: #e6f3ff; padding: 15px; border-radius: 8px; margin-bottom: 20px;">',
      h3("Installation Cost"),
      '<p>Use the fields below to enter or adjust installation quantities and prices. Totals will update automatically as you make changes and the Annual Ownership Cost calculated at the bottom will be carried forwad into later sections. </p>',
      '</div>'
    ))
    paragraphs <- unlist(strsplit(raw_text, "\n"))
    HTML(paste0("<p class='indented-text'>", paste(paragraphs, collapse = "</p><p class='indented-text'>"), "</p>"))
  })
  
  output$costshare_note <- renderUI({
    raw_text <- HTML(paste0(
      '<div style="background-color: #e6f3ff; padding: 15px; border-radius: 8px; margin-bottom: 20px;">',
      h3("Cost Sharing"),
      '<p>If you anticipate grant or institutional support to lower the cost of your investment in irrigation, use the options below to choose a cost share amount. Cost share will be distributed proportionally across the values in the table above for the purpose of calculating depreciation, tax, and insurance. </p>',
      '</div>'
    ))
    paragraphs <- unlist(strsplit(raw_text, "\n"))
    HTML(paste0("<p class='indented-text'>", paste(paragraphs, collapse = "</p><p class='indented-text'>"), "</p>"))
  })
  
  
  
  # Annual notes
  output$annual_notes <- renderUI({
    HTML(paste0(
      '<div style="background-color: #e6f3ff; padding: 15px; border-radius: 8px; margin-bottom: 20px;">',
      h3("Annual Ownership Cost"),
      '<p><strong>What it is:</strong> This is your yearly share of the irrigation system\'s total cost, including wear-and-tear (depreciation), money tied up (interest), and ongoing fees (taxes & insurance). </p>',
      '<p><strong>Why it matters:</strong> Regardless of whether or not you irrigate your land in a given year, you still bear this cost. You can think of it as the "rent" your farm pays to own and use the equipment each year.</p>',
      '</div>'
    ))
  })
  
  # Help text
  helpReactive <- reactive({
    current_tab <- input$tabs
    switch(current_tab,
           "start_here" = "Select your irrigation method and scale to begin the analysis.",
           "method_details" = "Review the description and required items for your selected irrigation method.",
           "cost_input" = "Enter installation details; annual costs update dynamically. Download report.",
           "operating_cost" = "Adjust operating parameters; view calculated per-event and per-acre costs.",
           "cost_summary" = "Review costs and the yield gains needed to break even.",
           "benefit" = "Explore net returns and interactive ROI sensitivity analysis.",
           "Error: No help text found.")
  })
  output$help <- renderText(helpReactive())
  
  # Installation cost table output
  output$cost_table <- renderTable({
    data <- reactive_install()
    if (is.null(data)) return(NULL)
    
    tableData <- data %>%
      mutate(
        Quantity = case_when(Quantity == "" ~ "", TRUE ~ as.character(Quantity)),
        Price = case_when(Price == "" ~ "", TRUE ~ paste0("$", format(as.numeric(Price), nsmall = 2))),
        Total = case_when(Total == "" ~ "", TRUE ~ paste0("$", format(as.numeric(Total), nsmall = 2))),
        Item = case_when(
          Item == "Installation Costs" ~ "<b><i>Installation Costs</i></b>",
          Item == "Total Installation Costs" ~ "<b><u>Total Installation Costs</u></b>",
          TRUE ~ as.character(Item)
        ),
        Total = case_when(Item == "Total Installation Costs" ~ paste0("<b>", Total, "</b>"), TRUE ~ Total)
      ) %>%
      select(Item, Quantity, Price, Total)
    
    tableData
  }, sanitize.text.function = function(x) x, align = "lccc")
  
  # Annual cost table output
  output$annual_table <- renderTable({
    data <- reactive_annual()
    if (is.null(data)) return(NULL)
    
    totals <- data[nrow(data), ]
    money <- function(value) {
      paste0("$", formatC(as.numeric(value), format = "f", digits = 2,
                          big.mark = ","))
    }
    
    data.frame(
      ` ` = c("", "+", " "),
      Component = c("Depreciation & Interest", "Tax & Insurance",
                    "Annual Ownership"),
      Amount = money(c(totals$`Depreciation & Interest`,
                       totals$`Tax & Insurance`,
                       totals$`Annual Ownership`)),
      check.names = FALSE
    )
  }, rownames = FALSE, align = "rrr")
  
  # Water applied per event and corresponding fuel use.
  waterperevent <- reactive({
    qty <- field_value("strategy_qty_global")
    if (is.null(qty) || is.na(qty)) {
      raw <- strategy_data_raw()
      req(raw, nrow(raw) > 0)
      qty <- raw$Quantity_of_Water[1]
    }
    as.numeric(qty)
  })
  
  fuelquant <- reactive({ round(irrigation_factor() * waterperevent() / 2, 2) })
  fuelcostgal <- reactive({ round(op_calcs()$fuel_cost, 2) })
  fuelcosttotal <- reactive({ round(fuelcostgal() * fuelquant(), 2) })
  
  output$fuel_use_text <- renderUI({
    tags$p("An irrigation event applying ",
           tags$strong(style = "color: blue;", waterperevent()),
           " inches of water is estimated to use ",
           tags$strong(style = "color: blue;", fuelquant()),
           " gallons of fuel. At $",
           tags$strong(style = "color: blue;", fuelcostgal()),
           " per gallon, the estimated fuel cost per irrigation event is $",
           tags$strong(style = "color: blue;", fuelcosttotal()), ".")
  })
  
  # Operating cost table output
  output$op_table <- renderTable({
    calcs <- op_calcs()
    if (is.null(calcs)) return(NULL)
    
    data.frame(
      Metric = c(
        "Operation Labor Cost Per Event",
        "Fuel Cost Per Event",
        "Operation Cost Per Irrigation Event",
        "Operation Cost Per Irrigation Event/Acre"
      ),
      Value = c(
        paste0("$", format(round(calcs$labor_event_half, 2), nsmall = 2)),
        paste0("$", format(round(fuelcosttotal(), 2), nsmall = 2)),
        paste0("$", format(round(calcs$cost_per_event_half, 2), nsmall = 2)),
        paste0("$", format(round(calcs$cost_per_acre, 2), nsmall = 2))
      ),
      stringsAsFactors = FALSE
    )
  }, align = "lr")
  
  # Irrigation strategy costs with scenarios as columns.
  output$strategy_table <- renderTable({
    data <- strategy_calcs()
    op <- op_calcs()
    if (is.null(data) || is.null(op)) return(NULL)
    
    money <- function(x) {
      paste0("$", formatC(x, format = "f", digits = 2, big.mark = ","))
    }
    tableData <- data.frame(
      Metric = c("# of Events", "Operation Cost Per Event",
                 "Total Operation Cost", "Set up Cost",
                 "Total Operation and Set-up Cost"),
      check.names = FALSE
    )
    
    for (i in seq_len(nrow(data))) {
      event_count <- data$Events_Bearing[i] + data$Events_Non_Bearing[i]
      tableData[[as.character(data$Scenario[i])]] <- c(
        format(event_count, trim = TRUE, scientific = FALSE),
        money(op$cost_per_event_half),
        money(event_count * op$cost_per_event_half),
        money(op$actual_setup_cost),
        money(data$`Operating Cost`[i])
      )
    }
    
    tableData
  }, rownames = FALSE, align = "lrrr")
  
  output$cost_summary_totals <- renderTable({
    s <- cost_share()
    own <- ownership_calcs()
    if (is.null(own)) return(NULL)
    
    money <- function(x) paste0("$", formatC(x, format = "f", digits = 2,
                                             big.mark = ","))
    data.frame(
      Cost = c("Total Installation Costs", "Cost Share",
               "Adjusted Total Installation Cost", "Annual Ownership Cost"),
      Amount = c(money(s$gross), paste0("-", money(s$share_amount)),
                 money(s$net), money(own$total_annual)),
      check.names = FALSE
    )
  }, rownames = FALSE, align = "lr")
  
  output$cost_summary_scenarios <- renderTable({
    data <- strategy_calcs()
    own <- ownership_calcs()
    if (is.null(data) || is.null(own)) return(NULL)
    
    money <- function(x) paste0("$", formatC(x, format = "f", digits = 2,
                                             big.mark = ","))
    tableData <- data.frame(
      Cost = c("Annual Ownership Cost", "Total Operation and Set-up Cost",
               "Total Annual Cost"),
      check.names = FALSE
    )
    
    for (i in seq_len(nrow(data))) {
      tableData[[as.character(data$Scenario[i])]] <- c(
        money(own$total_annual),
        money(data$`Operating Cost`[i]),
        money(data$`Total Annual Cost`[i])
      )
    }
    
    tableData
  }, rownames = FALSE, align = "lrrr")
  
  # Ten-year scenario counts for the weighted break-even gain.
  year_counts <- reactive({
    counts <- c("Dry Year" = input$years_dry,
                "Normal Year" = input$years_non_dry,
                "Wet Year" = input$years_wet)
    if (length(counts) != 3L || any(!is.finite(counts)) ||
        any(counts < 0 | counts > 10 | counts != floor(counts)) ||
        sum(counts) != 10) return(NULL)
    counts
  })
  
  output$year_count_status <- renderText({
    if (is.null(year_counts())) {
      "Enter whole-year counts that add to ten to calculate Avg. Required Gain."
    } else {
      calcs <- benefit_calcs()
      if (is.null(calcs) ||
          all(c("dry", "normal", "wet") %in% scenario_key(calcs$Scenario))) {
        ""
      } else {
        paste("Could not identify all weather scenarios in the source data:",
              paste(calcs$Scenario, collapse = ", "))
      }
    }
  })
  
  # Benefit table output
  output$benefit_table <- renderTable({
    calcs <- benefit_calcs()
    if (is.null(calcs)) return(NULL)
    
    counts <- year_counts()
    average <- rep(NA_real_, 3L)
    if (!is.null(counts)) {
      scenario_rows <- match(c("dry", "normal", "wet"),
                             scenario_key(calcs$Scenario))
      if (all(!is.na(scenario_rows))) {
        average <- vapply(c("p1", "p2", "p3"), function(column) {
          sum(calcs[[column]][scenario_rows] * unname(counts)) / 10
        }, numeric(1))
      }
    }
    
    p1 <- input$be_price1 %||% 0.50
    p2 <- input$be_price2 %||% 0.60
    p3 <- input$be_price3 %||% 0.70
    if (is.na(p1)) p1 <- 0.50
    if (is.na(p2)) p2 <- 0.60
    if (is.na(p3)) p3 <- 0.70
    
    tableData <- rbind(
      calcs,
      data.frame(Scenario = "Avg. Required Gain",
                 p1 = round(average[1], 4),
                 p2 = round(average[2], 4),
                 p3 = round(average[3], 4))
    )
    colnames(tableData) <- c(
      "Scenario",
      paste0("At $", sprintf("%.2f", p1), " "),
      paste0("At $", sprintf("%.2f", p2), " "),
      paste0("At $", sprintf("%.2f", p3), " ")
    )
    tableData
  }, align = "lrrr", rownames = FALSE, na = "-")
  
  
  # Downloadable report -------------------------------------------------------
  
  # Report generation
  output$report <- downloadHandler(
    filename = "irrigation_report.html",
    content = function(file) {
      withProgress(message = "Generating report", value = 0, {
        incProgress(0.3, detail = "Preparing data...")
        
        if (!file.exists(report_template)) {
          stop("report.Rmd must be saved beside app.R to download the report.")
        }
        inst_data <- reactive_install()
        ann_data <- reactive_annual()
        op_data <- op_calcs()
        calcs <- ownership_calcs()
        benefit_data <- benefit_calcs()
        strategy_data <- strategy_calcs()
        if (is.null(inst_data) || is.null(ann_data) || is.null(op_data) ||
            is.null(calcs) || is.null(benefit_data) || is.null(strategy_data)) {
          stop("Complete the installation and operating inputs before downloading the report.")
        }
        
        optional_result <- function(value) tryCatch(value, error = function(e) NULL)
        report_sensitivities <- function() {
          yields <- c(dry = input$yield_no_irr_dry,
                      normal = input$yield_no_irr_normal,
                      wet = input$yield_no_irr_wet)
          gain_rates <- c(dry = input$yield_gain_dry,
                          normal = input$yield_gain_normal,
                          wet = input$yield_gain_wet)
          price <- input$avg_price
          acres <- half_area()
          scenario_rows <- match(names(yields), scenario_key(strategy_data$Scenario))
          if (length(yields) != 3L || length(gain_rates) != 3L ||
              any(!is.finite(yields)) || any(!is.finite(gain_rates)) ||
              length(price) != 1L || !is.finite(price) ||
              length(acres) != 1L || !is.finite(acres) ||
              anyNA(scenario_rows)) return(NULL)
          
          operating_costs <- setNames(
            as.numeric(strategy_data$`Operating Cost`[scenario_rows]), names(yields))
          annual_costs <- setNames(
            as.numeric(strategy_data$`Total Annual Cost`[scenario_rows]), names(yields))
          if (any(!is.finite(operating_costs)) ||
              any(!is.finite(annual_costs))) return(NULL)
          
          prices <- price + seq(-0.4, 0.4, by = 0.1)
          multipliers <- c(0.25, 0.5, 1, 1.5, 2)
          make_table <- function(gain_lbs, cost) {
            returns <- vapply(multipliers, function(multiplier) {
              gain_lbs * acres * prices * multiplier - cost
            }, numeric(length(prices)))
            table <- data.frame(Price_Adjustment = prices, returns,
                                check.names = FALSE)
            names(table) <- c("Price_Adjustment", "pct25", "pct50",
                              "Base", "pct150", "pct200")
            list(sensitivity_table = table,
                 yield_gains_lbs = gain_lbs * multipliers)
          }
          
          scenario_names <- c("Dry Year", "Non-dry Year", "Wet Year",
                              "Weighted Average")
          keys <- c("dry", "normal", "wet", "weighted")
          weights <- roi_year_weights()
          setNames(lapply(keys, function(key) {
            if (identical(key, "weighted")) {
              if (is.null(weights)) return(NULL)
              gain_lbs <- sum(yields * gain_rates * weights)
              operating_cost <- sum(operating_costs * weights)
              annual_cost <- sum(annual_costs * weights)
            } else {
              gain_lbs <- yields[[key]] * gain_rates[[key]]
              operating_cost <- operating_costs[[key]]
              annual_cost <- annual_costs[[key]]
            }
            list(operating = make_table(gain_lbs, operating_cost),
                 annual = make_table(gain_lbs, annual_cost))
          }), scenario_names)
        }
        op_raw <- op_data_raw()
        op_inputs <- NULL
        if (!is.null(op_raw) && nrow(op_raw) > 0) {
          op_rows <- intersect(c(10, 22, 13, 6), seq_len(nrow(op_raw)))
          op_inputs <- data.frame(
            Parameter = as.character(op_raw$Label[op_rows]),
            Value = vapply(op_rows, function(i) {
              entered <- field_value("op", i)
              if (is.null(entered) || is.na(entered)) {
                as.numeric(op_raw$Value[i])
              } else {
                as.numeric(entered)
              }
            }, numeric(1)),
            stringsAsFactors = FALSE
          )
        }
        
        method <- input$methodType
        method_image <- if (!is.null(method) && method %in% names(method_image_files)) {
          resolve_report_asset(unname(method_image_files[[method]]))
        } else NULL
        report_data <- list(
          generated_at = Sys.time(),
          prefill = input$prefillType,
          method = input$methodType,
          scale = input$scaleType,
          method_description = method_descriptions[[method]],
          method_items = inst_data$Item[!inst_data$Item %in%
                                          c("Installation Costs", "Total Installation Costs")],
          header_image = resolve_report_asset("header_image3.jpg"),
          banner_image = resolve_report_asset("banner1.png"),
          method_image = method_image,
          inst_data = inst_data,
          ann_data = ann_data,
          ownership_details = calcs$calcs_df,
          installation_interest_rate = calcs$interest_rate,
          cost_share = cost_share(),
          op_inputs = op_inputs,
          op_data = op_data,
          water_per_event = optional_result(waterperevent()),
          fuel_use_per_event = optional_result(fuelquant()),
          fuel_price = optional_result(fuelcostgal()),
          fuel_cost_per_event = optional_result(fuelcosttotal()),
          strategy_data = strategy_data,
          benefit_data = benefit_data,
          be_prices = c(input$be_price1 %||% 0.50,
                        input$be_price2 %||% 0.60,
                        input$be_price3 %||% 0.70),
          year_counts = c(dry = input$years_dry %||% NA_real_,
                          normal = input$years_non_dry %||% NA_real_,
                          wet = input$years_wet %||% NA_real_),
          roi_scenarios = optional_result(report_sensitivities()),
          selected_scenario = input$roi_scenario,
          roi_basis = optional_result(roi_cost_basis()),
          weighted_return = optional_result(roi_weighted_return()),
          payback_interest_rate = input$payback_interest_rate,
          payback_data = optional_result(payback_data()),
          payback_series = optional_result(active_payback_series()),
          control_variables = list(
            yield_no_irr_normal = input$yield_no_irr_normal,
            yield_no_irr_dry = input$yield_no_irr_dry,
            yield_no_irr_wet = input$yield_no_irr_wet,
            yield_gain_normal = input$yield_gain_normal,
            yield_gain_dry = input$yield_gain_dry,
            yield_gain_wet = input$yield_gain_wet,
            avg_price = input$avg_price,
            roi_years_dry = input$roi_years_dry,
            roi_years_non_dry = input$roi_years_non_dry,
            roi_years_wet = input$roi_years_wet
          )
        )
        
        incProgress(0.4, detail = "Rendering HTML...")
        report_dir <- tempfile("irrigation-report-", tmpdir = tempdir())
        dir.create(report_dir)
        on.exit(unlink(report_dir, recursive = TRUE), add = TRUE)
        rendered <- rmarkdown::render(
          report_template,
          output_format = "html_document",
          output_file = "irrigation_report.html",
          output_dir = report_dir,
          knit_root_dir = app_dir,
          params = list(report = report_data),
          envir = new.env(parent = globalenv()),
          quiet = TRUE
        )
        if (!file.copy(rendered, file, overwrite = TRUE)) {
          stop("Could not copy the finished HTML report to the download.")
        }
        incProgress(0.3, detail = "Done!")
      })
    }
  )
  
  # Installation inputs are created only when the selected defaults change.
  # Their totals are rendered separately so editing a number does not recreate inputs.
  output$cost_input <- renderUI({
    cdata <- cost_data()
    req(cdata, nrow(cdata) > 0)
    generation <- input_generation()
    
    tagList(
      fluidRow(
        column(4, div(h4("Item"))),
        column(3, div(h4("Quantity"))),
        column(3, div(h4("Price ($)"))),
        column(2, div(h4("Total", style = "text-align: center;")))
      ),
      lapply(seq_len(nrow(cdata)), function(i) {
        fluidRow(
          style = "align-items: center; margin-bottom: 8px;",
          column(4, tags$label(cdata$Item[i])),
          column(3, numericInput(field_id("qc", i), NULL, value = cdata$Quantity[i])),
          column(3, numericInput(field_id("pc", i), NULL, value = cdata$Price[i])),
          column(2, textOutput(paste0("install_row_total_", i)))
        )
      }),
      uiOutput("installation_grand_total")
    )
  })
  
  # Separate outputs update without rebuilding editable input widgets.
  observeEvent(list(cost_data(), input_generation()), {
    cdata <- cost_data()
    req(cdata, nrow(cdata) > 0)
    for (i in seq_len(nrow(cdata))) {
      local({
        row_number <- i
        output[[paste0("install_row_total_", row_number)]] <- renderText({
          data <- reactive_install()
          req(data)
          # reactive_install has a title row before the installation items.
          paste0("$", formatC(as.numeric(data$Total[row_number + 1]),
                              format = "f", digits = 2, big.mark = ","))
        })
      })
    }
  })
  
  output$installation_grand_total <- renderUI({
    data <- reactive_install()
    req(data)
    total <- as.numeric(data$Total[data$Item == "Total Installation Costs"])
    req(length(total) == 1L, is.finite(total))
    div(
      style = paste0("margin-top: 25px; padding: 15px; background-color: #f9f9f9; ",
                     "border-top: 3px solid #2c3e50; text-align: right; ",
                     "font-size: 1.4em; font-weight: bold;"),
      paste0("Total Installation Costs: $",
             formatC(total, format = "f", digits = 2, big.mark = ","))
    )
  })
  
}

# ------------------------------------------------------------------------------
# RUN THE APPLICATION
# ------------------------------------------------------------------------------

shinyApp(ui = dashboardPage(header, sidebar, body), server = server)
