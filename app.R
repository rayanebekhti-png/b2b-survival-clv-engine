# app.R ----------------------------------------------------------------------
# B2B Customer Survival & CLV Decision Engine (reads pre-computed model outputs).
# Run the pipeline first:  source("run_all.R")   then:  shiny::runApp()
# -----------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(ggplot2)
  library(DT)
  library(survival)
  library(survminer)
})

required <- c("data/clv_predictions.rds", "data/surv_df.rds", "data/cox_results.rds",
              "data/validation.rds", "data/params.rds")
missing_files <- required[!file.exists(required)]
if (length(missing_files)) {
  stop("Missing model outputs: ", paste(missing_files, collapse = ", "),
       ". Run source('run_all.R') first (and start the app from the project folder).")
}

clv    <- readRDS("data/clv_predictions.rds")
surv   <- readRDS("data/surv_df.rds")
cox    <- readRDS("data/cox_results.rds")
val    <- readRDS("data/validation.rds")
params <- readRDS("data/params.rds")

# ---- Helpers ----------------------------------------------------------------
gbp <- function(x) ifelse(is.na(x), "-", paste0("£", format(round(x), big.mark = ",", trim = TRUE)))
pct <- function(x) ifelse(is.na(x), "-", paste0(format(round(100 * x, 1), nsmall = 1), "%"))

dark_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.background   = element_rect(fill = "#222222", colour = NA),
    panel.background  = element_rect(fill = "#222222", colour = NA),
    legend.background = element_rect(fill = "#222222", colour = NA),
    text              = element_text(colour = "#e9ecef"),
    axis.text         = element_text(colour = "#adb5bd"),
    panel.grid.major  = element_line(colour = "#3a3f44"),
    panel.grid.minor  = element_blank()
  )

kpi <- function(title, value, note = NULL) {
  div(
    style = "background:#2b3035; padding:14px 16px; border-radius:6px; border-left:4px solid #375a7f; margin-bottom:12px;",
    tags$p(title, style = "margin:0; color:#adb5bd; font-size:13px;"),
    tags$h4(value, style = "margin:4px 0 0 0; color:#ffffff;"),
    if (!is.null(note)) tags$p(note, style = "margin:2px 0 0 0; color:#6c757d; font-size:12px;")
  )
}

horizon_txt <- paste0(params$holdout_weeks, "-week")
max_freq    <- max(clv$Frequency, na.rm = TRUE)

# ---- UI ---------------------------------------------------------------------
ui <- fluidPage(
  theme = bs_theme(bootswatch = "darkly"),
  titlePanel("B2B Customer Survival & CLV Decision Engine"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Filters"),
      selectInput("region", "Region", c("All Regions", "Domestic (UK)", "International")),
      sliderInput("min_freq", "Minimum number of order days", min = 1, max = max_freq, value = 1, step = 1),
      checkboxGroupInput("risk", "Churn risk (from P(Alive))", c("Low", "Medium", "High"),
                         selected = c("Low", "Medium", "High")),
      actionButton("reset", "Reset filters", class = "btn-sm btn-outline-secondary"),
      hr(),
      helpText(paste0("Churn = silent for more than ", params$gap_days,
                      " days (90th percentile of inter-purchase time). ",
                      "Risk is relative: High = lowest 20% of P(Alive), Medium = next 30%, Low = top 50%. ",
                      "Data: UCI Online Retail II, amounts in GBP."))
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Customer value & risk",
          br(),
          uiOutput("kpis"),
          plotOutput("palive_hist", height = "200px"),
          br(),
          fluidRow(
            column(8, h4(paste("Customers ranked by expected spend,", horizon_txt, "horizon"))),
            column(4, div(style = "text-align:right;",
                          downloadButton("dl_filtered", "Export filtered list", class = "btn-sm"),
                          downloadButton("dl_atrisk", "Export at-risk top-value", class = "btn-sm")))
          ),
          DTOutput("clv_table")
        ),
        tabPanel("Survival curves",
          br(),
          h4("Kaplan-Meier survival by average order value tier"),
          helpText(paste0("Time starts at day ", params$landmark_days,
                          " of the customer life. Tiers use the average order value of the first ",
                          params$landmark_days, " days.")),
          plotOutput("km_plot", height = "560px")
        ),
        tabPanel("Churn drivers (Cox)",
          br(),
          uiOutput("cox_kpis"),
          DTOutput("cox_table"),
          br(),
          helpText("Hazard ratio > 1 means a higher churn rate, < 1 a lower churn rate. ",
                   "Covariates are measured in the first days of the customer life, before follow-up starts. ",
                   "Customers are stratified by number of order days in that period (each band has its own baseline), ",
                   "because the effect of order frequency is not constant over time.")
        ),
        tabPanel("Model validation",
          br(),
          h4(paste0("Holdout test: model fitted before the last ", params$holdout_weeks,
                    " weeks, predictions compared to what happened")),
          DTOutput("val_summary"),
          br(),
          plotOutput("tracking", height = "380px"),
          br(),
          h4("Spend by predicted decile (1 = highest predicted value)"),
          DTOutput("val_deciles"),
          br(),
          h4("P(Alive) bands vs holdout behaviour"),
          DTOutput("val_calib")
        )
      )
    )
  )
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {

  observeEvent(input$reset, {
    updateSelectInput(session, "region", selected = "All Regions")
    updateSliderInput(session, "min_freq", value = 1)
    updateCheckboxGroupInput(session, "risk", selected = c("Low", "Medium", "High"))
  })

  filtered_clv <- reactive({
    df <- clv %>% filter(Frequency >= input$min_freq, Risk %in% input$risk)
    if (input$region != "All Regions") df <- df %>% filter(Region == input$region)
    df %>% arrange(desc(predicted.period.spending))
  })

  filtered_surv <- reactive({
    df <- surv %>% filter(Frequency >= input$min_freq)
    if (input$region != "All Regions") df <- df %>% filter(Region == input$region)
    df
  })

  output$kpis <- renderUI({
    df <- filtered_clv()
    n  <- nrow(df)
    sp <- sort(df$predicted.period.spending, decreasing = TRUE)   # drops NA
    total <- sum(sp)
    top_share <- if (length(sp) >= 10 && total > 0) sum(head(sp, ceiling(0.1 * length(sp)))) / total else NA

    tagList(
      fluidRow(
        column(4, kpi("Customers", format(n, big.mark = ","))),
        column(4, kpi(paste("Total expected spend,", horizon_txt), gbp(total))),
        column(4, kpi("Share of spend from top 10% of customers", pct(top_share)))
      ),
      fluidRow(
        column(4, kpi("Median expected spend per customer", gbp(median(sp)),
                      "The mean is pulled up by a few very large accounts.")),
        column(4, kpi("Average P(Alive)", if (n) pct(mean(df$PAlive, na.rm = TRUE)) else "-")),
        column(4, kpi("Share of expected spend held by high-risk customers",
                      if (n && total > 0) pct(sum(df$predicted.period.spending[df$Risk == "High"], na.rm = TRUE) / total) else "-",
                      "High risk = lowest 20% of P(Alive)."))
      )
    )
  })

  output$palive_hist <- renderPlot({
    df <- filtered_clv()
    validate(need(nrow(df) > 0, "No customers match the current filters."))
    ggplot(df, aes(PAlive)) +
      geom_histogram(bins = 40, fill = "#375a7f", colour = "#222222") +
      scale_x_continuous(labels = scales::percent) +
      labs(title = "Probability that customers are still active (P(Alive))", x = NULL, y = "Customers") +
      dark_theme
  }, bg = "#222222")

  display_tbl <- reactive({
    filtered_clv() %>%
      select(Id, Region, Frequency, Risk, ValueTier, PAlive, CET,
             predicted.mean.spending, predicted.period.spending, DaysSinceLast)
  })

  output$clv_table <- renderDT({
    datatable(
      display_tbl(),
      colnames = c("Customer ID", "Region", "Order days", "Churn risk", "Value tier", "P(Alive)",
                   paste0("Expected orders (", params$holdout_weeks, "w)"), "Expected spend per order",
                   paste0("Expected spend (", params$holdout_weeks, "w)"), "Days since last order"),
      options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE
    ) %>%
      formatCurrency(c("predicted.mean.spending", "predicted.period.spending"), currency = "£", digits = 0) %>%
      formatRound("CET", 2) %>%
      formatPercentage("PAlive", 1)
  })

  output$dl_filtered <- downloadHandler(
    filename = function() paste0("clv_filtered_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(display_tbl(), file, row.names = FALSE)
  )

  output$dl_atrisk <- downloadHandler(
    filename = function() paste0("at_risk_top_value_", Sys.Date(), ".csv"),
    content  = function(file) {
      filtered_clv() %>%
        filter(Risk %in% c("High", "Medium"), ValueTier %in% c("Top 10%", "Next 20%")) %>%
        select(Id, Region, Frequency, Risk, ValueTier, PAlive, predicted.period.spending, DaysSinceLast) %>%
        write.csv(file, row.names = FALSE)
    }
  )

  output$km_plot <- renderPlot({
    df <- filtered_surv()
    validate(need(nrow(df) >= 20, "Not enough customers match the current filters to plot survival curves."))

    common <- list(
      data = df, risk.table = TRUE,
      xlab = paste0("Days since day ", params$landmark_days, " of the customer life"),
      ylab = "Probability of remaining active",
      ggtheme = dark_theme, tables.theme = dark_theme,
      title = paste("Customer retention -", input$region)
    )

    if (length(unique(df$OrderTier)) > 1) {
      fit <- survfit(Surv(DurationDays, Churned) ~ OrderTier, data = df)
      p <- do.call(ggsurvplot, c(list(fit = fit, pval = TRUE, conf.int = FALSE,
                                      palette = c("#e63946", "#4cc9f0")), common))
    } else {
      fit <- survfit(Surv(DurationDays, Churned) ~ 1, data = df)
      p <- do.call(ggsurvplot, c(list(fit = fit, conf.int = TRUE, palette = "#4cc9f0"), common))
    }
    print(p)
  }, bg = "#222222")

  output$cox_kpis <- renderUI({
    m <- cox$meta
    fluidRow(
      column(3, kpi("Customers", format(m$n, big.mark = ","))),
      column(3, kpi("Churn events", format(m$events, big.mark = ","))),
      column(3, kpi("Concordance", sprintf("%.3f", m$concordance), sprintf("SE %.3f, within frequency bands", m$concordance_se))),
      column(3, kpi("Proportional-hazards test (p)", sprintf("%.3f", m$ph_global_p),
                    "Below 0.05: effects change over time."))
    )
  })

  output$cox_table <- renderDT({
    cox$table %>%
      mutate(Term = recode(Term,
                           LogAOV90 = "Log average order value (first days)",
                           LogFreq90 = "Log number of order days (first days)",
                           RegionInternational = "International vs UK")) %>%
      datatable(colnames = c("Variable", "Hazard ratio", "95% CI lower", "95% CI upper", "p-value"),
                options = list(dom = "t"), rownames = FALSE) %>%
      formatRound(c("HR", "Lower", "Upper"), 3) %>%
      formatSignif("p", 3)
  })

  output$val_summary <- renderDT(
    datatable(val$summary, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  )

  output$tracking <- renderPlot({
    validate(need(!is.null(val$tracking_plot), "Tracking plot not available."))
    val$tracking_plot + dark_theme
  }, bg = "#222222")

  output$val_deciles <- renderDT({
    datatable(val$deciles, options = list(dom = "t"), rownames = FALSE) %>%
      formatCurrency(c("PredictedSpend", "ActualSpend"), currency = "£", digits = 0)
  })

  output$val_calib <- renderDT({
    datatable(val$calibration, options = list(dom = "t"), rownames = FALSE) %>%
      formatPercentage(c("MeanPAlive", "ShareBoughtInHoldout"), 1) %>%
      formatRound(c("PredOrdersPerCust", "ActualOrdersPerCust"), 2)
  })
}

shinyApp(ui, server)
