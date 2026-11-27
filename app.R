
library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(survival)
library(survminer)
library(bslib)

statBox <- function(title, value) {
  div(
    style = "background: #2b3035; padding: 15px; border-radius: 8px; border-left: 4px solid #375a7f; border-top: 1px solid #3d4248; border-right: 1px solid #3d4248; border-bottom: 1px solid #3d4248; margin-bottom: 10px;",
    tags$p(title, style = "margin: 0; color: #adb5bd; font-size: 13px; font-weight: bold;"),
    tags$h3(value, style = "margin: 5px 0 0 0; color: #ffffff;")
  )
}

surv_df <- readRDS("data/surv_df.rds")
clv_predictions <- readRDS("data/clv_predictions.rds")

clv_enriched <- as.data.frame(clv_predictions) %>%
  mutate(Id = as.character(Id)) %>%
  left_join(
    surv_df %>%
      select(CustomerID, Region, Frequency, TotalSpend, Churned, OrderTier) %>%
      mutate(CustomerID = as.character(CustomerID)),
    by = c("Id" = "CustomerID")
  )

ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "darkly"),
  tags$head(
    tags$style(HTML("
      body, .container-fluid { background-color: #181a1d !important; color: #f8f9fa !important; }
      .well { background-color: #212529 !important; border-color: #343a40 !important; color: #f8f9fa !important; }
      .dataTables_wrapper, .dataTables_length label, .dataTables_filter label, .dataTables_info, .paginate_button {
        color: #f8f9fa !important;
      }
      .dataTables_filter input, .dataTables_length select {
        background-color: #2b3035 !important;
        color: #f8f9fa !important;
        border: 1px solid #495057 !important;
      }
      table.dataTable,
      table.dataTable thead th,
      table.dataTable tbody tr,
      table.dataTable tbody tr.odd,
      table.dataTable tbody tr.even,
      table.dataTable tbody td {
        background-color: #212529 !important;
        color: #f8f9fa !important;
        border-color: #343a40 !important;
      }
      table.dataTable tbody tr.odd td {
        background-color: #212529 !important;
        color: #f8f9fa !important;
      }
      table.dataTable tbody tr.even td {
        background-color: #262b30 !important;
        color: #f8f9fa !important;
      }
      table.dataTable tbody tr:hover td {
        background-color: #32383e !important;
        color: #ffffff !important;
      }
    "))
  ),
  titlePanel("B2B Customer Survival & CLV Decision Engine"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Navigation & Filters"),
      hr(),
      selectInput(
        "region_filter",
        "Filter by Region:",
        choices = c("All Regions", "Domestic (UK)", "International")
      ),
      sliderInput(
        "min_freq",
        "Minimum Order Frequency:",
        min = 1,
        max = max(surv_df$Frequency, na.rm = TRUE),
        value = 1,
        step = 1
      ),
      actionButton("reset_filters", "Reset Filters", class = "btn-sm btn-secondary"),
      hr(),
      helpText("Engineered for B2B Wholesale Analytics (UCI Online Retail II dataset).")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel(
          "Customer CLV & Retention",
          br(),
          uiOutput("kpi_row"),
          br(),
          h3("Top Predicted Customer Lifetime Value (26-Week Horizon)"),
          DTOutput("clv_table")
        ),
        tabPanel(
          "Survival & Churn Curves",
          br(),
          h3("Kaplan-Meier Survival Curves by Order Tier (147-Day Churn Threshold)"),
          plotOutput("survival_plot", height = "520px")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$reset_filters, {
    updateSelectInput(session, "region_filter", selected = "All Regions")
    updateSliderInput(session, "min_freq", value = 1)
  })

  filtered_clv <- reactive({
    df <- clv_enriched %>%
      filter(!is.na(Frequency), Frequency >= input$min_freq)

    if (input$region_filter != "All Regions") {
      df <- df %>% filter(Region == input$region_filter)
    }

    df %>% dplyr::arrange(desc(predicted.period.spending))
  })

  filtered_surv <- reactive({
    df <- surv_df %>%
      filter(Frequency >= input$min_freq)

    if (input$region_filter != "All Regions") {
      df <- df %>% filter(Region == input$region_filter)
    }

    df
  })

  output$kpi_row <- renderUI({
    df <- filtered_clv()
    n_cust <- nrow(df)
    avg_spend <- if (n_cust > 0) mean(df$predicted.period.spending, na.rm = TRUE) else 0
    avg_alive <- if (n_cust > 0) mean(df$PAlive, na.rm = TRUE) * 100 else 0

    fluidRow(
      column(4, statBox("Total Customers Modeled", formatC(n_cust, format = "d", big.mark = ","))),
      column(4, statBox("Avg 26-Wk Expected Spend", paste0("$", format(round(avg_spend, 2), nsmall = 2, big.mark = ",")))),
      column(4, statBox("Avg P(Alive) Probability", paste0(round(avg_alive, 1), "%")))
    )
  })

  output$clv_table <- renderDT({
    filtered_clv() %>%
      select(
        Id, Region, Frequency,
        predicted.mean.spending, predicted.period.spending, CET, PAlive
      ) %>%
      mutate(
        predicted.mean.spending = round(predicted.mean.spending, 2),
        predicted.period.spending = round(predicted.period.spending, 2),
        CET = round(CET, 2),
        PAlive = round(PAlive, 3)
      ) %>%
      datatable(
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE,
        class = "display nowrap compact"
      )
  })

  output$survival_plot <- renderPlot({
    df <- filtered_surv()
    validate(need(nrow(df) >= 5, "Not enough customers match the current filter criteria to plot survival curves."))

    dark_ggtheme <- theme_minimal() +
      theme(
        plot.background = element_rect(fill = "#181a1d", color = NA),
        panel.background = element_rect(fill = "#212529", color = NA),
        panel.grid.major = element_line(color = "#343a40"),
        panel.grid.minor = element_line(color = "#2b3035"),
        text = element_text(color = "#f8f9fa"),
        axis.text = element_text(color = "#ced4da"),
        legend.background = element_rect(fill = "#181a1d", color = NA),
        legend.text = element_text(color = "#f8f9fa")
      )

    if (length(unique(df$OrderTier)) > 1) {
      km_fit <- survfit(Surv(DurationDays, Churned) ~ OrderTier, data = df)
      ggsurvplot(
        km_fit,
        data = df,
        pval = TRUE,
        pval.col = "#ffffff",
        conf.int = FALSE,
        risk.table = FALSE,
        palette = c("#ff6b6b", "#4dabf7"),
        title = paste("B2B Customer Retention —", input$region_filter, "(Min Freq:", input$min_freq, ")"),
        xlab = "Customer Lifespan (Days)",
        ylab = "Probability of Remaining Active",
        ggtheme = dark_ggtheme
      )$plot
    } else {
      km_fit <- survfit(Surv(DurationDays, Churned) ~ 1, data = df)
      ggsurvplot(
        km_fit,
        data = df,
        conf.int = TRUE,
        risk.table = FALSE,
        palette = "#4dabf7",
        title = paste("B2B Customer Retention —", input$region_filter, "(Min Freq:", input$min_freq, ")"),
        xlab = "Customer Lifespan (Days)",
        ylab = "Probability of Remaining Active",
        ggtheme = dark_ggtheme
      )$plot
    }
  }, bg = "#181a1d")
}

shinyApp(ui = ui, server = server)

