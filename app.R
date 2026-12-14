library(shiny)
library(data.table)

mod_table <- read.csv("outputs/model_comparison.csv")
imp_table <- read.csv("outputs/behavioral_importance.csv")
alerts_dt <- as.data.table(readRDS("outputs/top_test_alerts.rds"))

ui <- navbarPage(
  title = "LANL Lateral Movement ML Analyzer (ICSA9PR4)",
  
  # TAB 1: Overview & EDA
  tabPanel("1. Network Overview",
           fluidRow(
             column(3, wellPanel(h4("Raw Window Rows"), h3("26,316,913"), p("36-hour LANL slice"))),
             column(3, wellPanel(h4("Human Logins"), h3("8,893,655"), p("66.2% system noise removed"))),
             column(3, wellPanel(h4("Red-Team Attacks"), h3("25"), p("0.00028% extreme imbalance"))),
             column(3, wellPanel(h4("Best PR-AUC"), h3("0.4866"), p("Random Forest (87.5% Top-50 Recall)")))
           ),
           fluidRow(
             column(6, imageOutput("eda_imbalance", height = "auto")),
             column(6, imageOutput("eda_logon", height = "auto"))
           )
  ),
  
  # TAB 2: Model Results & Behavioral Indicators
  tabPanel("2. Model Results & Indicators",
           h3("Model Comparison on Unseen Future Logins (12,599 rows | 8 attacks)"),
           tableOutput("tbl_models"),
           br(),
           fluidRow(
             column(12, imageOutput("img_imp", height = "auto"))
           ),
           br(),
           h4("Behavioral Feature Importance Ranking"),
           tableOutput("tbl_imp")
  ),
  
  # TAB 3: Live Interactive Alert Inspector
  tabPanel("3. Live Alert Inspector",
           sidebarLayout(
             sidebarPanel(
               h4("SOC Alert Controls"),
               sliderInput("thresh", "Random Forest Risk Threshold:",
                           min = 0.01, max = 0.99, value = 0.25, step = 0.01),
               checkboxInput("only_attacks", "Show Confirmed Red-Team Attacks Only", value = FALSE),
               hr(),
               h4("Threshold Summary"),
               textOutput("alert_summary"),
               br(),
               p("Analyst Note: Lowering the threshold catches more attacks (higher Recall) while increasing the number of alerts to review.")
             ),
             mainPanel(
               h3("Top Flagged Authentication Events (Unseen Test Window)"),
               tableOutput("tbl_alerts")
             )
           )
  )
)

server <- function(input, output, session) {
  show_png <- function(path) {
    renderImage({
      list(src = path, contentType = "image/png", width = "100%")
    }, deleteFile = FALSE)
  }
  
  output$eda_imbalance <- show_png("outputs/01_class_imbalance.png")
  output$eda_logon     <- show_png("outputs/03_logon_types.png")
  output$img_imp       <- show_png("outputs/07_feature_importance.png")
  
  output$tbl_models <- renderTable(
    mod_table[, c("Model", "PR_AUC", "ROC_AUC", "Best_F1", "Recall_Top50")],
    digits = 4
  )
  output$tbl_imp    <- renderTable(imp_table, digits = 6)
  
  filtered_alerts <- reactive({
    dt <- alerts_dt[rf_risk >= input$thresh]
    if (input$only_attacks) {
      dt <- dt[is_lateral == 1L]
    }
    dt[, .(
      Time_Sec = time,
      User = src_user,
      Source_PC = src_comp,
      Dest_PC = dst_comp,
      Logon = ifelse(is.na(logon_type), "Unknown", logon_type),
      User_1h_Logins = user_hour_logins,
      User_1h_Hosts = user_hour_unique_dst,
      Dest_1h_Users = dst_hour_unique_users,
      Risk_Score = rf_risk,
      Actual_Attack = ifelse(is_lateral == 1L, "YES (Red-Team)", "Normal")
    )]
  })
  
  output$alert_summary <- renderText({
    dt <- alerts_dt[rf_risk >= input$thresh]
    n_flagged <- nrow(dt)
    n_caught  <- sum(dt$is_lateral == 1L)
    paste0("Flagged Alerts: ", n_flagged, " | Real Attacks Caught: ", n_caught, " / 8")
  })
  
  output$tbl_alerts <- renderTable({
    head(filtered_alerts(), 50)
  }, digits = 4)
}

shinyApp(ui = ui, server = server)