# app.R — ultra-minimal D:A:D risk calculator (Shinylive-friendly)
library(shiny)
library(shinydashboard)

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "CVD Risk Estimator"),
  dashboardSidebar(
    width = 300,
    h4("Risk Inputs"),
    radioButtons("sex", "Sex", choices = c("Male" = 1, "Female" = 0), inline = TRUE, selected = 1),
    radioButtons("smk", "Smoking", choices = c("Current","Ex","Never"), inline = TRUE, selected = "Never"),
    selectInput("diab", "Diabetes", choices = c("No" = 0, "Yes" = 1), selected = 0),
    selectInput("famhx", "Family history", choices = c("No" = 0, "Yes" = 1), selected = 0),
    numericInput("age",   "Age (years)",         value = 50,  min = 18,  step = 1),
    numericInput("sysbp", "Systolic BP (mmHg)",  value = 120, min = 80,  step = 1),
    numericInput("tc",    "Total Chol (mmol/L)", value = 5.0, min = 1,   step = 0.1),
    numericInput("hdl",   "HDL Chol (mmol/L)",   value = 1.2, min = 0.4, step = 0.1),
    numericInput("cd4",   "CD4 (cells/μL)",      value = 500, min = 1,   step = 1)
  ),
  dashboardBody(
    fluidRow(
      box(width = 12, title = "Predicted Risk", solidHeader = TRUE,
          valueBoxOutput("risk_box", width = 12),
          br(),
          textOutput("risk_text"),
          br(),
          p("Uses terms: age, sex, diabetes, family history, smoking (current/ex), total & HDL cholesterol, systolic BP, and CD4 (log2).")
      )
    )
  )
)

server <- function(input, output, session) {

  output$risk_box <- renderValueBox({
    age      <- as.numeric(input$age)
    sex      <- as.numeric(input$sex)
    diab     <- as.numeric(input$diab)
    famhx    <- as.numeric(input$famhx)
    smk_curr <- if (identical(input$smk, "Current")) 1 else 0
    smk_ex   <- if (identical(input$smk, "Ex")) 1 else 0
    totchol  <- as.numeric(input$tc)
    hdl      <- as.numeric(input$hdl)
    sysbp    <- as.numeric(input$sysbp)
    cd4      <- as.numeric(input$cd4)

    linpred <- (3.1777 * log(age) +
                0.343856 * (1 - sex) +
                0.7311945 * diab +
                0.329772  * famhx +
                0.8157995 * smk_curr +
                0.2394822 * smk_ex +
                1.0925460 * log(totchol) -
                0.5194359 * log(hdl) +
                1.517874  * log(sysbp) -
                0.1137227 * log(cd4, base = 2)) - 20.48298

    risk <- 1 - (0.9853 ^ exp(linpred))
    if (risk < 0) risk <- 0
    if (risk > 0.999) risk <- 0.999

    pct <- round(100 * risk, 1)
    col <- if (pct >= 20) "red" else if (pct >= 10) "yellow" else "green"
    valueBox(paste0(pct, "%"), subtitle = "Predicted risk", color = col, icon = icon("percent"))
  })

  output$risk_text <- renderText({
    age      <- as.numeric(input$age)
    sex      <- as.numeric(input$sex)
    diab     <- as.numeric(input$diab)
    famhx    <- as.numeric(input$famhx)
    smk_curr <- if (identical(input$smk, "Current")) 1 else 0
    smk_ex   <- if (identical(input$smk, "Ex")) 1 else 0
    totchol  <- as.numeric(input$tc)
    hdl      <- as.numeric(input$hdl)
    sysbp    <- as.numeric(input$sysbp)
    cd4      <- as.numeric(input$cd4)

    linpred <- (3.1777 * log(age) +
                0.343856 * (1 - sex) +
                0.7311945 * diab +
                0.329772  * famhx +
                0.8157995 * smk_curr +
                0.2394822 * smk_ex +
                1.0925460 * log(totchol) -
                0.5194359 * log(hdl) +
                1.517874  * log(sysbp) -
                0.1137227 * log(cd4, base = 2)) - 20.48298

    risk <- 1 - (0.9853 ^ exp(linpred))
    if (risk < 0) risk <- 0
    if (risk > 0.999) risk <- 0.999

    pct <- round(100 * risk, 1)
    if (pct >= 20) {
      "Interpretation: High risk (≥20%). Consider intensive management."
    } else if (pct >= 10) {
      "Interpretation: Moderate risk (10–19%). Consider risk reduction."
    } else {
      "Interpretation: Lower risk (<10%). Maintain healthy lifestyle."
    }
  })
}

shinyApp(ui, server)
