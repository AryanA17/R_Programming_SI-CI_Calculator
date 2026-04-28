library(shiny)
library(shinydashboard)

ui <- dashboardPage(
  dashboardHeader(title = "Interest Calculator"),
  dashboardSidebar(disable = TRUE),
  dashboardBody(
    fluidRow(
      box(title = "Enter Details", status = "primary", solidHeader = TRUE, width = 5,
          numericInput("principal", "Principal Amount (₹):", value = 1000),
          numericInput("rate", "Rate (% per year):", value = 5),
          numericInput("time", "Time (Years):", value = 1),
          selectInput("type", "Interest Type:",
                      choices = c("Simple Interest", "Compound Interest")),
          conditionalPanel(
            condition = "input.type == 'Compound Interest'",
            numericInput("n", "Compounds per Year:", value = 1)
          ),
          br(),
          actionButton("calc", "Calculate", class = "btn-success btn-block")
      ),
      box(title = "Results", status = "success", solidHeader = TRUE, width = 7,
          h2(textOutput("interest")),
          h2(textOutput("total"))
      )
    )
  )
)

server <- function(input, output) {
  observeEvent(input$calc, {
    P <- input$principal
    R <- input$rate / 100
    T <- input$time
    
    if (input$type == "Simple Interest") {
      SI <- P * R * T
      total <- P + SI
      
      output$interest <- renderText({
        paste("Simple Interest: ₹", round(SI, 2))
      })
      
      output$total <- renderText({
        paste("Total Amount: ₹", round(total, 2))
      })
      
    } else {
      n <- input$n
      CI <- P * (1 + R/n)^(n*T) - P
      total <- P + CI
      
      output$interest <- renderText({
        paste("Compound Interest: ₹", round(CI, 2))
      })
      
      output$total <- renderText({
        paste("Total Amount: ₹", round(total, 2))
      })
    }
  })
}

shinyApp(ui, server)