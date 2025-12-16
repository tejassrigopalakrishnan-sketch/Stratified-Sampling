# ================================
# Stratified Sampling – Shiny App
# Sample Size Estimation for Mean
# ================================

library(shiny)
library(ggplot2)
library(tidyr)

ui <- fluidPage(
  
  titlePanel("Sample Size Estimation – Stratified Sampling"),
  
  sidebarLayout(
    sidebarPanel(
      
      numericInput("B", "Permissible Sampling Bias (B)", 
                   value = 1.5, min = 0.1, step = 0.1),
      
      textInput("Nh", "Population size per stratum (Nh)", 
                value = "400,350,250"),
      textInput("Sh", "Std deviation per stratum (Sh)", 
                value = "10,15,20"),
      textInput("Ch", "Cost per unit (Ch)", 
                value = "5,8,10"),
      textInput("Th", "Time per unit (Th)", 
                value = "2,3,4"),
      
      actionButton("calc", "Compute Sample Size")
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel(
          "Total Sample Size",
          plotOutput("totalPlot", height = "400px"),
          br(),
          tableOutput("totalTable")
        ),
        
        tabPanel(
          "Stratum-wise Allocation",
          plotOutput("stratumPlot", height = "400px")
        )
      )
    )
  )
)

server <- function(input, output) {
  
  data_calc <- eventReactive(input$calc, {
    
    Nh <- as.numeric(strsplit(input$Nh, ",")[[1]])
    Sh <- as.numeric(strsplit(input$Sh, ",")[[1]])
    Ch <- as.numeric(strsplit(input$Ch, ",")[[1]])
    Th <- as.numeric(strsplit(input$Th, ",")[[1]])
    
    B <- input$B
    N <- sum(Nh)
    Wh <- Nh / N
    
    # Proportional Allocation
    n_prop <- sum(Wh * Sh^2) / B^2
    nh_prop <- n_prop * Wh
    
    # Neyman Allocation
    n_neyman <- (sum(Wh * Sh))^2 / B^2
    nh_neyman <- n_neyman * (Nh * Sh) / sum(Nh * Sh)
    
    # Optimised Allocation (Cost)
    n_opt_cost <- (sum(Wh * Sh * sqrt(Ch)))^2 / B^2
    nh_opt_cost <- n_opt_cost * (Nh * Sh / sqrt(Ch)) /
      sum(Nh * Sh / sqrt(Ch))
    
    # Optimised Allocation (Time)
    n_opt_time <- (sum(Wh * Sh * sqrt(Th)))^2 / B^2
    nh_opt_time <- n_opt_time * (Nh * Sh / sqrt(Th)) /
      sum(Nh * Sh / sqrt(Th))
    
    list(
      total = data.frame(
        Method = c("Proportional", "Neyman",
                   "Optimised (Cost)", "Optimised (Time)"),
        SampleSize = round(c(n_prop, n_neyman,
                             n_opt_cost, n_opt_time), 2)
      ),
      
      strata = data.frame(
        Stratum = factor(seq_along(Nh)),
        Proportional = round(nh_prop, 2),
        Neyman = round(nh_neyman, 2),
        Optimised_Cost = round(nh_opt_cost, 2),
        Optimised_Time = round(nh_opt_time, 2)
      )
    )
  })
  
  output$totalTable <- renderTable({
    req(data_calc())
    data_calc()$total
  })
  
  output$totalPlot <- renderPlot({
    req(data_calc())
    
    ggplot(data_calc()$total,
           aes(x = Method, y = SampleSize, fill = Method)) +
      geom_col() +
      labs(title = "Total Sample Size Comparison",
           y = "Required Sample Size", x = "") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$stratumPlot <- renderPlot({
    req(data_calc())
    
    df_long <- pivot_longer(
      data_calc()$strata,
      cols = -Stratum,
      names_to = "Method",
      values_to = "SampleSize"
    )
    
    ggplot(df_long,
           aes(x = Stratum, y = SampleSize, fill = Method)) +
      geom_col(position = "dodge") +
      labs(title = "Stratum-wise Sample Allocation",
           y = "Sample Size") +
      theme_minimal()
  })
}

shinyApp(ui, server)
