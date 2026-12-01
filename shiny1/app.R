
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
install.packages("shinydashboard")
install.packages("shinythemes")
install.packages("DT")
library(shinydashboard)
library(shinythemes)
library(DT)
library(ggplot2)
library(shiny)

DIG.df <- read.csv("DIG.csv")

ui <- navbarPage("DIG.df Exploration", theme = shinytheme("flatly"),
                   tabPanel("Introduction",
                            sidebarLayout(
                              sidebarPanel(
                                tags$div(
                                  style = "padding: 15px; color: black;",
                                  
                                  h4("Introduction"),
                                  
                                  tags$p(
                                    "This dashboard provides an interactive exploration of the DIG.df dataset. ",
                                    "It allows users to perform univariate and multivariate analyses ",
                                    "to better understand the relationships and distributions within the data.",
                                    "Feel free to explore the values of different variables in the raw dataset in this tab."
                                  )
                                )),
                              mainPanel(h2("DIG.df Dataset Output"),
                                        DT::DTOutput("dataset")
                              )
                              
      
      )
    ),

  
  tabPanel("Univariate Analysis",
           sidebarLayout(
             sidebarPanel(
               h3("Variable Selection"),
               selectInput(
                 "uni_var",
                 "Choose a variable:",
                 choices = names(DIG.df)
               )
               
             ),
             mainPanel(
               h2("Statistics"),
               tableOutput("uni_summary"),
               
               br(),
               
               h3("Distribution"),
               plotOutput("uni_plot", height = "400px")
             )
           )
  ),
  
  tabPanel("Multivariate Analysis",
           sidebarLayout(
             sidebarPanel(
               sliderInput("slider1", label = h3("Slider"), min = 0, 
                           max = 100, value = 50)
             ),
             mainPanel(
               h2("Multivariate Analysis")
             )
           )
  )
  )

  
server <- function(input, output) {
  output$dataset <- DT::renderDT({
    DT::datatable(
    DIG.df,
    filter = "top",
    options = list(
      pageLength = 10,
      dom = "ltip"
    )
    )
  })
  server <- function(input, output) {
    
    # Get selected variable
    selected_variable <- reactive({
      
      req(input$uni_var)
      
      DIG.df[[input$uni_var]]
      
    })
    
    
    # Descriptive statistics
    output$uni_summary <- renderTable({
      
      x <- selected_variable()
      
      if (is.numeric(x)) {
        
        data.frame(
          Statistic = c(
            "Observations",
            "Missing Values",
            "Mean",
            "Median",
            "Standard Deviation",
            "Minimum",
            "Maximum"
          ),
          
          Value = c(
            sum(!is.na(x)),
            sum(is.na(x)),
            mean(x, na.rm = TRUE),
            median(x, na.rm = TRUE),
            sd(x, na.rm = TRUE),
            min(x, na.rm = TRUE),
            max(x, na.rm = TRUE)
          )
        )
        
      } else {
        
        counts <- as.data.frame(
          table(x, useNA = "ifany")
        )
        
        names(counts) <- c("Category", "Frequency")
        
        counts$Percentage <- round(
          100 * counts$Frequency / sum(counts$Frequency),
          2
        )
        
        counts
        
      }
      
    })
    
    
    # Distribution plot
    output$uni_plot <- renderPlot({
      
      x <- selected_variable()
      
      if (is.numeric(x)) {
        
        ggplot(
          data.frame(value = x),
          aes(x = value)
        ) +
          geom_histogram(
            fill = "#18BC9C",
            colour = "white",
            bins = 30
          ) +
          theme_minimal() +
          labs(
            title = paste("Distribution of", input$uni_var),
            x = input$uni_var,
            y = "Frequency"
          )
        
      } else {
        
        plot_data <- as.data.frame(
          table(x, useNA = "ifany")
        )
        
        names(plot_data) <- c("Category", "Frequency")
        
        ggplot(
          plot_data,
          aes(x = Category, y = Frequency)
        ) +
          geom_col(fill = "#18BC9C") +
          theme_minimal() +
          labs(
            title = paste("Distribution of", input$uni_var),
            x = input$uni_var,
            y = "Frequency"
          ) +
          theme(
            axis.text.x = element_text(
              angle = 45,
              hjust = 1
            )
          )
        
      }
      
    })
    
  }}

shinyApp(ui, server)

