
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

  
  tabPanel("Tab 2",
           sidebarLayout(
             sidebarPanel(
               sliderInput("slider1", label = h3("Slider"), min = 0, 
                           max = 100, value = 50)
             ),
             mainPanel(
               h2("text tab2")
             )
           )
  ),
  
  tabPanel("Tab 3 ",
           sidebarLayout(
             sidebarPanel(
               sliderInput("slider1", label = h3("Slider"), min = 0, 
                           max = 100, value = 50)
             ),
             mainPanel(
               h2("text tab2")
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
}

shinyApp(ui, server)

