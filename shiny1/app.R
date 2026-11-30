
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#
install.packages("shinydashboard")
install.packages("shinythemes")
library(shinydashboard)
library(shinythemes)

ui <- navbarPage("DIG.df Exploration", theme = shinytheme("flatly"),
                   tabPanel("Tab1",
                            sidebarLayout(
                              sidebarPanel(
                                menuItem("Introduction", tabName = "dashboard", icon = icon("dashboard")),
                                menuItem("Univariate Analysis", tabName = "tab1", icon = icon("th")),
                                menuItem("Multivariate Analysis", tabName = "tab2", icon = icon("th"))
                                ),
                              mainPanel(
                                h2("Hello")
      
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
  )
  )

  
server <- function(input, output) {
  
}

shinyApp(ui, server)
