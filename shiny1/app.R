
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
                   tabPanel("Introduction",
                            sidebarLayout(
                              sidebarPanel(
                                h4("This Dataset"),
                                p("The DIG (Digitalis Investigation Group) Trial was a randomized, double-blind, multicenter trial with more than 300 centers in the United States and Canada participating. The purpose of the trial was to examine the safety and efficacy of Digoxin in treating patients with congestive heart failure in sinus rhythm. Digitalis was introduced clinically more than 200 years ago and has since become a commonly prescribed medication for the treatment of heart failure; however, there was considerable uncertainty surrounding its safety and efficacy. Small trials indicated that Digoxin alleviated some of the symptoms of heart failure, prolonged exercise tolerance, and generally improved the quality of patients' lives. Unfortunately, these trials were generally small and although they did focus on the effect of treatment on patients’ relief from heart failure symptoms and quality of life, they failed to address the effect of treatment on cardiovascular outcomes. Questions about the safety of Digoxin were also a concern. Digoxin toxicity is uncommon in small trials with careful surveillance, however, the long-term effects of therapeutic levels of Digoxin were less clear.

The DIG dataset consists of baseline and outcome data from the main DIG trial. In the main trial, heart failure patients meeting the eligibility criterion and whose ejection fraction was 45% or less were randomized to receive either a placebo or digoxin. Outcomes assessed in the trial included: cardiovascular mortality, hospitalization or death from worsening heart failure, hospitalization due to other cardiovascular causes and hospitalization due to non-cardiovascular causes.

This project is organised across several pages. Beginning on page 1, there will be an exploration of treatment groups and an opportunity for users to explore the dataset in question as they please using interactive table elements.

Pages 2-x will be used for exploration of the relationships between various variables (#I'll go into this proper later).")
                                ),
                              mainPanel(
      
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
  
}

shinyApp(ui, server)
