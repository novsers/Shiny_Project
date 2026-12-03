
#Hello, welcome.
#Firstly, we'll get the packages we need, read in our data, and rename some levels.

library(shinydashboard)
library(shinythemes)
library(DT)
library(ggplot2)
library(shiny)
library(plotly)
library(bslib)
library(tools)

DIG.df <- read.csv("DIG.csv")
DIG.df$ID <- as.character(DIG.df$ID)

DIG.df$SEX <- factor(DIG.df$SEX,
                     levels = c(1, 2),
                     labels = c("Male", "Female"))

DIG.df$TRTMT <- factor(DIG.df$TRTMT,
                       levels = c(0, 1),
                       labels = c("Placebo", "Treatment"))

DIG.df$HYPERTEN <- factor(DIG.df$HYPERTEN,
                          levels = c(0, 1),
                          labels = c("No History", "History"))

DIG.df$CVD <- factor(DIG.df$CVD,
                     levels = c(0, 1),
                     labels = c("No CVD Visits", "CVD Visit(s)"))

DIG.df$WHF <- factor(DIG.df$WHF,
                     levels = c(0, 1),
                     labels = c("No WHF Visits", "WHF Visit(s)"))

DIG.df$DIG <- factor(DIG.df$DIG,
                     levels = c(0, 1),
                     labels = c("No DIG Visits", "DIG Visit(s)"))

DIG.df$HOSP <- factor(DIG.df$HOSP,
                      levels = c(0, 1),
                      labels = c("No HOSP Visits", "HOSP Visit(s)"))

DIG.df$DEATH <- factor(DIG.df$DEATH,
                       levels = c(0, 1),
                       labels = c("Alive", "Deceased"))

DIG.df$RACE <- factor(DIG.df$RACE,
                     levels = c(1, 2),
                     labels = c("White", "Non-white"))

DIG.df$DIABETES <- factor(DIG.df$DIABETES,
                      levels = c(0, 1),
                      labels = c("No History", "History"))

DIG.df$FUNCTCLS <- factor(DIG.df$FUNCTCLS,
                      levels = c(1, 2, 3, 4),
                      labels = c("Class 1", "Class 2", "Class 3", "Class 4"))


#Now, we get started on the actual ui.
#First, we work on the ui for the intro tab.

ui <- navbarPage("DIG.df Exploration", theme = bs_theme(preset = "flatly"),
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


#Then, we work on the ui for the univariate analysis tab.

  tabPanel("Univariate Analysis",
           sidebarLayout(
             sidebarPanel(
               h3("Variable Selection"),
               # Tab 2
               selectInput(
                 "uni_var",
                 "Choose a variable:",
                 choices = setdiff(names(DIG.df), "ID")
               )
               
             ),
             mainPanel(
               
               
               br(),
               
               
               tabsetPanel(
                 tabPanel("Summary Statistics", h2("Statistical Summary"),
                          tableOutput("uni_summary")),
                 tabPanel("Plot", h3("Plot"),
                          plotlyOutput("uni_plot", height = "400px"),))
             )
           )
  ),
  

#And finally, the ui for the multivariate analysis tab:

  tabPanel("Multivariate Analysis",
           sidebarLayout(
             sidebarPanel(
               h3("Variable Selection"),
               selectInput(
                 "multi_x",
                 "Choose X variable:",
                 choices = setdiff(names(DIG.df), "ID"),
                 selected = "AGE"
               ),
               selectInput(
                 "multi_y",
                 "Choose Y variable:",
                 choices = setdiff(names(DIG.df), "ID"),
                 selected = "EJF_PER"
               ),
               selectInput(
                 "multi_group",
                 "Group by (optional):",
                 choices = c("None", "TRTMT", "SEX", "RACE", "DEATH", "HOSP", "HYPERTEN", "DIABETES", "FUNCTCLS"),
                 selected = "TRTMT"
               )
               
             ),
             mainPanel(
               
               
               br(),
               
               tabsetPanel(
                            tabPanel("Summary Statistics", h2("Statistical Summary"),
                                     tableOutput("multi_summary")),
                            tabPanel("Plot", h3("Plot"),
                                     plotlyOutput("multi_plot", height = "450px")))
             )
           )
  )
  )

#Now we move on to the server

server <- function(input, output) {

  #tab 1 raw dataset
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

    #tab 2 univariate analysis
    selected_variable <- reactive({
      
      req(input$uni_var)
      
      DIG.df[[input$uni_var]]
      
    })
  
    
    #tab 3 multivariate analysis
    multi_data <- reactive({
      
      req(input$multi_x, input$multi_y)
      
      cols <- c(input$multi_x, input$multi_y)
      
      if (input$multi_group != "None") {
        cols <- unique(c(cols, input$multi_group))
      }
      
      df_sub <- na.omit(DIG.df[, cols, drop = FALSE])
      
      out <- data.frame(
        x = df_sub[[input$multi_x]],
        y = df_sub[[input$multi_y]]
      )
      
      if (input$multi_group != "None") {
        out$grp <- as.factor(df_sub[[input$multi_group]])
      }
      
      out
      
    })
    
    
    #multivariate summary stats
    output$multi_summary <- renderTable({
      
      df_stat <- multi_data()
      
      x_cat <- length(unique(df_stat$x)) <= 10
      y_cat <- length(unique(df_stat$y)) <= 10
      
      if (!x_cat && !y_cat) {
        
        ct <- cor.test(df_stat$x, df_stat$y, method = "pearson")
        lm_fit <- summary(lm(y ~ x, data = df_stat))
        
        data.frame(
          Statistic = c(
            "Complete Observations",
            "Pearson Correlation (r)",
            "p-value",
            "Linear Model R-squared"
          ),
          
          Value = c(
            nrow(df_stat),
            round(ct$estimate, 4),
            signif(ct$p.value, 4),
            round(lm_fit$r.squared, 4)
          )
        )
        
      } else if (x_cat && !y_cat) {
        
        aov_res <- summary(aov(y ~ as.factor(x), data = df_stat))[[1]]
        
        data.frame(
          Statistic = c(
            "Test",
            "Complete Observations",
            "F-statistic",
            "p-value"
          ),
          
          Value = c(
            "One-Way ANOVA",
            nrow(df_stat),
            round(aov_res$`F value`[1], 4),
            signif(aov_res$`Pr(>F)`[1], 4)
          )
        )
        
      } else if (!x_cat && y_cat) {
        
        aov_res <- summary(aov(x ~ as.factor(y), data = df_stat))[[1]]
        
        data.frame(
          Statistic = c(
            "Test",
            "Complete Observations",
            "F-statistic",
            "p-value"
          ),
          
          Value = c(
            "One-Way ANOVA",
            nrow(df_stat),
            round(aov_res$`F value`[1], 4),
            signif(aov_res$`Pr(>F)`[1], 4)
          )
        )
        
      } else {
        
        chi <- suppressWarnings(chisq.test(table(df_stat$x, df_stat$y)))
        
        data.frame(
          Statistic = c(
            "Test",
            "Complete Observations",
            "Chi-Squared Statistic",
            "p-value"
          ),
          
          Value = c(
            "Chi-Squared Test",
            nrow(df_stat),
            round(chi$statistic, 4),
            signif(chi$p.value, 4)
          )
        )
        
      }
      
    })
    
    
    #multivariate plot
    output$multi_plot <- renderPlotly({
      df_plot <- multi_data()
      req(nrow(df_plot) > 0)
      
      is_cat <- function(v) is.factor(v) || is.character(v) || length(unique(v)) <= 10
      x_cat <- is_cat(df_plot$x)
      y_cat <- is_cat(df_plot$y)
      has_grp <- !is.null(df_plot$grp)
      
      if (!x_cat && !y_cat) {
        if (has_grp) {
          p <- plot_ly(
            df_plot,
            x = ~x,
            y = ~y,
            color = ~grp,
            type = "scatter",
            mode = "markers",
            marker = list(opacity = 0.5)
          )
          
          for (lvl in levels(df_plot$grp)) {
            sub_df <- df_plot[df_plot$grp == lvl, ]
            if (nrow(sub_df) >= 2 && length(unique(sub_df$x)) >= 2) {
              fit <- lm(y ~ x, data = sub_df)
              x_rng <- range(sub_df$x)
              y_hat <- predict(fit, newdata = data.frame(x = x_rng))
              p <- p %>% add_lines(
                x = x_rng,
                y = y_hat,
                name = paste(lvl, "(fit)"),
                inherit = FALSE
              )
            }
          }
          
          p %>% layout(
            title = paste(input$multi_y, "vs", input$multi_x),
            xaxis = list(title = input$multi_x),
            yaxis = list(title = input$multi_y),
            legend = list(title = list(text = input$multi_group))
          )
        } else {
          fit <- lm(y ~ x, data = df_plot)
          x_rng <- range(df_plot$x)
          y_hat <- predict(fit, newdata = data.frame(x = x_rng))
          
          plot_ly(
            df_plot,
            x = ~x,
            y = ~y,
            type = "scatter",
            mode = "markers",
            name = "Data",
            marker = list(color = "#18BC9C", opacity = 0.5)
          ) %>%
            add_lines(
              x = x_rng,
              y = y_hat,
              name = "Linear Fit",
              line = list(color = "black"),
              inherit = FALSE
            ) %>%
            layout(
              title = paste(input$multi_y, "vs", input$multi_x),
              xaxis = list(title = input$multi_x),
              yaxis = list(title = input$multi_y)
            )
        }
        
      } else if (x_cat && !y_cat) {
        df_plot$x <- as.factor(df_plot$x)
        
        if (has_grp) {
          plot_ly(
            df_plot,
            x = ~x,
            y = ~y,
            color = ~grp,
            type = "box"
          ) %>%
            layout(
              boxmode = "group",
              title = paste(input$multi_y, "by", input$multi_x),
              xaxis = list(title = input$multi_x),
              yaxis = list(title = input$multi_y),
              legend = list(title = list(text = input$multi_group))
            )
        } else {
          plot_ly(
            df_plot,
            x = ~x,
            y = ~y,
            type = "box",
            fillcolor = "#18BC9C",
            line = list(color = "#128F76")
          ) %>%
            layout(
              title = paste(input$multi_y, "by", input$multi_x),
              xaxis = list(title = input$multi_x),
              yaxis = list(title = input$multi_y)
            )
        }
        
      } else if (!x_cat && y_cat) {
        df_plot$y <- as.factor(df_plot$y)
        
        if (has_grp) {
          plot_ly(
            df_plot,
            x = ~x,
            y = ~y,
            color = ~grp,
            type = "box",
            orientation = "h"
          ) %>%
            layout(
              boxmode = "group",
              title = paste(input$multi_x, "by", input$multi_y),
              xaxis = list(title = input$multi_x),
              yaxis = list(title = input$multi_y),
              legend = list(title = list(text = input$multi_group))
            )
        } else {
          plot_ly(
            df_plot,
            x = ~x,
            y = ~y,
            type = "box",
            orientation = "h",
            fillcolor = "#18BC9C",
            line = list(color = "#128F76")
          ) %>%
            layout(
              title = paste(input$multi_x, "by", input$multi_y),
              xaxis = list(title = input$multi_x),
              yaxis = list(title = input$multi_y)
            )
        }
        
      } else {
        df_plot$x <- as.factor(df_plot$x)
        df_plot$y <- as.factor(df_plot$y)
        
        make_prop_bar <- function(d, show_leg = TRUE, subtitle = NULL) {
          tab <- as.data.frame(prop.table(table(x = d$x, y = d$y), margin = 1))
          names(tab) <- c("x", "y", "prop")
          tab$prop[is.nan(tab$prop)] <- 0
          
          p <- plot_ly(
            tab,
            x = ~x,
            y = ~prop,
            color = ~y,
            type = "bar",
            showlegend = show_leg
          ) %>%
            layout(
              barmode = "stack",
              xaxis = list(title = if (is.null(subtitle)) input$multi_x else paste0(input$multi_x, " (", subtitle, ")")),
              yaxis = list(title = "Proportion", tickformat = ".0%")
            )
          p
        }
        
        if (has_grp && input$multi_group != input$multi_x && input$multi_group != input$multi_y) {
          lvls <- levels(df_plot$grp)
          plots <- lapply(seq_along(lvls), function(i) {
            sub_df <- df_plot[df_plot$grp == lvls[i], ]
            make_prop_bar(sub_df, show_leg = (i == 1), subtitle = lvls[i])
          })
          
          subplot(plots, shareY = TRUE, titleX = TRUE) %>%
            layout(
              title = paste("Proportion of", input$multi_y, "by", input$multi_x, "faceted by", input$multi_group),
              legend = list(title = list(text = input$multi_y))
            )
        } else {
          make_prop_bar(df_plot) %>%
            layout(
              title = paste("Proportion of", input$multi_y, "by", input$multi_x),
              legend = list(title = list(text = input$multi_y))
            )
        }
      }
    })
    
    
    
    #summary stats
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
    
    
    #plot
    output$uni_plot <- renderPlotly({
      x <- selected_variable()
      
      if (is.numeric(x)) {
        x_clean <- x[!is.na(x)]
        
        plot_ly(
          x = ~x_clean,
          type = "histogram",
          nbinsx = 30,
          marker = list(
            color = "#18BC9C",
            line = list(color = "white", width = 1)
          ),
          hovertemplate = paste0(
            input$uni_var, ": %{x}<br>",
            "Frequency: %{y}<extra></extra>"
          )
        ) %>%
          layout(
            title = paste("Distribution of", input$uni_var),
            xaxis = list(title = input$uni_var),
            yaxis = list(title = "Frequency")
          )
        
      } else {
        plot_data <- as.data.frame(table(x, useNA = "ifany"))
        names(plot_data) <- c("Category", "Frequency")
        plot_data$Category <- ifelse(
          is.na(plot_data$Category),
          "Missing",
          as.character(plot_data$Category)
        )
        plot_data$Percentage <- round(100 * plot_data$Frequency / sum(plot_data$Frequency), 2)
        
        plot_ly(
          plot_data,
          x = ~Category,
          y = ~Frequency,
          type = "bar",
          marker = list(color = "#18BC9C"),
          customdata = ~Percentage,
          hovertemplate = paste0(
            "Category: %{x}<br>",
            "Frequency: %{y} (%{customdata}%)<extra></extra>"
          )
        ) %>%
          layout(
            title = paste("Distribution of", input$uni_var),
            xaxis = list(title = input$uni_var),
            yaxis = list(title = "Frequency")
          )
      }
    })
    
  }

#and finally, connect the ui and server:
shinyApp(ui, server)

