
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
               
               
               br(),
               
               
               tabsetPanel(
                 tabPanel("Summary Statistics", h2("Statistical Summary"),
                          tableOutput("uni_summary")),
                 tabPanel("Plot", h3("Plot"),
                          plotOutput("uni_plot", height = "400px"),))
             )
           )
  ),
  
  tabPanel("Multivariate Analysis",
           sidebarLayout(
             sidebarPanel(
               h3("Variable Selection"),
               selectInput(
                 "multi_x",
                 "Choose X variable:",
                 choices = names(DIG.df),
                 selected = "AGE"
               ),
               selectInput(
                 "multi_y",
                 "Choose Y variable:",
                 choices = names(DIG.df),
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
      
      x_cat <- length(unique(df_plot$x)) <= 10
      y_cat <- length(unique(df_plot$y)) <= 10
      has_grp <- !is.null(df_plot$grp)
      
      if (!x_cat && !y_cat) {
        
        if (has_grp) {
          p <- ggplot(
            df_plot,
            aes(x = x, y = y, color = grp)
          ) +
            geom_point(alpha = 0.5) +
            geom_smooth(method = "lm", se = FALSE) +
            theme_minimal() +
            labs(
              title = paste(input$multi_y, "vs", input$multi_x),
              x = input$multi_x,
              y = input$multi_y,
              color = input$multi_group
            )
        } else {
          p <- ggplot(
            df_plot,
            aes(x = x, y = y)
          ) +
            geom_point(color = "#18BC9C", alpha = 0.5) +
            geom_smooth(method = "lm", color = "black", se = FALSE) +
            theme_minimal() +
            labs(
              title = paste(input$multi_y, "vs", input$multi_x),
              x = input$multi_x,
              y = input$multi_y
            )
        }
        
      } else if (x_cat && !y_cat) {
        
        df_plot$x <- as.factor(df_plot$x)
        
        if (has_grp) {
          p <- ggplot(
            df_plot,
            aes(x = x, y = y, fill = grp)
          ) +
            geom_boxplot(alpha = 0.75) +
            theme_minimal() +
            labs(
              title = paste(input$multi_y, "by", input$multi_x),
              x = input$multi_x,
              y = input$multi_y,
              fill = input$multi_group
            )
        } else {
          p <- ggplot(
            df_plot,
            aes(x = x, y = y)
          ) +
            geom_boxplot(fill = "#18BC9C", alpha = 0.75) +
            theme_minimal() +
            labs(
              title = paste(input$multi_y, "by", input$multi_x),
              x = input$multi_x,
              y = input$multi_y
            )
        }
        
      } else if (!x_cat && y_cat) {
        
        df_plot$y <- as.factor(df_plot$y)
        
        if (has_grp) {
          p <- ggplot(
            df_plot,
            aes(x = y, y = x, fill = grp)
          ) +
            geom_boxplot(alpha = 0.75) +
            coord_flip() +
            theme_minimal() +
            labs(
              title = paste(input$multi_x, "by", input$multi_y),
              x = input$multi_y,
              y = input$multi_x,
              fill = input$multi_group
            )
        } else {
          p <- ggplot(
            df_plot,
            aes(x = y, y = x)
          ) +
            geom_boxplot(fill = "#18BC9C", alpha = 0.75) +
            coord_flip() +
            theme_minimal() +
            labs(
              title = paste(input$multi_x, "by", input$multi_y),
              x = input$multi_y,
              y = input$multi_x
            )
        }
        
      } else {
        
        df_plot$x <- as.factor(df_plot$x)
        df_plot$y <- as.factor(df_plot$y)
        
        p <- ggplot(
          df_plot,
          aes(x = x, fill = y)
        ) +
          geom_bar(position = "fill") +
          theme_minimal() +
          labs(
            title = paste("Proportion of", input$multi_y, "by", input$multi_x),
            x = input$multi_x,
            y = "Proportion",
            fill = input$multi_y
          )
        
        if (has_grp && input$multi_group != input$multi_x && input$multi_group != input$multi_y) {
          p <- p + facet_wrap(~ grp)
        }
        
      }
      
      ggplotly(p)
      
    })
    
    output$multi_stats <- renderTable({
      df_stat <- multi_data()
      x_cat <- is_categorical(df_stat$x)
      y_cat <- is_categorical(df_stat$y)
      
      # Numeric vs Numeric: Correlation & Linear Model
      if (!x_cat && !y_cat) {
        ct <- cor.test(df_stat$x, df_stat$y, method = "pearson")
        sp <- suppressWarnings(cor.test(df_stat$x, df_stat$y, method = "spearman"))
        lm_fit <- summary(lm(y ~ x, data = df_stat))
        
        data.frame(
          Metric = c("Complete Observations", "Pearson r", "Pearson p-value", "Spearman rho", "Linear Model R-squared"),
          Value = c(
            nrow(df_stat),
            round(ct$estimate, 4),
            signif(ct$p.value, 4),
            round(sp$estimate, 4),
            round(lm_fit$r.squared, 4)
          )
        )
        
        # Categorical vs Numeric: t-test or ANOVA
      } else if (xor(x_cat, y_cat)) {
        cat_vec <- if (x_cat) as.factor(df_stat$x) else as.factor(df_stat$y)
        num_vec <- if (x_cat) df_stat$y else df_stat$x
        
        if (nlevels(cat_vec) == 2) {
          tt <- t.test(num_vec ~ cat_vec)
          data.frame(
            Metric = c("Test", "Complete Observations", "t-statistic", "p-value"),
            Value = c("Welch Two-Sample t-test", nrow(df_stat), round(tt$statistic, 4), signif(tt$p.value, 4))
          )
        } else {
          aov_res <- summary(aov(num_vec ~ cat_vec))[[1]]
          data.frame(
            Metric = c("Test", "Complete Observations", "F-statistic", "p-value"),
            Value = c("One-Way ANOVA", nrow(df_stat), round(aov_res$`F value`[1], 4), signif(aov_res$`Pr(>F)`[1], 4))
          )
        }
        
        # Categorical vs Categorical: Chi-squared test
      } else {
        tbl <- table(df_stat$x, df_stat$y)
        chi <- suppressWarnings(chisq.test(tbl))
        
        data.frame(
          Metric = c("Test", "Complete Observations", "Chi-Squared Statistic", "Degrees of Freedom", "p-value"),
          Value = c("Pearson's Chi-Squared", nrow(df_stat), round(chi$statistic, 4), chi$parameter, signif(chi$p.value, 4))
        )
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
          )
          
        
      }
      
    })
    
  }

shinyApp(ui, server)

