#install.packages("shinydashboard")
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(plotly)



dig <- read.csv("DIG.csv")

#Used the conversions from assignment 4 for factor labels.
dig <- dig%>%
  mutate(
    TRTMT= factor(TRTMT, levels= c(0, 1), labels= c("Placebo", "Treatment")),
    SEX= factor(SEX, levels= c(1, 2), labels= c("Male", "Female")),
    DEATH= factor(DEATH, levels= c(0, 1), labels= c("Alive", "Death")),
    HYPERTEN= factor(HYPERTEN, levels= c(0, 1), labels= c("No", "Yes")),
    CVD= factor(CVD, levels= c(0, 1), labels= c("No", "Yes")),
    WHF= factor(WHF, levels= c(0, 1), labels= c("No", "Yes")),
    DIG= factor(DIG, levels= c(0, 1), labels= c("No", "Yes")),
    HOSP= factor(HOSP, levels= c(0, 1), labels= c("No", "Yes"))
  ) 

relationship_labels <- c(
  SYSBP = "Systolic blood pressure (mmHg)",
  DIABP = "Diastolic blood pressure (mmHg)",
  AGE = "Age (years)",
  BMI = "Body mass index (kg/m^2)",
  KLEVEL = "Serum potassium",
  CREAT = "Serum creatinine (mg/dL)"
)

numeric_columns <- names(dig) [sapply(dig, is.numeric)]
relationship_choices <- setNames(
  numeric_columns[match(names(relationship_labels), toupper(numeric_columns))],
  relationship_labels
)

relationship_choices <- relationship_choices[!is.na(relationship_choices)]
 

ui <- dashboardPage(
  skin = "black", 
  
  dashboardHeader(title = "DIG Trial Dataset"),
  
  dashboardSidebar(
    sidebarMenu(
    
      menuItem("Home", tabName = "home", icon = icon("home")),
      
      menuItem("Variable Explorer", tabName = "variables", icon = icon("search")),
      
      menuItem("Relationships", tabName = "relationships", icon = icon("chart-line")),
      
      menuItem("Outcomes",tabName = "outcomes", icon = icon("heartbeat"))
   )
 ), 
 

  dashboardBody(
    tabItems( 
      tabItem(tabName = "home",
        fluidRow(
      
         box(
          title = "About the DIG Trial",
          width = 12,
          status = "warning",
          solidHeader = FALSE,
        
          "The DIG (Digitalis Investigation Group) Trial was a large randomized, double-blind clinical trial conducted across more than 300 centres in the United States and Canada. The study evaluated the safety and effectiveness of Digoxin in patients with congestive heart failure and sinus rhythm. Participants with a left ventricular ejection fraction of 45% or less were randomly assigned to receive either Digoxin or a placebo. Outcomes examined included mortality, hospitalisation, and worsening heart failure. The DIG dataset contains baseline characteristics and outcome data from the trial. To protect patient confidentiality, many variables have been anonymised and should not be used for research or publication purposes."
         ),
    
    
          box(
            title = "Dataset Overview",
            width = 12,
            status = "warning",
            solidHeader = FALSE,
            
            textOutput("Patients"),
            textOutput("Variables")
          ),
    
          box(
            title = "Variable Descriptions",
            width = 6,
            status = "warning",
            solidHeader = FALSE,
            
            p("- ID: Patient Identifier"),
            p("- TRTMT: Treatmeant assigned (Digoxin or Placebo)"),
            p("- AGE: Patient age in years"),
            p("- SEX: Sex of the patient"),
            p("- BMI: Body Mass Index"),
            p("- KLevel : Serum Potassium level"),
            p("- CREAT: Serum creatine levels"),
            p("- SYSBP: Systolic blood pressure"),
            p("- DIABP: Diastolic blood pressure")
          ),
         
          box(
            title = "Outcome Variables",
            width = 6,
            status = "warning",
            solidHeader = FALSE,
            
            p("- WHF: Worsening heart failure"),
            p("- HOSP: Hospitilisation"),
            p("- HOSPDAYS: Days spent in hospital"),
            p("- DEATH: Death Outcome"),
            p("- DEATHDAY: Time until death")
          ),
        
         box(
           title = "Baseline Risk Factors",
           width = 6,
           status = "warning",
           solidHeader = FALSE,
           
           p("- HYPERTEN: History of hypertension"),
           p("- CVD: Cardiovascular disease history"),
           p("- DIG: Previous digoxin use")
         ),
      
        box(width = 12,
            status = "warning",
            solidHeader = FALSE,
            p("NB: This SHINY app is only focusing on the variables mentioned above!")
            )
        )
        ), 
          
        tabItem(tabName = "variables",
              fluidRow(
                box(title = "About this Tab",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    p("This tab allows users to explore baseline patient charactersitics from the DIG Trial. Variables can be compared across treatment groups, sex, hypertension status or cardiovascular disease status. Numerical variables are displayed using boxplots, while categorical variables are displayed using proportional bar charts")
                    ),
                
                box(title = "Select a variable:",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    
                    selectInput("variable", "Choose a variable:", choices = c("AGE", "BMI", "KLEVEL", "CREAT", "SYSBP", "DIABP", "SEX", "HYPERTEN", "CVD")),
                    selectInput("variable_group", "Compare by:", choices = c("TRTMT", "SEX", "HYPERTEN", "CVD"))
                ),  
                
                box(title = "Plot showcasing variable",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    
                    plotOutput("Plot")),
                
                box(title = "Summary of variable",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    
                    tableOutput("Summary"))
              )
              ), 
      tabItem(
        tabName = "relationships",
        fluidRow(
          box(
            title = "About this Tab",
            width = 12,
            status = "warning",
            solidHeader = FALSE,
            
            p("This tab allows users to examine selected variables within the Digoxin treatment group, the placebo group or all participants. Summary statistics and visualisations are provided to help identify patterns and differences between treatment groups.")
          ),  
          
          box(
            title = "Choose variables",
            width = 12,
            status = "warning",
            fluidRow(
              column(4, selectInput(
                "rel_x", "X axis",
                choices = relationship_choices,
                selected = "SYSBP",
                width = "100%"
              )),
              column(4, selectInput(
               "rel_y", "Y axis",
               choices = relationship_choices,
               selected = "DIABP",
               width = "100%"
              )),
              column(4, selectInput(
                "rel_group", "Treatment group",
                choices = c(
                  "All participants" = "All",
                  "Digoxin" = "Treatment",
                  "Placebo" = "Placebo"
                ),
                selected = "All",
                width = "100%"
              ))
            )
          )
        ),
        fluidRow(
          box(
            title = "Scatter plot",
            width = 8,
            status = "warning",
            plotly::plotlyOutput("RelationshipPlot", height = "400px"),
            tags$small(
              "Each point represents one participant in the anonymised DIG teaching dataset.",
              tags$br(),
              "Pearson correlation summarising the strength and direction of the linear relationship for the current selection."
            )
          ),
          column(4, uiOutput("RelationshipSummary"))
        )
      ),
      
      tabItem(tabName = "outcomes",
              fluidRow(
                box(title = "About this Tab",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    p("This tab focuses on key clinical outcomes from the DIG Trial. Categorical outcomes(DEATH, HOSP and WHF) are compared between treatment groups using proportional bar charts, while numeric outcomes (HOSPDAYS and DEATHDAY) are explored using boxplots. Summary tables provide additional information for each selected outcome")
                ),
                
                box(title = " Categorical Outcome Description",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    
                    textOutput("CategoricalOutcomeinfo")
                ),
                
                box(title = "Outcome Distribution:",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    
                    selectInput("categorical_outcome", "Choose an outcome:", choices = c("DEATH", "HOSP", "WHF")
                                ), 
                    plotOutput("OutcomePlot")
              ),
              
              box(title = "Categorical Outcome Summary",
                  width = 12,
                  status = "warning",
                  solidHeader = FALSE,
                  
                  tableOutput("CategoricalSummary")
              ),
              
              box(title = "Numeric Outcome Description",
                  width = 12,
                  status = "warning",
                  solidHeader = FALSE,
                  
                  textOutput("NumericOutcomeinfo")
              ),
              
                
                box(title = "Numeric Outcome Analysis",
                    width = 12,
                    status = "warning",
                    solidHeader = FALSE,
                    
                    selectInput("numeric_outcome",
                                "Choose a numeric outcome:",
                                choices = c("HOSPDAYS","DEATHDAY")
                                ),
                    plotOutput("NumericOutcomePlot")
                ),
              
              box(title = "Numeric Outcome Summary",
                  width = 12,
                  status = "warning",
                  solidHeader = FALSE,
                  
                  tableOutput("NumericSummary")
              )
                
                
                
               
                    )
              )
      )
    )
) 
 
server <- function(input, output){
  
  output$Patients <- renderText({
    paste("Number of patients:", nrow(dig))
  })
  
  output$Variables <- renderText({
    paste("Number of variables:", ncol(dig))
  })
  
  output$Summary <- renderTable({
    
    if(is.numeric(dig[[input$variable]])) {
      
      dig %>%
        group_by(.data[[input$variable_group]]) %>%
        summarise(
          N = sum(!is.na(.data[[input$variable]])),
          Mean = round(mean(.data[[input$variable]], na.rm = TRUE), 2),
          SD = round(sd(.data[[input$variable]], na.rm = TRUE), 2), 
          Median = round(median(.data[[input$variable]], na.rm = TRUE), 2),
          Minimum = round(min(.data[[input$variable]], na.rm = TRUE), 2),
          Maximum = round(max(.data[[input$variable]], na.rm = TRUE), 2),
        )
      
    } else {
      
      dig %>%
        count(.data[[input$variable_group]],
              .data[[input$variable]]) 
    }
    
  })
  
  output$Plot <- renderPlot({
    
    if(is.numeric(dig[[input$variable]])){
      
      ggplot(dig,
             aes(x = .data[[input$variable_group]],
                 y = .data[[input$variable]],
                 fill = .data[[input$variable_group]]
                 )
             ) + 
        geom_boxplot() +
        scale_fill_manual(
          values = c("#addd8e", "#43a2ca")
        ) +
        
        labs(
          title = paste(input$variable, "by", input$variable_group),
          x = input$variable_group, 
          y = input$variable
          )
        
    } else {
      
      validate(need(input$variable != input$variable_group,
                    "Please choose a different variable."
                    )
               )
      
      ggplot(dig,
             aes(x = .data[[input$variable_group]],
                 fill = .data[[input$variable]]
                 )
             ) + 
             
             geom_bar(position = "fill") +
              
             labs(
               title = paste(input$variable, "by", input$variable_group),
               x = input$variable_group,
               y = "Proportion",
               fill = input$variable
             )
        
    }
      

  })
  
 relationship_data <- reactive({
   req(input$rel_x, input$rel_y, input$rel_group)
   
   selected_data <- dig
   if (input$rel_group != "All") {
     selected_data <- dig %>% filter(TRTMT == input$rel_group)
   }
   
   plot_data <- data.frame(
     x = selected_data[[input$rel_x]],
     y = selected_data[[input$rel_y]],
     group = factor(
       selected_data$TRTMT,
       levels = c("Placebo", "Treatment"),
       labels = c("Placebo", "Digoxin")
     )
   )
   
   complete <- is.finite(plot_data$x) & is.finite(plot_data$y)
   list(points = plot_data[complete, ], missing = sum(!complete))
 })
 
 output$RelationshipPlot <- plotly::renderPlotly({
   plot_data <- relationship_data()$points
   validate(
     need(input$rel_x != input$rel_y, "Choose a different variable for each axis."),
     need(nrow(plot_data) > 0, "No patients have both values for this selection.")
   )
   
   x_label <- relationship_labels[[toupper(input$rel_x)]]
   y_label <- relationship_labels[[toupper(input$rel_y)]]
   plot_data$hover <- paste0(
     plot_data$group, "<br>",
     x_label, ": ", round(plot_data$x, 2), "<br>",
     y_label, ": ", round(plot_data$y, 2)
   )
   
   scatter_plot <- ggplot(plot_data, aes(x = x, y = y, colour = group, text = hover)) +
     geom_point(size = 2, alpha = 0.4) +
     scale_colour_manual(values = c(Placebo = "#649646", Digoxin = "#2D80A2")) +
     labs(x = x_label, y = y_label, colour = "Treatment group") +
     theme_minimal()
   
   plotly::ggplotly(scatter_plot, tooltip = "text")
 })
 
 output$RelationshipSummary <- renderUI({
   req(input$rel_x != input$rel_y)
   
   data <- relationship_data()
   plot_data <- data$points
   pearson <- "N/A"
   
   if (length(unique(plot_data$x)) > 1 && length(unique(plot_data$y)) > 1) {
     pearson <- sprintf("%.2f", cor(plot_data$x, plot_data$y, method = "pearson"))
   }
   
   tagList(
     valueBox(nrow(plot_data), "Patients plotted",
              icon = icon("users"), color = "aqua", width = NULL),
     valueBox(data$missing, "Incomplete pairs",
              icon = icon("exclamation-triangle"), color = "orange", width = NULL),
     valueBox(pearson, "Pearson correlation (r)",
              icon = icon("chart-line"), color = "teal", width = NULL)
   )
 })
   
   output$CategoricalOutcomeinfo <- renderText({
   if (input$categorical_outcome == "DEATH") {

      "Patient died during follow-up."
    } else if(input$categorical_outcome == "HOSP"){
      "Patient was hospitilised during follow-up."
    } else {
      "Patient experienced worsening heart failure."
    } 
  })
  
  output$NumericOutcomeinfo <- renderText({
    if(input$numeric_outcome == "HOSPDAYS") {
      "Number of days spent in hospital"
    } else {
      "Number of days from enrolment until death"
    }
  })
  
  output$CategoricalSummary <- renderTable({
    
    counts <- table(dig[[input$categorical_outcome]])
    
    data.frame(
      Category = names(counts),
      Count = as.numeric(counts)
    )
  }, width = "50%")
  
  output$NumericSummary <- renderTable({
    
    data.frame(
      
      Statistic = c(
        "SD",
        "Mean",
        "Median",
        "Minimum",
        "Maximum"
      ),
      
      Value = c(
        round(sd(dig[[input$numeric_outcome]], na.rm = TRUE), 2),
        round(mean(dig[[input$numeric_outcome]], na.rm = TRUE), 2),
        round(median(dig[[input$numeric_outcome]], na.rm = TRUE), 2),
        round(min(dig[[input$numeric_outcome]], na.rm = TRUE), 2),
        round(max(dig[[input$numeric_outcome]], na.rm = TRUE), 2)
        
      )
    )
  }, width = "50%")
  
  output$OutcomePlot <- renderPlot ({
    
   ggplot(dig,
          aes(x = TRTMT,
              fill = .data[[input$categorical_outcome]]
              )
          ) + 
      geom_bar(position = "fill") +
      scale_fill_manual(
        values = c("#addd8e", "#43a2ca")
      ) +
      
      labs(title = paste(input$categorical_outcome, "by Treatment Group"),
           x = "Treatment Group",
           y = "Proportion",
           fill = input$categorical_outcome
           )
      
})
  
  output$NumericOutcomePlot <- renderPlot({
    
    ggplot(dig,
           aes(
             x = TRTMT,
             y = .data[[input$numeric_outcome]],
             fill = TRTMT
           )
          ) +
      
      geom_boxplot() + 
      scale_fill_manual(
        values = c("#addd8e", "#43a2ca")
      ) + 
      
      labs(
        title = paste(input$numeric_outcome, "by treatment group"),
        x = "Treatment group",
        y = input$numeric_outcome
        
      )
  }) 
} 
shinyApp(ui, server) 

