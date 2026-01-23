library(shiny)

library(dplyr)

library(tidyr)

library(plotly)

library(DT)

library(yaml)



# Source the shared functions and variables (params, obj, snames, rename_dict, etc.)

source("shared.R")



# --- UI Definition ---

ui <- fluidPage(
  
  tags$style(HTML("

    .plotly-fill-card { width: 100%; height: 100%; min-height: 400px; }

    .plotly-fill-card > div { width: 100% !important; height: 100% !important; }

  ")),
  
  
  
  fluidRow(
    
    column(3,
           
           wellPanel(
             
             h4("Chart and Table Parameters"),
             
             p("The selections in this card will change the output of the charts and corresponding tables."),
             
             
             
             selectizeInput("sname", 
                            
                            "Select Supplier Name", 
                            
                            choices = c("All", snames),
                            
                            multiple = TRUE,
                            
                            selected = NULL,
                            
                            options = list(placeholder = 'Select suppliers')),
             
             
             
             selectInput("outliers", "Include Outliers?", choices = c("No", "Yes"), selected = "No"),
             
             selectInput("units", "Select Units", 
                         
                         choices = c("Acre-Feet", "Gallons", "Hundred Cubic Feet", "Million Gallons"),
                         
                         selected = "Gallons"),
             
             selectInput("excl_show", "Show Excluded Demands?", choices = c("No", "Yes"), selected = "Yes"),
             
             selectInput("sbx_show", "Show SBx7-7 Volume?", choices = c("No", "Yes"), selected = "Yes"),
             
             selectInput("legend_show", "Show Chart Legend?", choices = c("No", "Yes"), selected = "Yes")
             
           )
           
    ),
    
    
    
    column(9,
           
           tabsetPanel(
             
             tabPanel("Reported Use, Objective, and SBx7-7 (Chart)",
                      
                      fluidRow(
                        
                        column(9,
                               
                               wellPanel(
                                 
                                 div(class = "plotly-fill-card",
                                     
                                     plotlyOutput("plotly_bar", height = "500px")
                                     
                                 )
                                 
                               )
                               
                        ),
                        
                        column(3,
                               
                               wellPanel(
                                 
                                 p("This chart shows reported use, the calculated objective, SBx7-7 volume, and the objective after the 'no backsliding' provision.")
                                 
                               )
                               
                        )
                        
                      )
                      
             ),
             
             
             
             tabPanel("Reported Use, Objective, and SBx7-7 (Table)",
                      
                      wellPanel(
                        
                        DTOutput("data_table"),
                        
                        br(),
                        
                        downloadButton("download_curr_data", "Download table")
                        
                      )
                      
             ),
             
             
             
             tabPanel("Objective Explorer",
                      
                      wellPanel(
                        
                        plotlyOutput("obj_explorer", height = "500px")
                        
                      ),
                      
                      uiOutput("card_toggles")
                      
             )
             
           )
           
    )
    
  )
  
)



# --- Server Logic ---

server <- function(input, output, session) {
  
  
  
  # Reactive subsetting based on inputs
  
  data_subset <- reactive({
    
    req(input$sname)
    
    selected <- input$sname
    
    if ("All" %in% selected) {
      
      subset_supplier(unique(obj$SUPPLIER_NAME), input$outliers)
      
    } else {
      
      subset_supplier(selected, input$outliers)
      
    }
    
  })
  
  
  
  # Helper function to process data for plotly
  
  process_plot_data <- function(subset_list, unit_type, excl_yn, sbx_yn) {
    
    osub <- subset_list$osub
    
    req(nrow(osub) > 0)
    
    
    
    # Lists of columns to pivot
    
    olist <- c('OBJ_RI_BUDGET_GAL', 'OBJ_RI_VARN_PROV_BUDGET_GAL', 'OBJ_RO_BUDGET_GAL', 
               
               'RO_INI_GAL', 'OBJ_RO_VARN_PROV_BUDGET_GAL', 'OBJ_CII_DIMS_BUDGET_GAL', 
               
               'OBJ_CII_DIMS_VARN_PROV_BUDGET_GAL', 'OBJ_RWL_BUDGET_GAL', 
               
               'OBJ_BI_BUDGET_GAL', 'EXCL_DEMANDS_GAL')
    
    alist <- c('AWU_POTABLE_TOTAL_RES_GAL', 'AWU_NONPOTABLE_TOTAL_RES_GAL', 
               
               'AWU_POTABLE_CII_DIMS_GAL', 'AWU_NONPOTABLE_CII_DIMS_GAL', 
               
               'AWU_RWL_TOTAL_GAL', 'EXCL_DEMANDS_GAL')
    
    slist <- c('SBX_TARGET_GAL', 'SBX_PROCESS_WATER_GAL', 'SBX_INDIRECT_RECYCLED_GAL')
    
    flist <- c('OBJ_FINAL_GAL', 'EXCL_DEMANDS_GAL')
    
    
    
    d1 <- osub %>% select(ORG_ID, all_of(intersect(names(osub), alist))) %>% mutate(Category = 'Reported Use')
    
    d2 <- osub %>% select(ORG_ID, all_of(intersect(names(osub), olist))) %>% mutate(Category = 'Objective')
    
    d3 <- osub %>% select(ORG_ID, all_of(intersect(names(osub), slist))) %>% mutate(Category = "SBx7-7")
    
    d4 <- osub %>% select(ORG_ID, all_of(intersect(names(osub), flist))) %>% mutate(Category = "Final Objective")
    
    
    
    dm <- bind_rows(
      
      pivot_longer(d1, cols = -c(ORG_ID, Category), names_to = "Variable", values_to = "value"),
      
      pivot_longer(d2, cols = -c(ORG_ID, Category), names_to = "Variable", values_to = "value"),
      
      pivot_longer(d3, cols = -c(ORG_ID, Category), names_to = "Variable", values_to = "value"),
      
      pivot_longer(d4, cols = -c(ORG_ID, Category), names_to = "Variable", values_to = "value")
      
    ) %>%
      
      group_by(Category, Variable) %>%
      
      summarise(value = sum(value, na.rm = TRUE) * unit_dict[[unit_type]], .groups = 'drop') %>%
      
      filter(value > 0)
    
    
    
    if (excl_yn == "No") dm <- dm %>% filter(Variable != "EXCL_DEMANDS_GAL")
    
    if (sbx_yn == "No") dm <- dm %>% filter(Category != "SBx7-7")
    
    
    
    return(dm)
    
  }
  
  
  
  # --- Main Bar Chart ---
  
  output$plotly_bar <- renderPlotly({
    
    sub <- data_subset()
    
    dm <- process_plot_data(sub, input$units, input$excl_show, input$sbx_show)
    
    
    
    cat_order <- if(input$sbx_show == "Yes") c('Reported Use', 'Objective', 'SBx7-7', 'Final Objective') else c('Reported Use', 'Objective', 'Final Objective')
    
    
    
    fig <- create_plotly_figure(dm, input$units, cat_order, display_color_dict)
    
    
    
    if (input$legend_show == "No") fig <- fig %>% layout(showlegend = FALSE)
    
    
    
    # Add horizontal line for objective
    
    obj_final_val <- dm %>% filter(Variable == 'OBJ_FINAL_GAL') %>% pull(value) %>% sum()
    
    if (length(obj_final_val) > 0) {
      
      fig <- fig %>% add_segments(x = -0.5, xend = length(cat_order)-0.5, y = obj_final_val, yend = obj_final_val,
                                  
                                  line = list(dash = "dash", color = "black", width = 2), name = "Total Objective", showlegend = FALSE)
      
    }
    
    fig
    
  })
  
  
  
  # --- Data Table ---
  
  output$data_table <- renderDT({
    
    req(data_subset())
    
    data_subset()$osub
    
  }, options = list(pageLength = 10, scrollX = TRUE))
  
  
  
  # --- Objective Explorer (Single Supplier Specific) ---
  
  output$obj_explorer <- renderPlotly({
    
    req(data_subset())
    
    sub <- data_subset()
    
    
    
    # Note: For simplicity in this correction, we're reusing the summary logic. 
    
    # Usually explorer uses calculated values from return_values_table
    
    dm <- process_plot_data(sub, input$units, input$excl_show, input$sbx_show)
    
    cat_order <- c('Reported Use', 'Objective', 'SBx7-7', 'Final Objective')
    
    
    
    create_plotly_figure(dm, input$units, cat_order, display_color_dict)
    
  })
  
  
  
  # --- Dynamic UI Toggles (Card Toggles) ---
  
  output$card_toggles <- renderUI({
    
    req(input$sname)
    
    if (length(input$sname) == 1 && input$sname != "All") {
      
      wellPanel(
        
        h4("Single Supplier Adjustments"),
        
        numericInput("res_pop", "Adjust Population", value = 10000, min = 0),
        
        selectInput("year_single", "Standards Year", choices = c(2025, 2030, 2035, 2040))
        
      )
      
    } else {
      
      wellPanel(p("Select a single supplier to see adjustment options."))
      
    }
    
  })
  
}



shinyApp(ui = ui, server = server)