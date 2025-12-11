library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(tidyr)
library(stringr)
library(maps)     # For US map
library(tibble)

# ============================================================
# 1. Load Your Data
# ============================================================

job_postings <- readRDS("final_jobs.rds")

# Parse location → extract state
job_postings <- job_postings %>%
  mutate(
    state_abbrev = str_extract(location, "[A-Z]{2}$"),
    city = str_replace(location, ", [A-Z]{2}$", "")
  )

# Convert state abbreviation to full name for mapping
state_map <- tibble(
  state_abbrev = state.abb,
  state_name   = tolower(state.name)
)

job_postings <- job_postings %>%
  left_join(state_map, by = "state_abbrev")

# UI menu choices
skill_choices   <- sort(unique(job_postings$skill_name))
company_choices <- sort(unique(job_postings$company_name))

# Map data
us_states <- map_data("state")

# ============================================================
# 2. UI
# ============================================================

ui <- navbarPage(
  "Skill–Company Navigator",
  
  # ---------------------- Skill Explorer ---------------------
  tabPanel(
    "Skill Explorer",
    sidebarLayout(
      sidebarPanel(
        h4("Analyze by Skill"),
        selectInput("selected_skill", "Choose a Skill:", 
                    choices = skill_choices, selected = skill_choices[1]),
        checkboxInput("skill_top10", "Show top 10 companies only", TRUE),
        
        br(),
        h5("What this tool shows:"),
        tags$ul(
          tags$li("Salary distribution for the selected skill"),
          tags$li("Top companies hiring for this skill"),
          tags$li("Industries hiring this skill"),
          tags$li("U.S. map showing job density and median wages")
        ),
        tags$p("Use this explorer to understand how skills relate to pay, job demand, location, and industry presence.")
      ),
      
      mainPanel(
        h4("Salary Distribution"),
        plotOutput("skill_salary_plot"),
        
        br(),
        h4("Companies Hiring This Skill"),
        DTOutput("skill_company_table"),
        
        br(),
        h4("Industries Hiring This Skill"),
        plotOutput("skill_industry_plot"),
        
        br(),
        h4("U.S. Job Distribution Map"),
        
        # ================== MAP TOGGLE ABOVE MAP ==================
        fluidRow(
          column(
            width = 12,
            radioButtons(
              "map_metric",
              "Map Metric:",
              choices = c("Job Postings" = "postings",
                          "Median Hourly Pay" = "median_pay"),
              selected = "postings",
              inline = TRUE   # ← puts buttons in one line (optional)
            )
          )
        ),
        
        plotOutput("skill_us_map", height = "550px")
        # ==================================================================
        
      )
    )
  ),
  
  # ---------------------- Company Explorer --------------------
  tabPanel(
    "Company Explorer",
    sidebarLayout(
      sidebarPanel(
        h4("Analyze by Company"),
        selectInput("selected_company", "Choose a Company:",
                    choices = company_choices, selected = company_choices[1])
      ),
      
      mainPanel(
        h4("Top Skills at This Company"),
        plotOutput("company_skill_plot"),
        
        br(),
        h4("Salary Summary"),
        verbatimTextOutput("company_salary_summary"),
        
        br(),
        h4("Industry Distribution for This Company"),
        plotOutput("company_industry_plot")
      )
    )
  )
)


# ============================================================
# 3. SERVER LOGIC
# ============================================================

server <- function(input, output, session) {
  
  # ---------------------------- Skill View ----------------------------
  filtered_by_skill <- reactive({
    job_postings %>% filter(skill_name == input$selected_skill)
  })
  
  # Salary Distribution ------------------------------------------------
  output$skill_salary_plot <- renderPlot({
    df <- filtered_by_skill()
    if (nrow(df) == 0) return(NULL)
    
    ggplot(df, aes(x = normalized_hourly)) +
      geom_histogram(fill = "#0073C2", bins = 20, color = "white") +
      labs(
        x = "Hourly Wage ($)", y = "Count",
        title = paste("Hourly Salary Distribution for", input$selected_skill)
      ) +
      theme_minimal()
  })
  
  # Companies Hiring Table --------------------------------------------
  output$skill_company_table <- renderDT({
    df <- filtered_by_skill()
    if (nrow(df) == 0) return(NULL)
    
    df_summary <- df %>%
      filter(!is.na(company_name)) %>%
      group_by(company_name) %>%
      summarise(
        postings   = n(),
        median_pay = round(median(normalized_hourly, na.rm = TRUE), 2),
        .groups = "drop"
      ) %>%
      arrange(desc(postings))
    
    if (input$skill_top10) df_summary <- head(df_summary, 10)
    
    datatable(df_summary)
  })
  
  # Industries Hiring -------------------------------------------------
  output$skill_industry_plot <- renderPlot({
    df <- filtered_by_skill()
    if (nrow(df) == 0) return(NULL)
    
    df_counts <- df %>%
      filter(!is.na(industry_name)) |>
      count(industry_name) %>%
      arrange(desc(n)) %>%
      slice_head(n = 20)
    
    ggplot(df_counts, aes(x = reorder(industry_name, n), y = n)) +
      geom_col(fill = "darkgreen") +
      coord_flip() +
      labs(
        x = "Industry", y = "Posting Count",
        title = paste("Top 20 Industries Hiring:", input$selected_skill)
      ) +
      theme_minimal(base_size = 12)
  })
  
  
  # ====================== U.S. MAP (UPDATED) ============================
  skill_state_summary <- reactive({
    df <- filtered_by_skill()
    
    df %>%
      filter(!is.na(state_name)) %>%
      group_by(state_name) %>%
      summarise(
        postings   = n(),
        median_pay = median(normalized_hourly, na.rm = TRUE),
        .groups = "drop"
      )
  })
  
  output$skill_us_map <- renderPlot({
    state_df <- skill_state_summary()
    
    metric     <- input$map_metric
    fill_label <- ifelse(metric == "postings", 
                         "Job Postings              ", 
                         "Median Hourly Pay ($)")
    
    # Join with shape map
    plot_df <- us_states %>%
      left_join(state_df, by = c("region" = "state_name"))
    
    ggplot(plot_df, aes(long, lat, group = group, fill = .data[[metric]])) +
      geom_polygon(color = "white") +
      coord_fixed(1.3) +
      scale_fill_continuous(
        name    = fill_label,
        na.value = "grey90"
      ) +
      labs(
        title = paste("U.S. Map for Skill:", input$selected_skill,
                      "\nMetric:", fill_label)
      ) +
      theme_minimal(base_size = 14)
  })
  # ==================================================================
  
  
  # ---------------------------- Company View ----------------------------
  filtered_by_company <- reactive({
    job_postings %>% filter(company_name == input$selected_company)
  })
  
  output$company_skill_plot <- renderPlot({
    df <- filtered_by_company()
    if (nrow(df) == 0) return(NULL)
    
    skill_counts <- df %>%
      count(skill_name) %>%
      arrange(desc(n))
    
    ggplot(skill_counts, aes(x = reorder(skill_name, n), y = n)) +
      geom_col(fill = "#DA3B01") +
      coord_flip() +
      labs(
        x = "Skill", y = "Count",
        title = paste("Top Skills at", input$selected_company)
      ) +
      theme_minimal()
  })
  
  output$company_salary_summary <- renderPrint({
    df <- filtered_by_company()
    
    if (nrow(df) == 0) {
      cat("No data available")
    } else {
      cat("Hourly Salary Summary for", input$selected_company, "\n\n")
      print(summary(df$normalized_hourly))
    }
  })
  
  output$company_industry_plot <- renderPlot({
    df <- filtered_by_company()
    if (nrow(df) == 0) return(NULL)
    
    counts <- df %>%
      count(industry_name)
    
    ggplot(counts, aes(x = reorder(industry_name, n), y = n)) +
      geom_col(fill = "#1A73E8") +
      coord_flip() +
      labs(
        x = "Industry", y = "Count",
        title = paste("Industry Distribution at", input$selected_company)
      ) +
      theme_minimal()
  })
}

# ============================================================
# 4. RUN APP
# ============================================================

shinyApp(ui = ui, server = server)
