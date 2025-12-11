library(shiny)
library(dplyr)
library(ggplot2)
library(DT)
library(tidyr)
library(stringr)

# ============================================================
# 1. Load Your Data (CHANGE PATH BELOW)
# ============================================================

# Example:
job_postings <- readRDS("final_jobs.rds")

# Extract UI menu choices
skill_choices <- sort(unique(job_postings$skill_name))
company_choices <- sort(unique(job_postings$company_name))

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
                    choices = skill_choices,
                    selected = skill_choices[1]),
        checkboxInput("skill_top10", "Show top 10 companies only", TRUE)
      ),
      
      mainPanel(
        h4("Salary Distribution"),
        plotOutput("skill_salary_plot"),
        
        br(),
        h4("Companies Hiring This Skill"),
        DTOutput("skill_company_table"),
        
        br(),
        h4("Industries Hiring This Skill"),
        plotOutput("skill_industry_plot")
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
                    choices = company_choices,
                    selected = company_choices[1])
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
  
  
  output$skill_salary_plot <- renderPlot({
    df <- filtered_by_skill()
    if (nrow(df) == 0) return(NULL)
    
    ggplot(df, aes(x = normalized_hourly)) +
      geom_histogram(fill = "#0073C2", bins = 20, color = "white") +
      labs(
        x = "Hourly Wage ($)",
        y = "Count",
        title = paste("Hourly Salary Distribution for", input$selected_skill)
      ) +
      theme_minimal()
  })
  
  
  output$skill_company_table <- renderDT({
    df <- filtered_by_skill()
    if (nrow(df) == 0) return(NULL)
    
    df_summary <- df %>%
      group_by(company_name) %>%
      summarize(
        postings = n(),
        median_pay = median(normalized_hourly),
        .groups = "drop"
      ) %>%
      arrange(desc(postings))
    
    if (input$skill_top10) {
      df_summary <- head(df_summary, 10)
    }
    
    datatable(df_summary)
  })
  
  
  output$skill_industry_plot <- renderPlot({
    df <- filtered_by_skill()
    if (nrow(df) == 0) return(NULL)
    
    df_counts <- df %>%
      count(industry_name) %>%
      arrange(desc(n))
    
    ggplot(df_counts, aes(x = reorder(industry_name, n), y = n)) +
      geom_col(fill = "darkgreen") +
      coord_flip() +
      labs(
        x = "Industry",
        y = "Posting Count",
        title = paste("Industries Hiring:", input$selected_skill)
      ) +
      theme_minimal()
  })
  
  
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
        x = "Skill",
        y = "Count",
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
        x = "Industry",
        y = "Count",
        title = paste("Industry Distribution at", input$selected_company)
      ) +
      theme_minimal()
  })
}

# ============================================================
# 4. RUN APP
# ============================================================

shinyApp(ui = ui, server = server)
