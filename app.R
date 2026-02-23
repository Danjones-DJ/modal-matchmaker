# Packages ----------------------------------------------------------------
pacman::p_load(tidyverse, shiny, bslib, jsonlite)
options(scipen = 999)
df = read_csv("testingData2.csv")

df_long <- df %>%
  select(kiscourseid, starts_with("JOB_")) %>%
  pivot_longer(
    cols = starts_with("JOB_"),
    names_to = "Job",
    values_to = "Proportion"
  )


# UI ----------------------------------------------------------------------
ui <- page_navbar(
  
  # Title
  title = "Learning Modals App",
  
  # Colour Scheme
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly"
  ),
  
  # Panel with Modals
  nav_panel(
    # Title
    "Degree Modals",
    
    # Use sidebar with a filter
    page_sidebar(
      sidebar = sidebar(
        
        # Let user input text to filter degrees
        textInput(
          "degree_search", "Search Degrees",
          placeholder = "e.g. Computer Science, Law..."
        ),
        selectInput(
          "jobselected",
          "Select Job Outcome",
          choices = c(
            "Any" = "ANY",
            setNames(
              names(df)[grepl("^JOB_", names(df))],
              gsub("^JOB_", "", names(df)[grepl("^JOB_", names(df))])
            )
          )
        ),
        textOutput("card_count"),
        helpText("Use the search bar to filter by degree title of interest, 
                 and use the job filter to sort the degrees by proportion of 
                 graduates in the respective field."),
        
        width = 300
      ),
      uiOutput("degree_cards")
    )
  )
)

# Server ------------------------------------------------------------------



server <- function(input, output, session) {
  
  search_term <- reactive(input$degree_search) %>%
    debounce(400)
  
  filtered_degree_list <- reactive({
    term <- trimws(search_term() %||% "")
    data <- df
    
    if (nchar(term) > 0) {
      data <- data %>%
        filter(grepl(term, title, ignore.case = TRUE))
    }
    
    data
  })
  
  prop_in_joblist <- reactive({
    df = df_long
    
    if (input$jobselected == "ANY") {
      df_long
    } else {
      df_long %>% filter(Job == input$jobselected)
    }
  })
  
  output$degree_cards <- renderUI({
    
    # 1️⃣ Filter degrees first
    base_df <- filtered_degree_list()
    
    # 2️⃣ Get job proportions
    jobprops <- prop_in_joblist()
    
    if (input$jobselected == "ANY") {
      
      # Get top 3 jobs per course
      top_jobs <- jobprops %>%
        group_by(kiscourseid) %>%
        slice_max(Proportion, n = 3, with_ties = FALSE) %>%
        ungroup()
      
      rows_df <- base_df
      
    } else {
      
      rows_df <- base_df %>%
        left_join(
          jobprops %>% select(kiscourseid, Proportion),
          by = "kiscourseid"
        ) %>%
        mutate(Proportion = replace_na(Proportion, 0)) %>%
        arrange(desc(Proportion))
    }
    
    cards <- lapply(seq_len(nrow(rows_df)), function(i) {
      
      deg     <- paste(rows_df$degreetype[[i]], rows_df$title[[i]])
      uni     <- rows_df$legal_name[[i]]
      address <- rows_df$provaddress[[i]]
      url     <- rows_df$crseurl[[i]]
      
      # -------- CONDITIONAL CONTENT --------
      
      if (input$jobselected == "ANY") {
        
        top3 <- top_jobs %>%
          filter(kiscourseid == rows_df$kiscourseid[[i]])
        
        job_section <- tagList(
          strong("Top Career Outcomes"),
          lapply(seq_len(nrow(top3)), function(j) {
            job_name <- gsub("^JOB_", "", top3$Job[[j]])
            prop     <- paste0(top3$Proportion[[j]], "%")
            div(
              class = "mb-1",
              (job_name),
              " — ",
              prop
            )
          })
        )
        
      } else {
        
        prop_value <- rows_df$Proportion[[i]]
        prop_display <- paste0(prop_value, "%")
        
        job_section <- p(
          ("Proportion in selected job: "),
          prop_display
        )
      }
      
      # -------- CARD --------
      card(
        card_header(deg),
        p(class = "text-muted", uni),
        p(address),
        div(class = "my-3", job_section),
        a("Visit Course Page", href = url, target = "_blank",
          class = "btn btn-primary btn-sm")
      )
    })
    
    rows <- lapply(
      split(cards, ceiling(seq_along(cards) / 2)),
      function(row_cards) {
        fluidRow(lapply(row_cards, function(crd) column(6, crd)))
      }
    )
    
    tagList(rows)
  })
}

shinyApp(ui, server)