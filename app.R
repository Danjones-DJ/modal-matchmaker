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
    
    base_df  <- filtered_degree_list()
    jobprops <- prop_in_joblist()
    
    if (input$jobselected == "ANY") {
      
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
      title   <- rows_df$title[[i]]
      uni     <- rows_df$legal_name[[i]]
      address <- rows_df$provaddress[[i]]
      url     <- rows_df$crseurl[[i]]
      
      if (input$jobselected == "ANY") {
        
        top3 <- top_jobs %>%
          filter(kiscourseid == rows_df$kiscourseid[[i]])
        
        job_section <- tagList(
          strong("Top Career Outcomes"),
          lapply(seq_len(nrow(top3)), function(j) {
            job_name <- gsub("^JOB_", "", top3$Job[[j]])
            prop     <- paste0(top3$Proportion[[j]], "%")
            div(class = "mb-1", job_name, " — ", prop)
          })
        )
        
      } else {
        
        prop_display <- paste0(rows_df$Proportion[[i]], "%")
        job_section  <- p("Proportion in selected job: ", prop_display)
      }
      
      card(
        style = "cursor: pointer;",
        onclick = sprintf(
          "Shiny.setInputValue('open_modal', {deg: %s, title: %s, uni: %s}, {priority: 'event'})",
          jsonlite::toJSON(deg,   auto_unbox = TRUE),
          jsonlite::toJSON(title, auto_unbox = TRUE),
          jsonlite::toJSON(uni,   auto_unbox = TRUE)
        ),
        card_header(deg),
        p(class = "text-muted", uni),
        p(address),
        div(class = "my-3", job_section),
        a("Visit Course Page", href = url, target = "_blank",
          class = "btn btn-primary btn-sm",
          onclick = "event.stopPropagation()")  # prevent modal opening on link click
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
  
  observeEvent(input$open_modal, {
    
    base_df <- filtered_degree_list()
    
    output$plot1 <- renderPlot({
      
      base_df %>%
        select(-starts_with("JOB_")) %>%
        group_by(pubukprn, title, degreetype, legal_name, provaddress) %>%
        summarise(across(where(is.numeric), sum, na.rm = TRUE), .groups = "drop") %>%
        mutate(
          totalPerc = rowSums(across(c(None, EEE, DDE, CDD, CCC, BBC, ABB, AAA, 
                                       `A*A*A`, `A*A*A*E`, `A*A*A*C`, `A*A*A*A`, 
                                       `A*A*A*A*`, `A*A*A*A*E`))),
          across(c(None, EEE, DDE, CDD, CCC, BBC, ABB, AAA, 
                   `A*A*A`, `A*A*A*E`, `A*A*A*C`, `A*A*A*A`, 
                   `A*A*A*A*`, `A*A*A*A*E`), ~ round(. / totalPerc * 100, 1))
        ) %>%
        pivot_longer(
          cols = c(None, EEE, DDE, CDD, CCC, BBC, ABB, AAA,
                   `A*A*A`, `A*A*A*E`, `A*A*A*C`, `A*A*A*A`,
                   `A*A*A*A*`, `A*A*A*A*E`),
          names_to  = "Entry",
          values_to = "Count"
        ) %>%
        mutate(Entry = factor(Entry, levels = c(
          "None", "EEE", "DDE", "CDD", "CCC", "BBC", "ABB", "AAA",
          "A*A*A", "A*A*A*E", "A*A*A*C", "A*A*A*A", "A*A*A*A*", "A*A*A*A*E"
        ))) %>%
        filter(title == input$open_modal$title, legal_name == input$open_modal$uni) %>%
        ggplot(aes(x = Entry, y = Count, fill = Entry)) +
        geom_col(width = 0.7) +
        coord_flip() +
        labs(x = NULL, y = NULL, title = paste("Entry Tariff —", input$open_modal$deg)) +
        theme_classic() +
        theme(legend.position = "none")
      
    }, res = 150, bg = "transparent")
    
    showModal(modalDialog(
      title = tagList(
        div(input$open_modal$deg, style = "font-weight:bold;"),
        div(input$open_modal$uni, style = "font-size:0.85rem; color:#888;")
      ),
      easyClose = TRUE,
      footer = modalButton("Close"),
      tags$style(".modal-dialog { max-width: 90vw; }"),
      
      fluidRow(
        column(6,
               plotOutput("plot1", height = "600px"),
               p("Entry tariff breakdown")
        ),
        column(6,
               plotOutput("plot2", height = "300px"),
               p("Some text under plot 2")
        ),
        column(6,
               plotOutput("plot3", height = "300px"),
               p("Some text under plot 3")
        )
      )
    ))
  })
}

shinyApp(ui, server)