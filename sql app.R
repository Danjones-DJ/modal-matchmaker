# Packages ----------------------------------------------------------------
pacman::p_load(tidyverse, shiny, bslib, jsonlite, duckdb, DBI)
options(scipen = 999)

# ── DuckDB Setup ─────────────────────────────────────────────────────────────
# One persistent in-process connection for the whole session
con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")

# Load CSV directly into DuckDB (faster than read_csv + dbWriteTable)
dbExecute(con, "
  CREATE TABLE courses AS
  SELECT * FROM read_csv_auto('testingData2.csv', header = TRUE)
")

# Identify JOB columns dynamically
job_cols <- dbGetQuery(con, "
  SELECT column_name
  FROM information_schema.columns
  WHERE table_name = 'courses'
    AND column_name LIKE 'JOB_%'
  ORDER BY column_name
")$column_name

# Build a long-format job_proportions table in SQL using UNPIVOT
# DuckDB supports UNPIVOT natively
unpivot_sql <- sprintf("
  CREATE TABLE job_proportions AS
  SELECT kiscourseid, job, TRY_CAST(proportion AS DOUBLE) AS proportion
  FROM (
    UNPIVOT (SELECT kiscourseid, %s FROM courses)
    ON %s
    INTO NAME job VALUE proportion
  )
",
                       paste(c("kiscourseid", paste0('"', job_cols, '"')), collapse = ", "),
                       paste(paste0('"', job_cols, '"'), collapse = ", ")
)
dbExecute(con, unpivot_sql)

# Index for fast lookups
dbExecute(con, "CREATE INDEX idx_jp_course ON job_proportions(kiscourseid)")
dbExecute(con, "CREATE INDEX idx_jp_job    ON job_proportions(job)")

# Precompute top-3 jobs per course (used in ANY mode)
dbExecute(con, "
  CREATE TABLE top3_jobs AS
  SELECT kiscourseid, job, proportion
  FROM (
    SELECT *,
           ROW_NUMBER() OVER (PARTITION BY kiscourseid ORDER BY proportion DESC) AS rn
    FROM job_proportions
  ) t
  WHERE rn <= 3
")

# Named vector for the selectInput dropdown
job_choices <- c(
  "Any" = "ANY",
  setNames(job_cols, gsub("^JOB_", "", job_cols))
)

PAGE_SIZE <- 20   # cards per page


# UI ----------------------------------------------------------------------
ui <- page_navbar(
  
  title = "Learning Modals App",
  
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  nav_panel(
    "Degree Modals",
    
    page_sidebar(
      sidebar = sidebar(
        
        textInput(
          "degree_search", "Search Degrees",
          placeholder = "e.g. Computer Science, Law..."
        ),
        
        selectInput("jobselected", "Select Job Outcome", choices = job_choices),
        
        textOutput("card_count"),
        
        helpText("Use the search bar to filter by degree title of interest,
                 and use the job filter to sort the degrees by proportion of
                 graduates in the respective field."),
        
        width = 300
      ),
      
      uiOutput("degree_cards"),
      
      # Pagination controls
      fluidRow(
        column(12, align = "center",
               div(style = "margin-top: 12px;",
                   actionButton("prev_page", "← Prev", class = "btn btn-outline-secondary btn-sm"),
                   textOutput("page_info", inline = TRUE),
                   actionButton("next_page", "Next →", class = "btn btn-outline-secondary btn-sm")
               )
        )
      )
    )
  )
)


# Server ------------------------------------------------------------------
server <- function(input, output, session) {
  
  search_term <- reactive(input$degree_search) %>% debounce(400)
  
  # ── Current page tracker (reset on filter change) ────────────────────────
  page <- reactiveVal(1)
  
  observeEvent(list(search_term(), input$jobselected), {
    page(1)
  })
  
  observeEvent(input$next_page, {
    req(page() < total_pages())
    page(page() + 1)
  })
  
  observeEvent(input$prev_page, {
    req(page() > 1)
    page(page() - 1)
  })
  
  # ── SQL query: filtered + sorted course IDs ───────────────────────────────
  filtered_ids <- reactive({
    term <- trimws(search_term() %||% "")
    job  <- input$jobselected
    
    if (job == "ANY") {
      # Filter by title only, no sort needed here
      if (nchar(term) > 0) {
        dbGetQuery(con, "
          SELECT kiscourseid
          FROM courses
          WHERE title ILIKE ?
          ORDER BY title
        ", list(paste0("%", term, "%")))$kiscourseid
      } else {
        dbGetQuery(con, "SELECT kiscourseid FROM courses ORDER BY title")$kiscourseid
      }
    } else {
      # Filter + join job proportions, sort by proportion descending
      if (nchar(term) > 0) {
        dbGetQuery(con, "
          SELECT c.kiscourseid
          FROM courses c
          LEFT JOIN job_proportions jp
            ON c.kiscourseid = jp.kiscourseid AND jp.job = ?
          WHERE c.title ILIKE ?
          ORDER BY COALESCE(TRY_CAST(jp.proportion AS DOUBLE), 0.0) DESC
        ", list(job, paste0("%", term, "%")))$kiscourseid
      } else {
        dbGetQuery(con, "
          SELECT c.kiscourseid
          FROM courses c
          LEFT JOIN job_proportions jp
            ON c.kiscourseid = jp.kiscourseid AND jp.job = ?
          ORDER BY COALESCE(TRY_CAST(jp.proportion AS DOUBLE), 0.0) DESC
        ", list(job))$kiscourseid
      }
    }
  })
  
  total_pages <- reactive({
    max(1, ceiling(length(filtered_ids()) / PAGE_SIZE))
  })
  
  # ── Current page rows ─────────────────────────────────────────────────────
  page_data <- reactive({
    ids   <- filtered_ids()
    if (length(ids) == 0) return(NULL)
    
    offset <- (page() - 1) * PAGE_SIZE
    page_ids <- ids[seq(offset + 1, min(offset + PAGE_SIZE, length(ids)))]
    
    # Fetch course details for this page's IDs only
    placeholders <- paste(rep("?", length(page_ids)), collapse = ", ")
    
    rows_df <- dbGetQuery(con, sprintf("
      SELECT kiscourseid, title, degreetype, legal_name, provaddress, crseurl
      FROM courses
      WHERE kiscourseid IN (%s)
    ", placeholders), as.list(page_ids))
    
    # Preserve sort order from page_ids
    rows_df[match(page_ids, rows_df$kiscourseid), ]
  })
  
  # ── Top 3 jobs for current page (ANY mode only) ───────────────────────────
  page_top3 <- reactive({
    req(input$jobselected == "ANY")
    rows_df <- page_data()
    req(!is.null(rows_df))
    
    page_ids    <- rows_df$kiscourseid
    placeholders <- paste(rep("?", length(page_ids)), collapse = ", ")
    
    dbGetQuery(con, sprintf("
      SELECT kiscourseid, job, proportion
      FROM top3_jobs
      WHERE kiscourseid IN (%s)
      ORDER BY kiscourseid, proportion DESC
    ", placeholders), as.list(page_ids))
  })
  
  # ── Job proportions for specific-job mode ────────────────────────────────
  page_proportions <- reactive({
    req(input$jobselected != "ANY")
    rows_df <- page_data()
    req(!is.null(rows_df))
    
    page_ids    <- rows_df$kiscourseid
    job         <- input$jobselected
    placeholders <- paste(rep("?", length(page_ids)), collapse = ", ")
    
    dbGetQuery(con, sprintf("
      SELECT kiscourseid, proportion
      FROM job_proportions
      WHERE job = ?
        AND kiscourseid IN (%s)
    ", placeholders), c(list(job), as.list(page_ids)))
  })
  
  # ── UI outputs ────────────────────────────────────────────────────────────
  output$card_count <- renderText({
    n <- length(filtered_ids())
    paste(n, "degree(s) found")
  })
  
  output$page_info <- renderText({
    sprintf("  Page %d of %d  ", page(), total_pages())
  })
  
  output$degree_cards <- renderUI({
    rows_df <- page_data()
    
    if (is.null(rows_df) || nrow(rows_df) == 0) {
      return(p("No degrees found."))
    }
    
    if (input$jobselected == "ANY") {
      top3 <- page_top3()
    } else {
      props <- page_proportions()
      rows_df <- rows_df %>%
        left_join(props, by = "kiscourseid") %>%
        mutate(proportion = replace_na(as.numeric(proportion), 0))
    }
    
    cards <- lapply(seq_len(nrow(rows_df)), function(i) {
      
      deg     <- paste(rows_df$degreetype[[i]], rows_df$title[[i]])
      uni     <- rows_df$legal_name[[i]]
      address <- rows_df$provaddress[[i]]
      url     <- rows_df$crseurl[[i]]
      cid     <- rows_df$kiscourseid[[i]]
      
      if (input$jobselected == "ANY") {
        
        top3_row <- top3[top3$kiscourseid == cid, ]
        
        job_section <- tagList(
          strong("Top Career Outcomes"),
          lapply(seq_len(nrow(top3_row)), function(j) {
            job_name <- gsub("^JOB_", "", top3_row$job[[j]])
            prop     <- paste0(top3_row$proportion[[j]], "%")
            div(class = "mb-1", job_name, " — ", prop)
          })
        )
        
      } else {
        job_section <- p(
          "Proportion in selected job: ",
          paste0(rows_df$proportion[[i]], "%")
        )
      }
      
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
  
  # Clean up DB connection when session ends
  session$onSessionEnded(function() {
    dbDisconnect(con, shutdown = TRUE)
  })
}

shinyApp(ui, server)