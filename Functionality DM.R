pacman::p_load(tidyverse, shiny, bslib, jsonlite)
options(scipen = 999)

df = read_csv("Version2-CAH-ALLUNI.csv")


# Tariff refinement -------------------------------------------------------

TariffOnly <- df %>%
  group_by(pubukprn, kiscourseid, crseurl, legal_name, title) %>%
  summarise(
    across(starts_with("AL_"), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(
    TotalC = rowSums(across(starts_with("AL_")))
  ) %>%
  mutate(
    across(
      starts_with("AL_"),
      ~ ifelse(TotalC == 0, NA_real_, .x / TotalC)
    )
  ) 

# names(TariffOnly)

TariffCleaned = TariffOnly %>%
  group_by(pubukprn, kiscourseid, crseurl, legal_name, title) %>%
  mutate(
    "None" = AL_None,
    "EEE+" = AL_EEE,
    "DDE+" = AL_DDE, 
    "CDD+" = AL_CDD,
    "CCC+" = AL_CCC, 
    "BBC+" = AL_BBC,
    "ABB+" = AL_ABB, 
    "AAA+" = AL_AAA, 
    "A*A*A+" = `AL_A*A*A` + `AL_A*A*A*E` + `AL_A*A*A*C`, 
    "A*A*A*A+" = `AL_A*A*A*A` + `AL_A*A*A*A` + `AL_A*A*A*E`
  )

# names(TariffCleaned)

TariffLong = TariffCleaned %>%
  pivot_longer(
    cols = None:`A*A*A*A+`,
    names_to = "Grades",
    values_to = "Count"
  ) %>%
  select(pubukprn:title, Grades, Count) 

# View(TariffLong)



# skim(TariffOnly)

# Clean -------------------------------------------------------------------

TariffLong2 = TariffLong %>%
  mutate(
    Grades = factor(Grades, 
                    levels = c("None", "EEE+", "DDE+", "CDD+", "CCC+", "BBC+",
                               "ABB+", "AAA+", "A*A*A+", "A*A*A*A+"),
                    labels = c("None", "EEE+", "DDE+", "CDD+", "CCC+", "BBC+",
                               "ABB+", "AAA+", "A*A*A+", "A*A*A*A+")
    )
  )

write_csv(TariffLong2, "TariffData.csv")





my_cols <- colorRampPalette(brewer.pal(9, "Blues"))(10)

ggplot(TariffLong2, aes(x = Grades, y = Count, fill=Grades)) +
  geom_col() + 
  scale_fill_manual(values = my_cols) +
  theme_classic() + labs(x=NULL, y=NULL, 
                         title = "Average Entrant Grades", 
                         subtitle = "*Note, results are positively skewed due to tariff points including AS Levels, and EPQ")


grade_map = list(
  "None" = c("No A Levels", "Less than EEE"),
  "EEE+" = c("EEE", "DEE"),  
  "DDE+" = c("DDE", "DDD"),  
  "CDD+" = c("CDD", "CCD"),  
  "CCC+" = c("CCC", "BCC"),  
  "BBC+" = c("BBC", "BBB"),  
  "ABB+" = c("ABB", "AAB"), 
  "AAA+" = c("AAA", "A*AA"),  
  "A*A*A+" = c("A*A*A", "A*A*A*", "A*A*A*E", "A*A*A*C"), 
  "A*A*A*A+" = c("A*A*A*A", "A*A*A*A*", "A*A*A*A*")
)

find_band <- function(grade) {
  gradeband = names(grade_map)[sapply(grade_map, function(x) grade %in% x)]
  return(gradeband)
}



df3 = TariffLong2 %>% filter(title == "Social Sciences with Data Science")

is_grade_present <- function(grade, data) {
  
  band <- find_band(grade)
  
  if (length(band) == 0) return(FALSE)
  
  any(data$Count[data$Grades == band] > 0)
}

is_grade_present("CCC", df3)




# -------------------------------------------------------------------------

tariff = read_csv("TariffData.csv")
df = read_csv("Version2-CAH-ALLUNI.csv")

better = df %>%
  left_join(tariff)

write_csv(better, "Version3-CAH-ALLUNI.csv")



# -------------------------------------------------------------------------
grade = "A*AA"
gradeBand = find_band(grade)
gradeBand 
count = df3 %>% filter(Grades == gradeBand) %>% pull(Count)
if (count != 0) include row


if (!is.na(input$grades_selected) && length(input$grades_selected) > 0) {
  
  band     <- find_band(input$grades_selected)  # e.g. "AAA+"
  col_name <- band_to_col[[band]]               # e.g. "AAA"
  
  if (!is.null(col_name) && col_name %in% names(data)) {
    data <- data |>
      filter(.data[[col_name]] > 0)
  }
}
