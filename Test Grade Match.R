pacman::p_load(tidyverse, shiny, bslib, jsonlite)
options(scipen = 999)
df = read_csv("testingData.csv")

df2 = df %>%
  filter(title == "Social Sciences with Data Science") %>% 
  select(1:23) %>%
  pivot_longer(
    cols = 10:23,
    names_to = "Grades",
    values_to = "Count"
  )

df3 = df2 %>% 
  mutate(
    Grades = factor(Grades, 
                    levels = c("None", "EEE",  "DDE",  "CDD",  "CCC",  
                               "BBC",  "ABB", "AAA",  "A*A*A", "A*A*A*E", 
                               "A*A*A*C", "A*A*A*A", "A*A*A*A*", "A*A*A*A*E"),
                    labels = c("None", "EEE+",  "DDE+",  "CDD+",  "CCC+",  
                               "BBC+",  "ABB+", "AAA+",  "A*A*A+", "A*A*A*E+", 
                               "A*A*A*C+", "A*A*A*A+", "A*A*A*A*+", "A*A*A*A*E+")
                    )) 

df3 %>%
  ggplot() +
  geom_col(aes(x=Grades, y=Count)) + 
  theme_classic() +
  labs(x=NULL, y=NULL)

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

find_band("A*A*A")

df3 %>%
  filter(Grades == find_band("A*A*A")) %>%
  summarise(total = sum(Count))





