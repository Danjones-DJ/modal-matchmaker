pacman::p_load(tidyverse, shiny, bslib, jsonlite)
options(scipen = 999)
df = read_csv("testingData2.csv")



# Lookup logic ------------------------------------------------------------

cah_lookup <- tibble::tibble(
  code = c("CAH25", "CAH24", "CAH10", "CAH11", "CAH17", 
           "CAH03", "CAH02", "CAH15", "CAH20", "CAH04", 
           "CAH09", "CAH19", "CAH01", "CAH07", "CAH26", 
           "CAH23", "CAH16", "CAH13", "CAH06", "CAH22", 
           "CAH05"),
  label = c("design, and creative and performing arts", 
            "media, journalism and communications", 
            "engineering and technology", 
            "computing", 
            "business and management", 
            "biological and sport sciences", 
            "subjects allied to medicine", 
            "social sciences", 
            "historical, philosophical and religious studies", 
            "psychology", 
            "mathematical sciences", 
            "language and area studies", 
            "medicine and dentistry", 
            "physical sciences", 
            "geography, earth and environmental studies", 
            "combined and general studies", 
            "law", 
            "architecture, building and planning", 
            "agriculture, food and related studies", 
            "education and teaching", 
            "veterinary sciences")
)

kc_long <- df %>%
  separate_rows(SimpleCAH, sep = "\\|") %>%
  left_join(cah_lookup, by = c("SimpleCAH" = "code")) %>%
  rename(
    CAH_code = SimpleCAH,
    CAH_label = label
  )


selected_subjects <- c("computing")
kc_long %>%
  filter(CAH_label %in% selected_subjects)


View(kc_long)

write_csv(kc_long, "LongCahData.csv")
