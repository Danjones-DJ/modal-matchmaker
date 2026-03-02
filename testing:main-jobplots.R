# Packages ----------------------------------------------------------------
pacman::p_load(tidyverse, shiny, bslib, jsonlite, forcats)
options(scipen = 999)
df = read_csv("Version3-CAH-ALLUNI.csv")


# -------------------------------------------------------------------------

View(df)
df1 = df 

# View(df1)


# Job only ----------------------------------------------------------------


JobOnly = df1 %>%
  group_by(pubukprn, kiscourseid, crseurl, legal_name, title) %>%
  summarise(
    across(starts_with("JOB_"), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(
    TotalC = rowSums(across(starts_with("JOB_")))
  ) %>%
  mutate(
    across(
      starts_with("JOB_"),
      ~ ifelse(TotalC == 0, NA_real_, .x / TotalC)
    )
  ) 

JobCleaned = JobOnly %>%
  pivot_longer(
    cols = starts_with("JOB_"),
    names_to = "Job",
    values_to = "Proportion"
  )


JobsLong <- JobCleaned %>%
  select(pubukprn:title, Job, Proportion) %>%
  mutate(Job = str_remove(Job, "^JOB_"))


# View(JobsLong)

write_csv(JobsLong, "JobsDataModal.csv")


nonZeroJobs = JobsLong %>% 
  filter(Proportion != 0) 

my_cols2 <- colorRampPalette(brewer.pal(9, "PuBu"))(nrow(nonZeroJobs))

JobsLong %>% 
  filter(Proportion != 0) %>%
  mutate(Job = fct_reorder(Job, Proportion, .desc = TRUE)) %>%
  ggplot(aes(x = Job, y = Proportion, fill = Job)) +
  geom_col(colour = "black", linewidth = 0.3) +
  scale_fill_manual(values = my_cols2) +
  labs(x = NULL, y = NULL) +
  theme_classic() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )
