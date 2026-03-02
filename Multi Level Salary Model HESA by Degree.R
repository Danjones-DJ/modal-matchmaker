pacman::p_load(
  plm, tidyverse, skimr, lme4, broom.mixed
)

myUnis = c(
  "10003270",  # Imperial College London
  "10007774",  # University of Oxford
  "10007788",  # University of Cambridge
  "10007784",  # University College London
  "10003645",  # King's College London
  "10007790",  # University of Edinburgh
  "10007798",  # University of Manchester
  "10007786",  # University of Bristol
  "10004063",  # London School of Economics & Political Science
  "10007163",  # University of Warwick
  "10006840",  # University of Birmingham
  "10007794",  # University of Glasgow
  "10007795",  # University of Leeds
  "10007158",  # University of Southampton 
  "10007157",  # University of Sheffield
  "10007143",  # Durham University
  "10007154",  # University of Nottingham
  "10007775",  # Queen Mary and Westfield College, University of London
  "10007803",  # University of St Andrews
  "10007850",  # University of Bath
  "10007799",  # University of Newcastle Upon Tyne
  "10006842",  # University of Liverpool
  "10007792",  # University of Exeter
  "10007768", # Lancs
  "10007167",  # University of York
  "10007814",  # Cardiff University
  "10007802", # reading
  "10007805", # Strathclyde
  "10007806", # Sussex
  "10005343",  # The Queen's University of Belfast
  "10004113",  # Loughborough University
  "10000961",  # Brunel University
  "10007780"   # School of Oriental and African Studies
  )

df1 = read_csv("GOSALARY.csv") 
df2 = read_csv("KISCOURSE.csv") 

myData = df1 %>% left_join(df2) %>% 
  janitor::clean_names() %>%
  filter(pubukprn %in% myUnis)

# View(myData2)


# Set-up ------------------------------------------------------------------

myData1 = myData %>%
  mutate(log_salary = log(goinstmed)) %>%
  filter(!is.na(log_salary))

myData2 <- myData1 %>%
  mutate(subject_broad = substr(gosalsbj, 1, 5))


table(myData2$subject_broad)
# skim(myData2)


# Run an empty model for ICC ----------------------------------------------

m0 = lmer(log_salary ~ 1 + (1 | ukprn), data = myData2)
summary(m0)
icc.m0 = (0.008498) / (0.008498 + 0.013169)
icc.m0
  

# Course Leve; ------------------------------------------------------------

m1 = lmer(log_salary ~ honours + sandwich + yearabroad + 
          + (1 | ukprn), data = myData2)

summary(m1)


# Subject-Controlled Model ------------------------------------------------

m_subject <- lmer(log_salary ~ subject_broad +
                    foundation + honours + sandwich +
                    yearabroad + distance +
                    (1 | ukprn),
                  data = myData2)

summary(m_subject)
VarCorr(m_subject)





# CAH code relabel --------------------------------------------------------
myData2 = myData2 %>%
  mutate(
    subject_broad = factor(subject_broad,
                           levels = c("CAH25", "CAH24", "CAH10", "CAH11", "CAH17", 
                                      "CAH03", "CAH02", "CAH15", "CAH20", "CAH04", 
                                      "CAH09", "CAH19", "CAH01", "CAH07", "CAH26", 
                                      "CAH23", "CAH16", "CAH13", "CAH06", "CAH22", 
                                      "CAH05"),
                           labels = c("design, and creative and performing arts", 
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
  )




# -------------------------------------------------------------------------

m_subject2 <- lmer(log_salary ~ foundation + honours + sandwich +
                    yearabroad + distance +
                     (1 | ukprn) + (1 | subject_broad),
                  data = myData2)

# summary(m_subject2)
# VarCorr(m_subject2)







# Plot uni random effects -------------------------------------------------


uni_effects <- ranef(m_subject2)$ukprn %>%
  tibble::rownames_to_column("ukprn") %>%
  rename(uni_effect = `(Intercept)`)

uni_effects <- uni_effects %>%
  mutate(percent_diff = 100 * uni_effect)

ggplot(uni_effects, aes(x = reorder(ukprn, uni_effect),
                        y = percent_diff)) +
  geom_point() +
  coord_flip() +
  labs(title = "University Random Effects (Salary Premium)",
       y = "Percent difference (approx.)",
       x = "University")



# Plot subject random effects ---------------------------------------------

subject_effects <- ranef(m_subject2)$subject_broad %>%
  tibble::rownames_to_column("subject_broad") %>%
  rename(subject_effect = `(Intercept)`) %>%
  mutate(percent_diff = 100 * subject_effect)

ggplot(subject_effects, aes(x = reorder(subject_broad, subject_effect),
                            y = percent_diff)) +
  geom_point() +
  coord_flip() +
  labs(title = "Subject Salary Premium",
       y = "Percent difference (approx.)",
       x = "Subject")




# -------------------------------------------------------------------------


