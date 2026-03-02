# Libs --------------------------------------------------------------------
pacman::p_load(tidyverse, RColorBrewer, skimr)

options(scipen = 999)

# Unis of Choice ----------------------------------------------------------
UCL.ID <- c(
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


# Load --------------------------------------------------------------------
kc_raw = read_csv("KISCOURSE.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(as.character(pubukprn) %in% UCL.ID & kismode=="01") 
inst_raw = read_csv("INSTITUTION.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(as.character(pubukprn) %in% UCL.ID) 
sal_raw = read_csv("GOSALARY.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(as.character(pubukprn) %in% UCL.ID & kismode=="01") 
tariff_raw = read_csv("TARIFF.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(as.character(pubukprn) %in% UCL.ID & kismode=="01") 
joblist_raw = read_csv("JOBLIST.csv", show_col_types = FALSE) %>% janitor::clean_names() %>% filter(as.character(pubukprn) %in% UCL.ID & kismode=="01") 
nss_raw = read_csv("NSS.csv") %>% janitor::clean_names() %>% filter(as.character(pubukprn) %in% UCL.ID & kismode=="01") 
sbj_raw = read_csv("SBJ.csv") %>% janitor::clean_names() %>% filter(as.character(pubukprn) %in% UCL.ID & kismode=="01") 
kisaim_lookup <- read_csv("KISAIM.csv") %>% janitor::clean_names()

# Set-up Data -------------------------------------------------------------

inst = inst_raw %>% select(legal_name, provaddress, pubukprn)

kc <- kc_raw %>%
  select(pubukprn, kismode, kiscourseid, title, kisaimcode, crseurl) %>%
  left_join(kisaim_lookup) %>% 
  rename(degreetype = kisaimlabel) %>%
  left_join(sbj_raw) %>%
  mutate(SimpleCAH = substr(sbj, 1, 5)) %>%
  select(-sbj) %>%
  group_by(pubukprn, kismode, kiscourseid, title, kisaimcode, crseurl, degreetype) %>%
  summarise(
    SimpleCAH = str_c(unique(SimpleCAH), collapse = "|"),
    .groups = "drop"
  )

nss = nss_raw %>% select(pubukprn, kiscourseid, kismode, nsssbj, nsspop, starts_with("t"))

salary = sal_raw

joblist = joblist_raw

tariff = tariff_raw 





# View --------------------------------------------------------------------
dim(kc_raw)
dim(kc)
skim(kc)

### Lazeymethod
AbsoluteKC = kc %>% drop_na(SimpleCAH)

# Joblist Info ------------------------------------------------------------

JoblistClean <- joblist %>%
  pivot_wider(
    id_cols = c(pubukprn, kiscourseid),
    names_from = job,
    values_from = perc,
    values_fill = 0,
    values_fn = sum,          # prevent list columns
    names_prefix = "JOB_"
  ) %>%
  group_by(pubukprn, kiscourseid) %>%
  summarise(across(starts_with("JOB_"), sum), .groups = "drop") %>%
  mutate(
    totalCount = rowSums(across(starts_with("JOB_")))
  ) %>%
  mutate(
    across(
      starts_with("JOB_"),
      ~ round((.x / totalCount) * 100, 1)
    )
  )
# View(JoblistClean)
# 
# skim(JoblistClean)

# Tariff Third ------------------------------------------------------------

tariff2 = tariff %>%
  select(pubukprn, kiscourseid, mytarsbj = tarsbj, t001, t048, t064, t080, t096, 
         t112, t128, t144, t160, t176, t192, t208, t224, t240) %>%
  group_by(pubukprn, kiscourseid) %>%
  summarise(across(starts_with("t"), sum)) %>%
  mutate(totalCount = rowSums(across(starts_with("t")))) %>% 
  mutate(across(starts_with("t"), ~ round((.x / totalCount) * 100)),1) %>% select(-totalCount, -"1")


tariff3 = tariff2 %>%
  rename(
    `AL_None` = t001,
    `AL_EEE`  = t048,
    `AL_DDE`  = t064,
    `AL_CDD`  = t080,
    `AL_CCC`  = t096,
    `AL_BBC`  = t112,
    `AL_ABB`  = t128,
    `AL_AAA`  = t144,
    `AL_A*A*A` = t160,
    `AL_A*A*A*E` = t176,
    `AL_A*A*A*C` = t192,
    `AL_A*A*A*A` = t208,
    `AL_A*A*A*A*` = t224,
    `AL_A*A*A*A*E` = t240
  )




testingData2 = AbsoluteKC %>%
  left_join(inst) %>%
  left_join(tariff3) %>%
  left_join(JoblistClean) %>%
  drop_na()

skim(testingData2)

# data3 -------------------------------------------------------------------






# View(testingData2)
# names(testingData2)
# View(testingData2)

write_csv(testingData2, "Version1-CAH-ALLUNI.csv")


# -------------------------------------------------------------------------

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

kc_long <- testingData2 %>%
  separate_rows(SimpleCAH, sep = "\\|") %>%
  left_join(cah_lookup, by = c("SimpleCAH" = "code")) %>%
  rename(
    CAH_code = SimpleCAH,
    CAH_label = label
  )

View(kc_long)

write_csv(kc_long, "Version2-CAH-ALLUNI.csv")

